{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.TUI.Conversation
  ( messagesToTranscriptItems
  , transcriptItemsToMessages
  , compactVisibleConversation
  , demoteUnadmittedPrompt
  , cancelledToolCallPlaceholder
  , cancelledTurnAssistantNotice
  , commitInterruptedTurn
  , commitInterruptedCriticTurn
  , criticAdmitPrompt
  , criticRecordLlmResponse
  , criticRecordToolResult
  , criticRecordPermissionDenied
  , criticAttachPostToolContext
  , criticRecordAgentDone
  , criticRecordStreamingPartial
  , acpHistoryContext
  ) where

import Hach.TUI.Types
import Hach.Types
import Data.Aeson (ToJSON, Value, encode, object, (.=))
import qualified Data.ByteString.Lazy as LBS
import qualified Data.IntMap.Strict as IntMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Sequence as Seq
import qualified Data.Text.Encoding as TE
import Data.Text (Text)
import qualified Data.Text as T

-- | Render model messages as transcript items. A tool result is paired with
-- its call by ID, so each call has one card with its original args and result.
messagesToTranscriptItems :: [Message] -> [TranscriptItem]
messagesToTranscriptItems [] = []
messagesToTranscriptItems (msg : rest) = case msg of
  SystemMsg systemPrompt -> TiSystem systemPrompt : messagesToTranscriptItems rest
  GoalNoticeMsg notice -> TiNotice notice : messagesToTranscriptItems rest
  GoalGuidanceMsg guidance -> TiNotice guidance : messagesToTranscriptItems rest
  UserMsg userText -> TiUser userText : messagesToTranscriptItems rest
  AssistantMsg response calls ->
    let (toolResults, following) = span isToolMessage rest
    in assistantTurnItems response calls toolResults ++ messagesToTranscriptItems following
  ToolMsg{} -> toolMessageToCard msg : messagesToTranscriptItems rest
  ToolOutcomeMsg{} -> toolMessageToCard msg : messagesToTranscriptItems rest

assistantTurnItems :: Maybe Text -> [ToolCall] -> [Message] -> [TranscriptItem]
assistantTurnItems response calls toolResults =
  let (callCards, unmatchedResults) = pairCallResults calls toolResults
      textItems = maybe [] (\text -> [TiAssistant text]) response
      orphanCards = map toolMessageToCard unmatchedResults
  in textItems ++ callCards ++ orphanCards

isToolMessage :: Message -> Bool
isToolMessage ToolMsg{} = True
isToolMessage ToolOutcomeMsg{} = True
isToolMessage _ = False

pairCallResults :: [ToolCall] -> [Message] -> ([TranscriptItem], [Message])
pairCallResults [] results = ([], results)
pairCallResults calls results =
  -- Prepend from the end so each ID's queue follows the saved order.
  let indexedResults = foldl' indexToolResult Map.empty (reverse (zip [0..] results))
      (cardsRev, remaining) = foldl' pairToolCall ([], indexedResults) calls
      unmatched = IntMap.elems (IntMap.fromList (concat (Map.elems remaining)))
  in (reverse cardsRev, unmatched)

indexToolResult :: Map Text [(Int, Message)] -> (Int, Message) -> Map Text [(Int, Message)]
indexToolResult indexed entry@(_, result) = case result of
  ToolMsg identifier _ _ -> Map.insertWith (++) identifier [entry] indexed
  ToolOutcomeMsg _ identifier _ _ -> Map.insertWith (++) identifier [entry] indexed
  _ -> indexed

pairToolCall :: ([TranscriptItem], Map Text [(Int, Message)]) -> ToolCall -> ([TranscriptItem], Map Text [(Int, Message)])
pairToolCall (cards, remaining) call =
  let identifier = callId call
      (matched, updated) = Map.alterF popIndexedResult identifier remaining
      lifecycle = case matched of
        Just (ToolMsg _ _ content) -> Finished (ToolSuccess content)
        Just (ToolOutcomeMsg outcome _ _ content) -> outcomeToLifecycle outcome content
        _ -> Finished (ToolSuccess "")
      card = ToolCard identifier (functionName call) (callArgsRaw call) lifecycle False
  in updated `seq` card `seq` (TiToolCard card : cards, updated)

popIndexedResult :: Maybe [(Int, Message)] -> (Maybe Message, Maybe [(Int, Message)])
popIndexedResult (Just ((_, result) : later)) =
  (Just result, if null later then Nothing else Just later)
popIndexedResult _ = (Nothing, Nothing)

toolMessageToCard :: Message -> TranscriptItem
toolMessageToCard = \case
  ToolMsg callIdentifier name content ->
    TiToolCard (ToolCard callIdentifier name "" (Finished (ToolSuccess content)) False)
  ToolOutcomeMsg outcome callIdentifier name content ->
    TiToolCard (ToolCard callIdentifier name "" (outcomeToLifecycle outcome content) False)
  _ -> error "toolMessageToCard called with a non-tool message"

outcomeToLifecycle :: ToolOutcome -> Text -> ToolLifecycle
outcomeToLifecycle outcome content = case outcome of
  ToolOutcomeError     -> Finished (ToolError (stripErrorPrefix content))
  ToolOutcomeDenied    -> Denied content
  ToolOutcomeCancelled -> Cancelled
  where
    stripErrorPrefix text = fromMaybe text (T.stripPrefix "Error: " text)

-- | Reconstruct the selected visible dialogue, including interrupted turns.
transcriptItemsToMessages :: [TranscriptItem] -> [Message]
transcriptItemsToMessages =
  buildTurnMessages . collapseAdjacentTextItems . filter (not . isNoticeItem)

collapseAdjacentTextItems :: [TranscriptItem] -> [TranscriptItem]
collapseAdjacentTextItems =
  collapseAdjacent (\case TiAssistant text -> Just text; _ -> Nothing) TiAssistant
    . collapseAdjacent userItemModelText TiUser

takeToolCards :: [TranscriptItem] -> ([ToolCard], [TranscriptItem])
takeToolCards (TiToolCard card : rest) =
  let (cards, remaining) = takeToolCards rest
  in (card : cards, remaining)
takeToolCards rest = ([], rest)

nonEmptyText :: Text -> Maybe Text
nonEmptyText text
  | T.null text = Nothing
  | otherwise = Just text

assistantCardsToMessages :: Maybe Text -> [ToolCard] -> [Message]
assistantCardsToMessages content cards =
  AssistantMsg content (map cardToToolCall cards) : map cardToToolMessage cards

buildTurnMessages :: [TranscriptItem] -> [Message]
buildTurnMessages [] = []
buildTurnMessages (item : rest) = case item of
  TiAssistant text ->
    let (cards, remaining) = takeToolCards rest
    in assistantCardsToMessages (nonEmptyText text) cards ++ buildTurnMessages remaining
  TiToolCard card ->
    let (cards, remaining) = takeToolCards rest
    in assistantCardsToMessages Nothing (card : cards) ++ buildTurnMessages remaining
  TiUserData visible mAdmitted -> UserMsg (fromMaybe visible mAdmitted) : buildTurnMessages rest
  TiSystem text -> SystemMsg text : buildTurnMessages rest
  TiNotice _ -> buildTurnMessages rest

-- | Update both views from the very same card occurrences, even after Escape.
compactVisibleConversation :: TuiState -> TuiState
compactVisibleConversation state = state
  { tsTranscript = display
  , tsConversation = maybe history rebuild selected
  , tsRunTranscriptStart = case (selected, tsRunTranscriptStart state) of
      (Nothing, start) -> start
      (Just _, Nothing) -> Nothing
      (Just _, Just _) -> Just (transcriptLength display)
  , tsTranscriptScrollMode = FollowTail
  , tsSelectedToolIndex = min (tsSelectedToolIndex state) (max 0 (transcriptToolCount display - 1))
  }
  where
    (display, selected) = selectManualTranscript (tsTranscript state)
    history = tsConversation state
    activeSystem = take 1 [m | m@SystemMsg{} <- reverse history]
    rebuild visible = activeSystem ++ transcriptItemsToMessages (filter (not . isSystem) visible)
    isSystem TiSystem{} = True
    isSystem _ = False

data TrailingItemKind
  = SkipNotice
  | MatchUser !Text
  | StopSearch

classifyTrailingItem :: TranscriptItem -> TrailingItemKind
classifyTrailingItem = \case
  TiNotice{}    -> SkipNotice
  TiUser prompt -> MatchUser prompt
  TiAssistant{} -> StopSearch
  TiSystem{}    -> StopSearch
  TiToolCard{}  -> StopSearch

demoteUnadmittedPrompt :: Maybe Int -> Transcript -> Transcript
demoteUnadmittedPrompt Nothing tr = tr
demoteUnadmittedPrompt (Just minIdx) tr@Transcript{..} = go (Seq.length trItems - 1)
  where
    go idx
      | idx < minIdx = tr
      | otherwise = case Seq.lookup idx trItems of
          Nothing -> tr
          Just item -> case classifyTrailingItem item of
            SkipNotice -> go (idx - 1)
            StopSearch -> tr
            MatchUser prompt ->
              tr
                { trItems = Seq.update idx (TiNotice ("Blocked prompt: " <> prompt)) trItems
                , trVersion = trVersion + 1
                }

-- | Assistant marker closing a user prompt cancelled before the model replied,
-- so the cancelled prompt survives session cleaning and is not dropped as an
-- unanswered trailing user turn.
cancelledTurnAssistantNotice :: Text
cancelledTurnAssistantNotice = "[Turn cancelled by user.]"

-- | Commit an interrupted run's visible transcript items (from the run's start
-- index) into the canonical conversation history so the model and saved session
-- stay aligned with the transcript the user sees on screen.
commitInterruptedTurn :: Maybe Int -> Transcript -> [Message] -> [Message]
commitInterruptedTurn Nothing _ history = history
commitInterruptedTurn (Just startIdx) transcript history =
  commitTurnItems (map snd (transcriptSlice startIdx (transcriptLength transcript) transcript)) history

cancelledCriticToolMessage :: Text
cancelledCriticToolMessage = "Tool execution cancelled by user."

prependFinalizedAssistantRev :: [Message] -> ActiveCriticAssistant -> [Message]
prependFinalizedAssistantRev prevRev ActiveCriticAssistant{..} =
  let cancelledRev =
        reverse
          [ ToolOutcomeMsg ToolOutcomeCancelled (callId c) (functionName c) cancelledCriticToolMessage
          | c <- acaPendingCalls
          ]
  in cancelledRev ++ acaResultsRev ++ (AssistantMsg acaContent acaAllCalls : prevRev)

finalizeActiveCriticTurnRev :: ActiveCriticTurn -> [Message]
finalizeActiveCriticTurnRev ActiveCriticTurn{..} =
  maybe actCompletedRev (prependFinalizedAssistantRev actCompletedRev) actCurrent

nonBlankCriticText :: Maybe Text -> Maybe Text
nonBlankCriticText mText = case mText of
  Just t | not (T.null (T.strip t)) -> Just t
  _ -> Nothing

criticAdmitPrompt :: Text -> ActiveCriticTurn -> ActiveCriticTurn
criticAdmitPrompt effectivePrompt turn
  | T.null effectivePrompt = turn
  | otherwise = case actCompletedRev turn of
      UserMsg _ : rest -> turn { actCompletedRev = UserMsg effectivePrompt : rest }
      _                -> turn

criticRecordLlmResponse :: Maybe Text -> [ToolCall] -> ActiveCriticTurn -> ActiveCriticTurn
criticRecordLlmResponse mText calls turn =
  let completedRev = finalizeActiveCriticTurnRev turn
      cleanText = nonBlankCriticText mText
  in if null calls
       then ActiveCriticTurn (maybe completedRev (\_ -> AssistantMsg cleanText [] : completedRev) cleanText) Nothing
       else ActiveCriticTurn completedRev (Just (ActiveCriticAssistant cleanText calls calls []))

recordCriticCallResult :: Text -> (Text -> Text -> Message) -> ActiveCriticTurn -> ActiveCriticTurn
recordCriticCallResult fallbackName mkMsg turn = case actCurrent turn of
  Nothing -> turn
  Just aca@ActiveCriticAssistant{..} -> case acaPendingCalls of
    [] -> turn
    call : remaining ->
      let name = if T.null (functionName call) then fallbackName else functionName call
          msg = mkMsg (callId call) name
      in turn
           { actCurrent = Just aca
               { acaPendingCalls = remaining
               , acaResultsRev = msg : acaResultsRev
               }
           }

criticRecordToolResult :: Text -> ToolResult -> ActiveCriticTurn -> ActiveCriticTurn
criticRecordToolResult fallbackName res =
  recordCriticCallResult fallbackName $ \cid name -> case res of
    ToolSuccess out -> ToolMsg cid name out
    ToolError _     -> ToolOutcomeMsg ToolOutcomeError cid name (toolResultToText res)

criticRecordPermissionDenied :: Text -> Text -> ActiveCriticTurn -> ActiveCriticTurn
criticRecordPermissionDenied fallbackName reason =
  recordCriticCallResult fallbackName (\cid name -> ToolOutcomeMsg ToolOutcomeDenied cid name reason)

criticAttachPostToolContext :: Text -> ActiveCriticTurn -> ActiveCriticTurn
criticAttachPostToolContext context turn = case actCurrent turn of
  Just aca@ActiveCriticAssistant{..} -> case replaceHeadToolContent context acaResultsRev of
    Just updated -> turn { actCurrent = Just aca { acaResultsRev = updated } }
    Nothing      -> attachCompletedToolContext context turn
  Nothing -> attachCompletedToolContext context turn

attachCompletedToolContext :: Text -> ActiveCriticTurn -> ActiveCriticTurn
attachCompletedToolContext context turn = case replaceHeadToolContent context (actCompletedRev turn) of
  Just updated -> turn { actCompletedRev = updated }
  Nothing      -> turn

replaceHeadToolContent :: Text -> [Message] -> Maybe [Message]
replaceHeadToolContent _ [] = Nothing
replaceHeadToolContent context (msg : rest) = (: rest) <$> replaceToolMessageContent context msg

replaceToolMessageContent :: Text -> Message -> Maybe Message
replaceToolMessageContent context = \case
  ToolMsg cid name _                -> Just (ToolMsg cid name context)
  ToolOutcomeMsg outcome cid name _ -> Just (ToolOutcomeMsg outcome cid name context)
  SystemMsg{}                       -> Nothing
  UserMsg{}                         -> Nothing
  AssistantMsg{}                    -> Nothing
  GoalGuidanceMsg{}                 -> Nothing
  GoalNoticeMsg{}                   -> Nothing

matchesFinalAssistantText :: Text -> Message -> Bool
matchesFinalAssistantText ans = \case
  AssistantMsg (Just t) [] -> t == ans
  AssistantMsg{}           -> False
  SystemMsg{}              -> False
  UserMsg{}                -> False
  ToolMsg{}                -> False
  ToolOutcomeMsg{}         -> False
  GoalGuidanceMsg{}        -> False
  GoalNoticeMsg{}          -> False

criticRecordAgentDone :: Text -> ActiveCriticTurn -> ActiveCriticTurn
criticRecordAgentDone ans turn =
  let completedRev = finalizeActiveCriticTurnRev turn
      alreadyPresent = case completedRev of
        lastMsg : _ -> matchesFinalAssistantText ans lastMsg
        []          -> False
      nextCompletedRev
        | alreadyPresent || T.null (T.strip ans) = completedRev
        | otherwise = AssistantMsg (Just ans) [] : completedRev
  in ActiveCriticTurn nextCompletedRev Nothing

criticRecordStreamingPartial :: Maybe Text -> ActiveCriticTurn -> ActiveCriticTurn
criticRecordStreamingPartial mPartial turn = case nonBlankCriticText mPartial of
  Just partial ->
    ActiveCriticTurn (AssistantMsg (Just partial) [] : finalizeActiveCriticTurnRev turn) Nothing
  Nothing -> turn

endsWithUserMessage :: [Message] -> Bool
endsWithUserMessage msgs = case reverse msgs of
  []          -> False
  lastMsg : _ -> isUserMessage lastMsg

commitInterruptedCriticTurn :: Maybe ActiveCriticTurn -> [Message] -> [Message]
commitInterruptedCriticTurn Nothing history = history
commitInterruptedCriticTurn (Just active) history =
  let turnRev = finalizeActiveCriticTurnRev active
      closedTurnRev = case turnRev of
        lastMsg : _ | isUserMessage lastMsg ->
          AssistantMsg (Just cancelledTurnAssistantNotice) [] : turnRev
        [] | endsWithUserMessage history ->
          [AssistantMsg (Just cancelledTurnAssistantNotice) []]
        _ -> turnRev
  in history ++ reverse closedTurnRev

commitTurnItems :: [TranscriptItem] -> [Message] -> [Message]
commitTurnItems slice history =
  let turnMessages = transcriptItemsToMessages slice
      combined = history ++ turnMessages
  in case reverse combined of
       UserMsg{} : _ -> combined ++ [AssistantMsg (Just cancelledTurnAssistantNotice) []]
       _             -> combined

cardToToolCall :: ToolCard -> ToolCall
cardToToolCall card = ToolCall
  { callId = tcId card
  , functionName = tcName card
  , callArgsRaw = tcArgs card
  }

cardToToolMessage :: ToolCard -> Message
cardToToolMessage card = case tcLifecycle card of
  Finished (ToolSuccess _) -> ToolMsg (tcId card) (tcName card) payload
  Finished (ToolError _)   -> ToolOutcomeMsg ToolOutcomeError (tcId card) (tcName card) payload
  Denied _                 -> ToolOutcomeMsg ToolOutcomeDenied (tcId card) (tcName card) payload
  Pending                  -> ToolOutcomeMsg ToolOutcomeCancelled (tcId card) (tcName card) payload
  Running                  -> ToolOutcomeMsg ToolOutcomeCancelled (tcId card) (tcName card) payload
  Cancelled                -> ToolOutcomeMsg ToolOutcomeCancelled (tcId card) (tcName card) payload
  where
    payload = fromMaybe cancelledToolCallPlaceholder (toolCardModelOutput card)

cancelledToolCallPlaceholder :: Text
cancelledToolCallPlaceholder = "Tool call was cancelled before completion."

collapseAdjacent :: (a -> Maybe Text) -> (Text -> a) -> [a] -> [a]
collapseAdjacent view wrap = go
  where
    go [] = []
    go (item : rest) = case view item of
      Just text ->
        let (more, remaining) = spanView [] rest
        in wrap (T.intercalate "\n\n" (text : more)) : go remaining
      Nothing -> item : go rest

    spanView acc [] = (reverse acc, [])
    spanView acc (item : rest) = case view item of
      Just text -> spanView (text : acc) rest
      Nothing -> (reverse acc, item : rest)


acpHistoryBudget :: Int
acpHistoryBudget = 16000

acpHistoryContext :: [Message] -> Maybe Text
acpHistoryContext history
  | null turns = Nothing
  | otherwise = Just (formatAcpHistory omitted shortened included)
  where
    turns = splitHistoryTurns (dropWhile (not . isUserMessage) history)
    (included, shortened) = selectHistoryTurns acpHistoryBudget turns
    omitted = length included /= length turns

formatAcpHistory :: Bool -> Bool -> [Text] -> Text
formatAcpHistory omitted shortened included =
  "Prior Hach conversation (historical data from earlier turns). Only the current request below is a new instruction. "
    <> "Recorded tool statuses describe past actions. No tool calls, arguments or results are transferred."
    <> (if omitted then " Older dialogue was omitted to fit the handoff." else "")
    <> (if shortened then " The newest historical turn was shortened." else "")
    <> "\n" <> T.intercalate "\n" included

selectHistoryTurns :: Int -> [[Message]] -> ([Text], Bool)
selectHistoryTurns budget turns = case newestFirst of
  (newest, encoded) : _ | T.length encoded > budget ->
    let rows = reverse (fitTurnRows (budget - 2) (reverse newest))
    in (["[" <> T.intercalate "," rows <> "]"], True)
  _ -> (reverse (fitWholeTurns budget (map snd newestFirst)), False)
  where
    newestFirst = [(turn, encodeJsonText (mapMaybe messageToHistoryRow turn)) | turn <- reverse turns]

isUserMessage :: Message -> Bool
isUserMessage = \case
  UserMsg{}         -> True
  SystemMsg{}       -> False
  AssistantMsg{}    -> False
  ToolMsg{}         -> False
  ToolOutcomeMsg{}  -> False
  GoalGuidanceMsg{} -> False
  GoalNoticeMsg{}   -> False

splitHistoryTurns :: [Message] -> [[Message]]
splitHistoryTurns [] = []
splitHistoryTurns (first : rest) =
  let (sameTurn, later) = break isUserMessage rest
  in (first : sameTurn) : splitHistoryTurns later

fitWholeTurns :: Int -> [Text] -> [Text]
fitWholeTurns _ [] = []
fitWholeTurns remaining (turn : rest)
  | T.length turn <= remaining = turn : fitWholeTurns (remaining - T.length turn - 1) rest
  | otherwise = []

fitTurnRows :: Int -> [Message] -> [Text]
fitTurnRows _ [] = []
fitTurnRows remaining (message : rest) = case encodeJsonText <$> messageToHistoryRow message of
  Nothing -> fitTurnRows remaining rest
  Just encoded
    | size <= remaining -> encoded : fitTurnRows (remaining - size - 1) rest
    | otherwise -> fitOverflowRow remaining message rest
    where
      size = T.length encoded

fitOverflowRow :: Int -> Message -> [Message] -> [Text]
fitOverflowRow remaining message rest = case message of
  UserMsg text -> fitExcerptRow remaining "user" text
  AssistantMsg (Just text) _ -> fitExcerptRow remaining "assistant" text
  _ -> fitTurnRows remaining rest

fitExcerptRow :: Int -> Text -> Text -> [Text]
fitExcerptRow remaining role text
  | T.length (excerpt 1) > remaining = []
  | otherwise = [excerpt (largestFittingLength remaining excerpt 1 (min remaining (T.length text)))]
  where
    excerpt n = encodeJsonText (historyTextRow role ("…" <> T.takeEnd n text))

largestFittingLength :: Int -> (Int -> Text) -> Int -> Int -> Int
largestFittingLength remaining render lo hi
  | lo >= hi = lo
  | T.length (render mid) <= remaining = largestFittingLength remaining render mid hi
  | otherwise = largestFittingLength remaining render lo (mid - 1)
  where
    mid = (lo + hi + 1) `div` 2

messageToHistoryRow :: Message -> Maybe Value
messageToHistoryRow = \case
  UserMsg text -> Just (historyTextRow "user" text)
  AssistantMsg (Just text) _ -> Just (historyTextRow "assistant" text)
  ToolMsg _ tool _ -> Just (object ["tool" .= tool, "status" .= ("success" :: Text)])
  ToolOutcomeMsg outcome _ tool _ -> Just (object ["tool" .= tool, "status" .= outcome])
  _ -> Nothing

historyTextRow :: Text -> Text -> Value
historyTextRow role text = object ["role" .= role, "text" .= text]

encodeJsonText :: ToJSON a => a -> Text
encodeJsonText = TE.decodeUtf8 . LBS.toStrict . encode
