{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}

module Hach.TUI.Conversation
  ( messagesToTranscriptItems
  , transcriptItemsToMessages
  , compactVisibleConversation
  , cancelledToolCallPlaceholder
  , cancelledTurnAssistantNotice
  , commitInterruptedTurn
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
import qualified Data.Text.Encoding as TE
import Data.Text (Text)
import qualified Data.Text as T

-- | Render model messages as transcript items. A tool result is paired with
-- its call by ID, so each call has one card with its original args and result.
messagesToTranscriptItems :: [Message] -> [TranscriptItem]
messagesToTranscriptItems [] = []
messagesToTranscriptItems (SystemMsg systemPrompt : rest) =
  TiSystem systemPrompt : messagesToTranscriptItems rest
messagesToTranscriptItems (GoalNoticeMsg notice : rest) =
  TiNotice notice : messagesToTranscriptItems rest
messagesToTranscriptItems (GoalGuidanceMsg guidance : rest) =
  TiNotice guidance : messagesToTranscriptItems rest
messagesToTranscriptItems (UserMsg userText : rest) =
  TiUser userText : messagesToTranscriptItems rest
messagesToTranscriptItems (AssistantMsg response calls : rest) =
  let (toolResults, following) = span isToolMessage rest
  in assistantTurnItems response calls toolResults ++ messagesToTranscriptItems following
messagesToTranscriptItems (toolMessage@ToolMsg{} : rest) =
  toolMessageToCard toolMessage : messagesToTranscriptItems rest
messagesToTranscriptItems (toolMessage@ToolOutcomeMsg{} : rest) =
  toolMessageToCard toolMessage : messagesToTranscriptItems rest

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

isNoticeItem :: TranscriptItem -> Bool
isNoticeItem (TiNotice _) = True
isNoticeItem _ = False

collapseAdjacentTextItems :: [TranscriptItem] -> [TranscriptItem]
collapseAdjacentTextItems =
  collapseAdjacent (\case TiAssistant text -> Just text; _ -> Nothing) TiAssistant
    . collapseAdjacent (\case TiUser text -> Just text; _ -> Nothing) TiUser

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
buildTurnMessages (TiAssistant text : rest) =
  let (cards, remaining) = takeToolCards rest
  in assistantCardsToMessages (nonEmptyText text) cards ++ buildTurnMessages remaining
buildTurnMessages (TiToolCard card : rest) =
  let (cards, remaining) = takeToolCards rest
  in assistantCardsToMessages Nothing (card : cards) ++ buildTurnMessages remaining
buildTurnMessages (TiUser text : rest) = UserMsg text : buildTurnMessages rest
buildTurnMessages (TiSystem text : rest) = SystemMsg text : buildTurnMessages rest
buildTurnMessages (TiNotice _ : rest) = buildTurnMessages rest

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
  let slice = map snd (transcriptSlice startIdx (transcriptLength transcript) transcript)
      turnMessages = transcriptItemsToMessages slice
      closedTurn = case reverse turnMessages of
        UserMsg{} : _ -> turnMessages ++ [AssistantMsg (Just cancelledTurnAssistantNotice) []]
        _ -> turnMessages
  in if null closedTurn then history else history ++ closedTurn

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
isUserMessage UserMsg{} = True
isUserMessage _ = False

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
