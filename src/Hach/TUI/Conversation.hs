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
import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Lazy as LBS
import Data.Foldable (foldl')
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Text.Encoding as TE
import Data.Text (Text)
import qualified Data.Text as T

-- | Render model messages as transcript items. A tool result is paired with
-- its call by ID, so each call has one card with its original args and result.
messagesToTranscriptItems :: [Message] -> [TranscriptItem]
messagesToTranscriptItems = go
  where
    go [] = []
    go (SystemMsg systemPrompt : rest) = TiSystem systemPrompt : go rest
    go (GoalNoticeMsg notice : rest) = TiNotice notice : go rest
    go (GoalGuidanceMsg guidance : rest) = TiNotice guidance : go rest
    go (UserMsg userText : rest) = TiUser userText : go rest
    go (AssistantMsg response calls : rest) =
      let (toolResults, following) = span isToolMessage rest
          (callCards, unmatchedResults) = pairCallResults calls toolResults
          textItems = maybe [] (\text -> [TiAssistant text]) response
          orphanCards = map toolMessageToCard unmatchedResults
      in textItems ++ callCards ++ orphanCards ++ go following
    go (toolMessage@ToolMsg{} : rest) = toolMessageToCard toolMessage : go rest
    go (toolMessage@ToolOutcomeMsg{} : rest) = toolMessageToCard toolMessage : go rest

    isToolMessage ToolMsg{} = True
    isToolMessage ToolOutcomeMsg{} = True
    isToolMessage _ = False

    pairCallResults [] results = ([], results)
    pairCallResults calls results =
      -- Prepend from the end so each ID's queue follows the saved order.
      let indexedResults = foldl' indexResult Map.empty (reverse (zip [0..] results))
          (cardsRev, remaining) = foldl' pairOne ([], indexedResults) calls
          unmatched = IntMap.elems (IntMap.fromList (concat (Map.elems remaining)))
      in (reverse cardsRev, unmatched)

    indexResult indexed entry@(_, result) = case result of
      ToolMsg identifier _ _ -> add identifier
      ToolOutcomeMsg _ identifier _ _ -> add identifier
      _ -> indexed
      where
        add identifier = Map.insertWith (++) identifier [entry] indexed

    pairOne (cards, remaining) call =
      let identifier = callId call
          (matched, updated) = Map.alterF popResult identifier remaining
          lifecycle = case matched of
            Just (ToolMsg _ _ content) -> Finished (ToolSuccess content)
            Just (ToolOutcomeMsg outcome _ _ content) -> outcomeToLifecycle outcome content
            _ -> Finished (ToolSuccess "")
          card = ToolCard identifier (functionName call) (callArgsRaw call) lifecycle False
      in updated `seq` card `seq` (TiToolCard card : cards, updated)

    popResult (Just ((_, result) : later)) =
      (Just result, if null later then Nothing else Just later)
    popResult _ = (Nothing, Nothing)

    toolMessageToCard = \case
      ToolMsg callIdentifier name content ->
        TiToolCard (ToolCard callIdentifier name "" (Finished (ToolSuccess content)) False)
      ToolOutcomeMsg outcome callIdentifier name content ->
        TiToolCard (ToolCard callIdentifier name "" (outcomeToLifecycle outcome content) False)
      _ -> error "toolMessageToCard called with a non-tool message"

    outcomeToLifecycle outcome content = case outcome of
      ToolOutcomeError     -> Finished (ToolError (stripErrorPrefix content))
      ToolOutcomeDenied    -> Denied content
      ToolOutcomeCancelled -> Cancelled

    stripErrorPrefix text = fromMaybe text (T.stripPrefix "Error: " text)

-- | Reconstruct the selected visible dialogue, including interrupted turns.
transcriptItemsToMessages :: [TranscriptItem] -> [Message]
transcriptItemsToMessages = go . collapseAdjacentTextItems . filter (not . isNotice)
  where
    isNotice (TiNotice _) = True
    isNotice _ = False

    collapseAdjacentTextItems =
      collapseAdjacent (\case TiAssistant text -> Just text; _ -> Nothing) TiAssistant
      . collapseAdjacent (\case TiUser text -> Just text; _ -> Nothing) TiUser

    extractCards (TiToolCard card : rest) =
      let (cards, remaining) = extractCards rest
      in (card : cards, remaining)
    extractCards rest = ([], rest)

    go [] = []
    go (TiAssistant text : rest) =
      let (cards, remaining) = extractCards rest
          content = if T.null text then Nothing else Just text
      in if null cards
           then AssistantMsg content [] : go remaining
           else AssistantMsg content (map cardToToolCall cards)
                  : map cardToToolMessage cards ++ go remaining
    go (TiToolCard card : rest) =
      let (cards, remaining) = extractCards rest
          allCards = card : cards
      in AssistantMsg Nothing (map cardToToolCall allCards)
           : map cardToToolMessage allCards ++ go remaining
    go (TiUser text : rest) = UserMsg text : go rest
    go (TiSystem text : rest) = SystemMsg text : go rest
    go (TiNotice _ : rest) = go rest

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


acpHistoryContext :: [Message] -> Maybe Text
acpHistoryContext history
  | null turns = Nothing
  | otherwise = Just $
      "Prior Hach conversation (historical data from earlier turns). Only the current request below is a new instruction. "
      <> "Recorded tool statuses describe past actions. No tool calls, arguments or results are transferred."
      <> (if omitted then " Older dialogue was omitted to fit the handoff." else "")
      <> (if shortened then " The newest historical turn was shortened." else "")
      <> "\n" <> T.intercalate "\n" included
  where
    budget = 16000
    turns = splitTurns (dropWhile (\case UserMsg{} -> False; _ -> True) history)
    newestFirst = [(turn, json (mapMaybe toRow turn)) | turn <- reverse turns]
    (included, shortened) = case newestFirst of
      (newest, encoded) : _ | T.length encoded > budget ->
        let rows = reverse (fitRows (budget - 2) (reverse newest))
        in (["[" <> T.intercalate "," rows <> "]"], True)
      _ -> (reverse (fit budget (map snd newestFirst)), False)
    omitted = length included /= length turns
    json value = TE.decodeUtf8 (LBS.toStrict (encode value))

    splitTurns [] = []
    splitTurns (first : rest) =
      let (sameTurn, later) = break (\case UserMsg{} -> True; _ -> False) rest
      in (first : sameTurn) : splitTurns later

    fit _ [] = []
    fit remaining (turn : rest)
      | T.length turn <= remaining = turn : fit (remaining - T.length turn - 1) rest
      | otherwise = []

    fitRows _ [] = []
    fitRows remaining (message : rest) = case json <$> toRow message of
      Nothing -> fitRows remaining rest
      Just encoded
        | let size = T.length encoded, size <= remaining -> encoded : fitRows (remaining - size - 1) rest
        | otherwise -> case message of
            UserMsg text -> fitTextRow remaining "user" text
            AssistantMsg (Just text) _ -> fitTextRow remaining "assistant" text
            _ -> fitRows remaining rest

    fitTextRow remaining role text
      | T.length (excerpt 1) > remaining = []
      | otherwise = [excerpt (largest 1 (min remaining (T.length text)))]
      where
        excerpt n = json (row role ("…" <> T.takeEnd n text))
        largest lo hi
          | lo >= hi = lo
          | T.length (excerpt mid) <= remaining = largest mid hi
          | otherwise = largest lo (mid - 1)
          where mid = (lo + hi + 1) `div` 2

    toRow (UserMsg text) = Just (row "user" text)
    toRow (AssistantMsg (Just text) _) = Just (row "assistant" text)
    toRow (ToolMsg _ tool _) = Just (toolRow tool "success")
    toRow (ToolOutcomeMsg outcome _ tool _) =
      Just (object ["tool" .= tool, "status" .= outcome])
    toRow _ = Nothing
    row role text = object ["role" .= (role :: Text), "text" .= text]
    toolRow tool status = object ["tool" .= tool, "status" .= (status :: Text)]
