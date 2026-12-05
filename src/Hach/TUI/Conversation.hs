{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}

module Hach.TUI.Conversation
  ( messagesToTranscriptItems
  , transcriptItemsToMessages
  , compactVisibleConversation
  , cancelledToolCallPlaceholder
  , cancelledTurnAssistantNotice
  , commitInterruptedTurn
  ) where

import Hach.TUI.Types
import Hach.Types
import Data.Maybe (fromMaybe)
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
    go (toolMessage : rest) | isToolMessage toolMessage =
      toolMessageToCard toolMessage : go rest

    isToolMessage ToolMsg{} = True
    isToolMessage ToolErrorMsg{} = True
    isToolMessage ToolDeniedMsg{} = True
    isToolMessage ToolCancelledMsg{} = True
    isToolMessage _ = False

    pairCallResults calls results =
      let (cardsRev, unmatched) = foldl pairOne ([], results) calls
      in (reverse cardsRev, unmatched)

    pairOne (cards, remaining) call =
      let (before, after) = break (matchesCall (callId call)) remaining
          (lifecycle, rest) = case after of
            ToolMsg _ _ content : later -> (Finished (ToolSuccess content), before ++ later)
            ToolErrorMsg _ _ content : later -> (Finished (ToolError (stripErrorPrefix content)), before ++ later)
            ToolDeniedMsg _ _ reason : later -> (Denied reason, before ++ later)
            ToolCancelledMsg{} : later -> (Cancelled, before ++ later)
            _ -> (Finished (ToolSuccess ""), remaining)
          card = ToolCard (callId call) (functionName call) (callArgsRaw call) lifecycle False
      in (TiToolCard card : cards, rest)

    matchesCall callIdentifier = \case
      ToolMsg resultIdentifier _ _ -> resultIdentifier == callIdentifier
      ToolErrorMsg resultIdentifier _ _ -> resultIdentifier == callIdentifier
      ToolDeniedMsg resultIdentifier _ _ -> resultIdentifier == callIdentifier
      ToolCancelledMsg resultIdentifier _ _ -> resultIdentifier == callIdentifier
      _ -> False

    toolMessageToCard = \case
      ToolMsg callIdentifier name content ->
        TiToolCard (ToolCard callIdentifier name "" (Finished (ToolSuccess content)) False)
      ToolErrorMsg callIdentifier name content ->
        TiToolCard (ToolCard callIdentifier name "" (Finished (ToolError (stripErrorPrefix content))) False)
      ToolDeniedMsg callIdentifier name reason ->
        TiToolCard (ToolCard callIdentifier name "" (Denied reason) False)
      ToolCancelledMsg callIdentifier name _ ->
        TiToolCard (ToolCard callIdentifier name "" Cancelled False)
      _ -> error "toolMessageToCard called with a non-tool message"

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
  Finished (ToolError _) -> ToolErrorMsg (tcId card) (tcName card) payload
  Denied _ -> ToolDeniedMsg (tcId card) (tcName card) payload
  Pending -> ToolCancelledMsg (tcId card) (tcName card) payload
  Running -> ToolCancelledMsg (tcId card) (tcName card) payload
  Cancelled -> ToolCancelledMsg (tcId card) (tcName card) payload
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
