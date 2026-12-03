{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}

module Hach.TUI.Conversation
  ( messagesToTranscriptItems
  , transcriptItemsToMessages
  , compactTranscriptHistory
  , cancelledToolCallPlaceholder
  ) where

import Hach.TUI.Types
import Hach.Types
import Data.Maybe (mapMaybe, isJust)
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
    go (GoalGuidanceMsg guidance : rest) = TiUser guidance : go rest
    go (UserMsg userText : rest) = TiUser userText : go rest
    go (AssistantMsg response calls : rest) =
      let (toolResults, following) = span isToolMessage rest
          (callCards, unmatchedResults) = pairCallResults calls toolResults
          textItems = maybe [] (\text -> [TiAssistant text]) response
          orphanCards = map toolMessageToCard unmatchedResults
      in textItems ++ callCards ++ orphanCards ++ go following
    go (toolMessage@ToolMsg{} : rest) =
      toolMessageToCard toolMessage : go rest

    isToolMessage ToolMsg{} = True
    isToolMessage _ = False

    pairCallResults calls results =
      let (cardsRev, unmatched) = foldl pairOne ([], results) calls
      in (reverse cardsRev, unmatched)

    pairOne (cards, remaining) call =
      let (before, after) = break (matchesCall (callId call)) remaining
          (lifecycle, rest) = case after of
            ToolMsg _ _ content : later -> (Finished (ToolSuccess content), before ++ later)
            _ -> (Finished (ToolSuccess ""), remaining)
          card = ToolCard (callId call) (functionName call) (callArgsRaw call) lifecycle False
      in (TiToolCard card : cards, rest)

    matchesCall callIdentifier = \case
      ToolMsg resultIdentifier _ _ -> resultIdentifier == callIdentifier
      _ -> False

    toolMessageToCard = \case
      ToolMsg callIdentifier name content ->
        TiToolCard (ToolCard callIdentifier name "" (Finished (ToolSuccess content)) False)
      _ -> error "toolMessageToCard called with a non-tool message"

-- | Compatibility conversion for display-only callers. Live context management
-- uses canonical messages instead: display cards may contain superseded data.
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

data CardKey = PromptCard | ReplyCard | CallCard Text deriving Eq

-- | The retained visible slice decides *which* entries survive /compact.
-- Their payloads come from canonical history, never stale display cards.
compactTranscriptHistory :: [Message] -> [TranscriptItem] -> [Message]
compactTranscriptHistory history visible = activeSystem ++ concatMap project groups
  where
    activeSystem = take 1 [m | m@SystemMsg{} <- reverse history]
    groups = zip [0 :: Int ..] (batches history)
    batches [] = []
    batches (m@AssistantMsg{} : rest) =
      let (results, next) = span (\case ToolMsg{} -> True; _ -> False) rest
      in (m, results) : batches next
    batches (m : rest) = (m, []) : batches rest

    visibleKey (TiUser _) = Just PromptCard
    visibleKey (TiAssistant _) = Just ReplyCard
    visibleKey (TiToolCard card) = Just (CallCard (tcId card))
    visibleKey _ = Nothing
    keys UserMsg{} = [PromptCard]
    keys GoalGuidanceMsg{} = [PromptCard]
    keys (AssistantMsg text calls) = [ReplyCard | isJust text] ++ map (CallCard . callId) calls
    keys _ = []

    anchors = [(i, key) | (i, (m, _)) <- groups, key <- keys m]
    selected = match (reverse (mapMaybe visibleKey visible)) (reverse anchors)
    match [] _ = []
    match (key : more) candidates = case dropWhile ((/= key) . snd) candidates of
      found : earlier -> found : match more earlier
      [] -> match more candidates

    project (i, (AssistantMsg text calls, results)) =
      let kept = filter (\c -> (i, CallCard (callId c)) `elem` selected) calls
          hasText = (i, ReplyCard) `elem` selected
      in if hasText || not (null kept)
         then AssistantMsg (if hasText then text else Nothing) kept :
              [m | m@(ToolMsg cid _ _) <- results, cid `elem` map callId kept]
         else []
    project (i, (m, _)) = [m | (i, PromptCard) `elem` selected]

cardToToolCall :: ToolCard -> ToolCall
cardToToolCall card = ToolCall
  { callId = tcId card
  , functionName = tcName card
  , callArgsRaw = tcArgs card
  }

cardToToolMessage :: ToolCard -> Message
cardToToolMessage card =
  ToolMsg (tcId card) (tcName card) (toolCardContent (tcLifecycle card))

toolCardContent :: ToolLifecycle -> Text
toolCardContent = \case
  Finished result -> toolResultToText result
  Denied reason -> reason
  Pending -> cancelledToolCallPlaceholder
  Running -> cancelledToolCallPlaceholder
  Cancelled -> cancelledToolCallPlaceholder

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
