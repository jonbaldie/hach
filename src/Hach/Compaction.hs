module Hach.Compaction (compactMessages, clipToolResult, toolResultExcerpt) where

import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Hach.Types (Message(..))
import Hach.WireTurn (providerMessage, sessionMessages, wireTurns)

-- | The caller supplies the tool window required by the repeat detector.
compactMessages :: Int -> [Message] -> [Message]
compactMessages toolWindow history =
  fillMissingReplies (map clipToolResult (opening ++ concat (zipWith retain [1..] turns)))
  where
    (preamble, requests) = break startsTurn (retainToolBatches toolWindow history)
    opening = if null requests then preamble else map excerpt preamble
    turns = splitTurns requests
    turnCount = length turns
    lastUserTurn = length (dropWhile (not . isUserPrompt . fst) (reverse turns))
    retain index (request, replies)
      | index == turnCount = request : replies
      | index == lastUserTurn = request : map excerpt replies
      | index == 1 || index > turnCount - 3 || any startsBatch replies =
          map excerpt (request : replies)
      | otherwise = filter keepNotice replies

isUserPrompt :: Message -> Bool
isUserPrompt UserMsg{} = True
isUserPrompt _ = False

startsTurn :: Message -> Bool
startsTurn GoalGuidanceMsg{} = True
startsTurn message = isUserPrompt message

splitTurns :: [Message] -> [(Message, [Message])]
splitTurns [] = []
splitTurns (request : rest) =
  let (replies, next) = break startsTurn rest
  in (request, replies) : splitTurns next

-- An evicted batch can leave its turn without an assistant reply. A goal
-- notice directly before a prompt shares the prompt's wire user message.
fillMissingReplies :: [Message] -> [Message]
fillMissingReplies = go False . wireTurns
  where
    go _ [] = []
    go waiting (turn : rest) = case providerMessage turn of
      UserMsg{} -> [AssistantMsg (Just "[Earlier reply omitted by Hach]") [] | waiting] ++ carry True
      AssistantMsg{} -> carry False
      _ -> carry waiting
      where carry next = toList (sessionMessages turn) ++ go next rest

startsBatch :: Message -> Bool
startsBatch (AssistantMsg _ (_:_)) = True
startsBatch _ = False

-- Drop both sides of older calls, even if a system message occurs among
-- their results. Keep the entire suffix starting at the first retained call.
retainToolBatches :: Int -> [Message] -> [Message]
retainToolBatches window messages
  | excess <= 0 = messages
  | otherwise = skip excess messages
  where
    excess = length (filter startsBatch messages) - window
    skip _ [] = []
    skip remaining allMessages@(message : rest)
      | startsBatch message =
          if remaining == 0 then allMessages else skip (remaining - 1) rest
      | ToolMsg{} <- message = skip remaining rest
      | ToolErrorMsg{} <- message = skip remaining rest
      | ToolDeniedMsg{} <- message = skip remaining rest
      | ToolCancelledMsg{} <- message = skip remaining rest
      | otherwise = message : skip remaining rest

keepNotice :: Message -> Bool
keepNotice SystemMsg{} = True
keepNotice GoalNoticeMsg{} = True
keepNotice _ = False

excerpt :: Message -> Message
excerpt (UserMsg content) = UserMsg (clipText content)
excerpt (GoalGuidanceMsg content) = GoalGuidanceMsg (clipText content)
excerpt (AssistantMsg content calls) = AssistantMsg (clipText <$> content) calls
excerpt message = message

clipText :: T.Text -> T.Text
clipText content
  | T.compareLength content 2048 == GT =
      T.take 512 content <> "\n[Middle of message omitted by Hach]\n" <> T.takeEnd 512 content
  | otherwise = content

clipToolResult :: Message -> Message
clipToolResult (ToolMsg cid name output) =
  ToolMsg cid name (fromMaybe output (toolResultExcerpt output))
clipToolResult (ToolErrorMsg cid name err) =
  ToolErrorMsg cid name (fromMaybe err (toolResultExcerpt err))
clipToolResult (ToolDeniedMsg cid name reason) =
  ToolDeniedMsg cid name (fromMaybe reason (toolResultExcerpt reason))
clipToolResult (ToolCancelledMsg cid name note) =
  ToolCancelledMsg cid name (fromMaybe note (toolResultExcerpt note))
clipToolResult message = message

toolResultExcerpt :: Text -> Maybe Text
toolResultExcerpt output
  | T.compareLength output 4096 == GT =
      Just (T.take 1024 output <> "\n[Middle of tool result omitted by Hach]\n" <> T.takeEnd 1024 output)
  | otherwise = Nothing
