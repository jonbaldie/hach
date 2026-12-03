module Hach.Compaction (compactMessages) where

import qualified Data.Text as T
import Hach.Types (Message(..))

-- | The caller supplies the tool window required by the repeat detector.
compactMessages :: Int -> [Message] -> [Message]
compactMessages toolWindow history =
  map clipToolResult (opening ++ concat (zipWith retain [0..] turns))
  where
    (preamble, requests) = break isRequest (retainToolBatches toolWindow history)
    opening = if null requests then preamble else map excerpt preamble
    turns = splitTurns requests
    turnCount = length turns
    retain index turn
      | index == turnCount - 1 = turn
      | index == 0 || index >= turnCount - 3 || any startsBatch turn = map excerpt turn
      | otherwise = filter keepNotice turn

isRequest :: Message -> Bool
isRequest UserMsg{} = True
isRequest _ = False

splitTurns :: [Message] -> [[Message]]
splitTurns [] = []
splitTurns (request : rest) =
  let (replies, next) = break isRequest rest
  in (request : replies) : splitTurns next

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
      | otherwise = message : skip remaining rest

keepNotice :: Message -> Bool
keepNotice SystemMsg{} = True
keepNotice GoalNoticeMsg{} = True
keepNotice _ = False

excerpt :: Message -> Message
excerpt (UserMsg content) = UserMsg (clipText content)
excerpt (AssistantMsg content calls) = AssistantMsg (clipText <$> content) calls
excerpt message = message

clipText :: T.Text -> T.Text
clipText content
  | T.compareLength content 2048 == GT =
      T.take 512 content <> "\n[Middle of message omitted by Hach]\n" <> T.takeEnd 512 content
  | otherwise = content

clipToolResult :: Message -> Message
clipToolResult (ToolMsg cid name output)
  | T.compareLength output 4096 == GT =
      ToolMsg cid name (T.take 1024 output <> "\n[Middle of tool result omitted by Hach]\n" <> T.takeEnd 1024 output)
clipToolResult message = message
