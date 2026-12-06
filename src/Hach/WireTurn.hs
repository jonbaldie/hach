{-# LANGUAGE OverloadedStrings #-}

-- | Partition session messages at provider message boundaries without losing
-- the goal metadata needed when the same history is checkpointed.
module Hach.WireTurn (WireTurn, wireTurns, sessionMessages, providerMessage, markAcpMessage, markAcpCall) where

import Data.List.NonEmpty (NonEmpty(..))
import Data.Maybe (maybeToList)
import Data.Text (Text)
import qualified Data.Text as T
import Hach.Types (Message(..), ToolCall(..), ToolOutcome(..))

data WireTurn = WireTurn
  { sessionMessages :: NonEmpty Message
  , providerMessage :: Message
  }

wireTurns :: [Message] -> [WireTurn]
wireTurns [] = []
wireTurns (first : rest) = case first of
  GoalGuidanceMsg guidance -> case rest of
    next@(UserMsg prompt) : more -> pair guidance next prompt more
    _ -> alone (UserMsg guidance)
  GoalNoticeMsg note -> case rest of
    next@(UserMsg prompt) : more -> pair note next prompt more
    next@(GoalGuidanceMsg guidance) : more -> pair note next guidance more
    _ -> alone (UserMsg note)
  AssistantMsg content calls
    | not (null calls), all (isAcpId . callId) calls ->
        let (outcomes, more) = span acpOutcome rest
            descriptions = map describe outcomes
            historical = T.intercalate "\n" (maybeToList content ++ descriptions)
        in WireTurn (first :| outcomes) (AssistantMsg (Just historical) []) : wireTurns more
  ToolMsg cid name _ | isAcpId cid -> alone (AssistantMsg (Just (historicalTool name "success")) [])
  ToolOutcomeMsg _ cid name content
    | isAcpId cid -> alone (AssistantMsg (Just (describe first)) [])
    | otherwise -> alone (ToolMsg cid name content)
  _ -> alone first
  where
    alone wire = WireTurn (first :| []) wire : wireTurns rest
    pair left next right more =
      WireTurn (first :| [next]) (UserMsg (left <> "\n\n" <> right)) : wireTurns more


-- ACP tool IDs are local to the runner. Keep the pairing in the session and
-- give HTTP providers a textual record instead of replaying foreign calls.
acpIdPrefix :: Text
acpIdPrefix = "hach-acp:"

isAcpId :: Text -> Bool
isAcpId = T.isPrefixOf acpIdPrefix

markAcpCall :: ToolCall -> ToolCall
markAcpCall call = call { callId = markAcpId (callId call) }

markAcpId :: Text -> Text
markAcpId cid
  | isAcpId cid = cid
  | otherwise = acpIdPrefix <> cid

markAcpMessage :: Message -> Message
markAcpMessage (AssistantMsg content calls) = AssistantMsg content (map markAcpCall calls)
markAcpMessage (ToolMsg cid name content) = ToolMsg (markAcpId cid) name content
markAcpMessage (ToolOutcomeMsg status cid name content) =
  ToolOutcomeMsg status (markAcpId cid) name content
markAcpMessage msg = msg

acpOutcome :: Message -> Bool
acpOutcome (ToolMsg cid _ _) = isAcpId cid
acpOutcome (ToolOutcomeMsg _ cid _ _) = isAcpId cid
acpOutcome _ = False

describe :: Message -> Text
describe (ToolMsg _ name _) = historicalTool name "success"
describe (ToolOutcomeMsg status _ name _) = historicalTool name $ case status of
  ToolOutcomeError -> "error"
  ToolOutcomeDenied -> "denied"
  ToolOutcomeCancelled -> "cancelled"
describe _ = ""

historicalTool :: Text -> Text -> Text
historicalTool name status = "[Prior ACP tool " <> T.pack (show name) <> ": " <> status <> "]"
