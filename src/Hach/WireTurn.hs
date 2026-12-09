{-# LANGUAGE OverloadedStrings #-}

-- | Partition session messages at provider message boundaries without losing
-- the goal metadata needed when the same history is checkpointed.
module Hach.WireTurn (WireTurn, wireTurns, sessionMessages, providerMessage, markAcpMessage, markAcpCall) where

import Data.List (unfoldr)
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
wireTurns = unfoldr stepWireTurn

stepWireTurn :: [Message] -> Maybe (WireTurn, [Message])
stepWireTurn [] = Nothing
stepWireTurn (first : rest) = Just $ case first of
  GoalGuidanceMsg guidance -> pairGoalTurn first guidance rest False
  GoalNoticeMsg note -> pairGoalTurn first note rest True
  AssistantMsg content calls
    | isAcpAssistantCalls calls -> acpAssistantTurn first content rest
  _ -> (WireTurn (first :| []) (wireSingleMessage first), rest)

pairGoalTurn :: Message -> Text -> [Message] -> Bool -> (WireTurn, [Message])
pairGoalTurn first prefix rest allowGuidance = case rest of
  next@(UserMsg prompt) : more ->
    (WireTurn (first :| [next]) (UserMsg (prefix <> "\n\n" <> prompt)), more)
  next@(GoalGuidanceMsg guidance) : more | allowGuidance ->
    (WireTurn (first :| [next]) (UserMsg (prefix <> "\n\n" <> guidance)), more)
  _ -> (WireTurn (first :| []) (UserMsg prefix), rest)

isAcpAssistantCalls :: [ToolCall] -> Bool
isAcpAssistantCalls calls = not (null calls) && all (isAcpId . callId) calls

acpAssistantTurn :: Message -> Maybe Text -> [Message] -> (WireTurn, [Message])
acpAssistantTurn first content rest =
  let (outcomes, more) = span acpOutcome rest
      historical = T.intercalate "\n" (maybeToList content ++ map describe outcomes)
  in (WireTurn (first :| outcomes) (AssistantMsg (Just historical) []), more)

wireSingleMessage :: Message -> Message
wireSingleMessage msg = case msg of
  ToolMsg cid name _ | isAcpId cid ->
    AssistantMsg (Just (historicalTool name "success")) []
  ToolOutcomeMsg _ cid name content
    | isAcpId cid -> AssistantMsg (Just (describe msg)) []
    | otherwise -> ToolMsg cid name content
  _ -> msg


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
