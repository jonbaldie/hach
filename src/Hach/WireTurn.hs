-- | Partition session messages at provider message boundaries without losing
-- the goal metadata needed when the same history is checkpointed.
module Hach.WireTurn (WireTurn, wireTurns, sessionMessages, providerMessage) where

import Data.List.NonEmpty (NonEmpty(..))
import Hach.Types (Message(..))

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
  ToolErrorMsg cid name err -> alone (ToolMsg cid name err)
  ToolDeniedMsg cid name reason -> alone (ToolMsg cid name reason)
  ToolCancelledMsg cid name note -> alone (ToolMsg cid name note)
  _ -> alone first
  where
    alone wire = WireTurn (first :| []) wire : wireTurns rest
    pair left next right more =
      WireTurn (first :| [next]) (UserMsg (left <> "\n\n" <> right)) : wireTurns more
