module Hach.GoalCommand (GoalCommand(..), parseGoalCommand) where

import Data.Char (isSpace)
import Data.Text (Text)
import qualified Data.Text as T
import Hach.Types (goalArgIsClear, goalLength, goalLengthError, maxGoalConditionLength)

data GoalCommand = GoalStatusQuery | ClearGoal | SetGoal !Text | InvalidGoal !Text
  deriving (Eq, Show)

parseGoalCommand :: Text -> Maybe GoalCommand
parseGoalCommand prompt = case T.break isSpace (T.strip prompt) of
  ("/goal", args)
    | T.null condition -> Just GoalStatusQuery
    | goalArgIsClear condition -> Just ClearGoal
    | goalLength condition > maxGoalConditionLength -> Just (InvalidGoal (goalLengthError condition))
    | otherwise -> Just (SetGoal condition)
    where condition = T.strip args
  _ -> Nothing
