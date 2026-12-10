{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE DeriveGeneric #-}

module Hach.Types
  ( -- * Roles and Messages
    Role(..)
  , ToolCall(..)
  , ToolOutcome(..)
  , Message(..)
  , AssistantResponse(..)
  , parseCallArgs
  , TokenUsage(..)
  , mkTokenUsage
  , SessionTokenUsage(..)
  , initialSessionTokenUsage
  , addUsageToSession
  , validModelId
  , modelContextLimit
  , contextSaturationPercent

    -- * Tools & Schemas
  , ToolProfile(..)
  , ToolDef(..)
  , ToolResult(..)
  , toolResultToText

    -- * Goal Evaluation
  , GoalVerdict(..)
  , GoalEvaluation(..)
  , GoalStatus(..)
  , goalStatusName
  , GoalState(..)
  , initialGoalState
  , goalStateAt
  , goalStatusText
  , goalSummaryText
  , goalDurationText
  , goalTokensText
  , goalUnrecoverableReason
  , GoalErrorKind(..)
  , classifyCompletion
  , classifyError
  , unrecoverableKeywords

    -- * /goal Command Argument Parsing
  , goalClearAliases
  , maxGoalConditionLength
  , goalArgIsClear
  , goalKickoff
  , goalLength
  , goalLengthError

    -- * Agent Configuration & Results
  , ExternalAgent(..)
  , ExternalAgentConfig(..)
  , externalAgentConfig
  , externalAgentRunnerLabel
  , ToolExecutionOwner(..)
  , AgentConfig(..)
  , AgentResult(..)
  , TurnEvent(..)
  , ToolEvent(..)
  , GoalEvent(..)
  , SessionPolicyEvent(..)
  , AgentEvent
      ( TurnEv
      , ToolEv
      , GoalEv
      , SessionPolicyEv
      , EvTurnStart
      , EvPromptingLLM
      , EvInferenceRetry
      , EvLLMResponse
      , EvPartialResponse
      , EvToolCallDelta
      , EvToolCall
      , EvToolResult
      , EvPostToolContext
      , EvContextCompacted
      , EvTurnComplete
      , EvDone
      , EvWarning
      , EvError
      , EvGoalSet
      , EvGoalEvaluated
      , EvGoalEvaluationUsage
      , EvGoalAchieved
      , EvGoalFailed
      , EvGoalCleared
      , EvGoalBlocked
      , EvGoalCheckpoint
      , EvGoalUpdated
      , EvGoalMessage
      , EvPermissionDenied
      , EvPermissionAsk
      , EvPermissionModeChanged
      , EvHookTriggered
      , EvSessionSaved
      , EvNotificationSent
      )

    -- * Permissions
  , PermissionMode(..)
  , ToolAuthority(..)
  , permissionModeName
  , PermissionDecision(..)
  , PermissionDenial(..)
  , permissionDenialReason
  , interactiveAskDeniedReason
  , headlessAskDeniedReason
  , headlessAskBlockedMessage
  , headlessAskDeniedReasonPrefix
  , headlessAskBlockedPrefix
  , isHeadlessAskDeniedReason
  , RuleAction(..)
  , PermissionRule(..)

    -- * Sessions
  , SessionId
  , SessionInfo(..)
  , SessionEvent(..)

    -- * Hooks
  , HookEvent(..)
  , HookHandlerType(..)
  , HookHandler(..)
  , HookResult(..)
  , defaultHookResult

    -- * Subagents
  , AgentId(..)
  , AgentInfo(..)

    -- * Background Tasks
  , TaskId(..)
  , TaskInfo(..)

    -- * Git
  , GitStatusInfo(..)

    -- * Output Styles
  , OutputStyle(..)

    -- * Reasoning effort
  , EffortLevel(..)
  , effortLevelName
  , supportedEffortLevels
  , parseEffortLevel
  ) where

import Control.Applicative ((<|>))
import Data.Aeson
  ( FromJSON(..), ToJSON(..), FromJSONKey(..), ToJSONKey(..), Value, object, withObject, (.:), (.:?), (.!=), (.=)
  )
import qualified Data.Aeson as Aeson
import Data.Aeson.Types (FromJSONKeyFunction(..), Parser, parseMaybe, toJSONKeyText)
import qualified Data.ByteString.Lazy as LBS
import Data.Char (GeneralCategory(Format), generalCategory, isAlphaNum, isControl, isDigit, isSpace)
import Data.Foldable (find, toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Semigroup (Sum(..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Generics (Generic)

-- | Roles in the conversation.
data Role = RoleSystem | RoleUser | RoleAssistant | RoleTool
  deriving (Show, Eq, Enum, Bounded, Generic)

-- | A tool call emitted by the model.
data ToolCall = ToolCall
  { callId       :: !Text
  , functionName :: !Text
  , callArgsRaw  :: !Text
  } deriving (Show, Eq, Generic)

instance ToJSON ToolCall where
  toJSON ToolCall{..} = object
    [ "id" .= callId
    , "type" .= ("function" :: Text)
    , "function" .= object
        [ "name" .= functionName
        , "arguments" .= callArgsRaw
        ]
    ]

instance FromJSON ToolCall where
  parseJSON = withObject "ToolCall" $ \o -> do
    cid <- o .: "id"
    fObj <- o .: "function"
    fname <- fObj .: "name"
    rawArgs <- fObj .: "arguments" >>= parseToolArguments
    pure ToolCall
      { callId = cid
      , functionName = fname
      , callArgsRaw = rawArgs
      }

parseToolArguments :: Value -> Parser Text
parseToolArguments (Aeson.String t) = pure t
parseToolArguments v@(Aeson.Object _) = pure (encodeJsonText v)
parseToolArguments v@(Aeson.Array _) = pure (encodeJsonText v)
parseToolArguments _ = fail "expected arguments String, Object, or Array"

encodeJsonText :: Value -> Text
encodeJsonText = TE.decodeUtf8 . LBS.toStrict . Aeson.encode

-- | Safely parse raw JSON string arguments into an Aeson 'Value'.
parseCallArgs :: ToolCall -> Either String Value
parseCallArgs tc = Aeson.eitherDecodeStrict (TE.encodeUtf8 (callArgsRaw tc))

-- | Non-success outcome attached to a saved tool result message so resumed
-- transcripts render errors, denials, and cancellations faithfully while
-- wire encoding still sends a plain OpenAI tool message.
data ToolOutcome
  = ToolOutcomeError
  | ToolOutcomeDenied
  | ToolOutcomeCancelled
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)

instance ToJSON ToolOutcome where
  toJSON = \case
    ToolOutcomeError     -> Aeson.String "error"
    ToolOutcomeDenied    -> Aeson.String "denied"
    ToolOutcomeCancelled -> Aeson.String "cancelled"

instance FromJSON ToolOutcome where
  parseJSON = Aeson.withText "ToolOutcome" $ \case
    "error"     -> pure ToolOutcomeError
    "denied"    -> pure ToolOutcomeDenied
    "cancelled" -> pure ToolOutcomeCancelled
    other       -> fail ("Unknown hach_tool_status: " <> show other)

-- | Individual message in the dialogue.
data Message
  = SystemMsg !Text
  | UserMsg !Text
  | GoalGuidanceMsg !Text
  | GoalNoticeMsg !Text
  | AssistantMsg !(Maybe Text) ![ToolCall]
  | ToolMsg !Text !Text !Text -- callId, toolName, content
  | ToolOutcomeMsg !ToolOutcome !Text !Text !Text -- outcome, callId, toolName, content
  deriving (Show, Eq, Generic)

instance ToJSON Message where
  toJSON = \case
    SystemMsg c -> object
      [ "role" .= ("system" :: Text)
      , "content" .= c
      ]
    GoalGuidanceMsg c -> object ["role" .= ("user" :: Text), "content" .= c, "hach_goal_guidance" .= True]
    GoalNoticeMsg c -> object ["role" .= ("user" :: Text), "content" .= c, "hach_goal_notice" .= True]
    UserMsg c -> object
      [ "role" .= ("user" :: Text)
      , "content" .= c
      ]
    AssistantMsg mContent calls ->
      if null calls
        then object
          [ "role" .= ("assistant" :: Text)
          , "content" .= mContent
          ]
        else object
          [ "role" .= ("assistant" :: Text)
          , "content" .= mContent
          , "tool_calls" .= calls
          ]
    ToolMsg cid name c -> object
      [ "role" .= ("tool" :: Text)
      , "tool_call_id" .= cid
      , "name" .= name
      , "content" .= c
      ]
    ToolOutcomeMsg outcome cid name c -> object
      [ "role" .= ("tool" :: Text)
      , "tool_call_id" .= cid
      , "name" .= name
      , "content" .= c
      , "hach_tool_status" .= outcome
      ]

instance FromJSON Message where
  parseJSON = withObject "Message" $ \o -> do
    role <- o .: "role"
    case (role :: Text) of
      "system" -> SystemMsg <$> (o .: "content" >>= parseRequiredContent)
      "user" -> do
        notice <- o .:? "hach_goal_notice" .!= False
        guidance <- o .:? "hach_goal_guidance" .!= False
        let message
              | notice = GoalNoticeMsg
              | guidance = GoalGuidanceMsg
              | otherwise = UserMsg
        message <$> (o .: "content" >>= parseRequiredContent)
      "assistant" -> AssistantMsg <$> (o .:? "content" >>= parseOptionalContent) <*> (o .:? "tool_calls" .!= [])
      "tool" -> do
        mStatus <- o .:? "hach_tool_status"
        let ctor = maybe ToolMsg ToolOutcomeMsg mStatus
        ctor <$> o .: "tool_call_id" <*> (o .:? "name" .!= "") <*> (o .: "content" >>= parseRequiredContent)
      other -> fail ("Unknown message role: " <> show other)

parseOptionalContent :: Maybe Value -> Parser (Maybe Text)
parseOptionalContent Nothing = pure Nothing
parseOptionalContent (Just v) = Just <$> parseRequiredContent v

parseRequiredContent :: Value -> Parser Text
parseRequiredContent (Aeson.String t) = pure t
parseRequiredContent (Aeson.Array parts) = pure (flattenContentParts parts)
parseRequiredContent _ = fail "expected content String or Array of parts"

flattenContentParts :: Aeson.Array -> Text
flattenContentParts = T.concat . mapMaybe contentPartText . toList

contentPartText :: Value -> Maybe Text
contentPartText (Aeson.String t) = Just t
contentPartText (Aeson.Object o) = parseMaybe (.: "text") o
contentPartText _ = Nothing

-- | Token usage metadata for an inference turn.
data TokenUsage = TokenUsage
  { tuPromptTokens     :: !Int
  , tuCompletionTokens :: !Int
  , tuTotalTokens      :: !Int
  , tuCachedTokens     :: !Int
  , tuCost             :: !(Maybe Double)
  } deriving (Show, Eq, Generic)

-- | Smart constructor for simple token usage without cache or cost.
mkTokenUsage :: Int -> Int -> Int -> TokenUsage
mkTokenUsage p c t = TokenUsage p c t 0 Nothing

instance ToJSON TokenUsage where
  toJSON TokenUsage{..} = object $
    [ "prompt_tokens"     .= tuPromptTokens
    , "completion_tokens" .= tuCompletionTokens
    , "total_tokens"      .= tuTotalTokens
    , "cached_tokens"     .= tuCachedTokens
    ] ++ maybe [] (\c -> ["cost" .= c]) tuCost

firstJustM :: Monad m => [m (Maybe a)] -> m (Maybe a)
firstJustM [] = pure Nothing
firstJustM (act : rest) = act >>= maybe (firstJustM rest) (pure . Just)

parseCachedTokens :: Aeson.Object -> Parser Int
parseCachedTokens o = do
  mDetails <- o .:? "prompt_tokens_details"
  cachedFromDetails <- case mDetails of
    Just (Aeson.Object d) -> d .:? "cached_tokens" .!= 0
    _                     -> pure 0
  cachedDirect <- o .:? "cached_tokens" .!= 0
  cachedRead <- o .:? "cache_read_input_tokens" .!= 0
  pure (max cachedFromDetails (max cachedDirect cachedRead))

parseUpstreamCost :: Aeson.Object -> Parser (Maybe Double)
parseUpstreamCost cd = firstJustM
  [ cd .:? "upstream_inference_cost"
  , do
      mPromptCost <- cd .:? "upstream_inference_prompt_cost"
      mCompCost   <- cd .:? "upstream_inference_completions_cost"
      pure (getSum <$> (fmap Sum mPromptCost <> fmap Sum mCompCost))
  ]

parseCostDetails :: Aeson.Object -> Parser (Maybe Double)
parseCostDetails o = do
  mDetailsObj <- o .:? "cost_details"
  case mDetailsObj of
    Just (Aeson.Object cd) -> parseUpstreamCost cd
    _                      -> pure Nothing

parseTokenCost :: Aeson.Object -> Parser (Maybe Double)
parseTokenCost o = firstJustM
  [ o .:? "total_cost"
  , o .:? "cost"
  , parseCostDetails o
  ]

instance FromJSON TokenUsage where
  parseJSON = withObject "TokenUsage" $ \o -> do
    p <- o .:? "prompt_tokens"     .!= 0
    c <- o .:? "completion_tokens" .!= 0
    t <- o .:? "total_tokens"      .!= (p + c)
    cached <- parseCachedTokens o
    costVal <- parseTokenCost o
    pure TokenUsage
      { tuPromptTokens     = p
      , tuCompletionTokens = c
      , tuTotalTokens      = t
      , tuCachedTokens     = cached
      , tuCost             = costVal
      }

-- | Cumulative session token usage across multiple turns and operations.
data SessionTokenUsage = SessionTokenUsage
  { stuPromptTokens     :: !Int
  , stuCompletionTokens :: !Int
  , stuTotalTokens      :: !Int
  , stuCachedTokens     :: !Int
  , stuEvaluationTokens :: !Int
  , stuTotalCost        :: !(Maybe Double)
  } deriving (Show, Eq, Generic)

instance ToJSON SessionTokenUsage where
  toJSON SessionTokenUsage{..} = object $
    [ "prompt_tokens"     .= stuPromptTokens
    , "completion_tokens" .= stuCompletionTokens
    , "total_tokens"      .= stuTotalTokens
    , "cached_tokens"     .= stuCachedTokens
    , "evaluation_tokens" .= stuEvaluationTokens
    ] ++ maybe [] (\c -> ["total_cost" .= c]) stuTotalCost

instance FromJSON SessionTokenUsage where
  parseJSON = withObject "SessionTokenUsage" $ \o ->
    SessionTokenUsage
      <$> o .:? "prompt_tokens"     .!= 0
      <*> o .:? "completion_tokens" .!= 0
      <*> o .:? "total_tokens"      .!= 0
      <*> o .:? "cached_tokens"     .!= 0
      <*> o .:? "evaluation_tokens" .!= 0
      <*> o .:? "total_cost"

-- | Clean initial session usage.
initialSessionTokenUsage :: SessionTokenUsage
initialSessionTokenUsage = SessionTokenUsage 0 0 0 0 0 Nothing

-- | Accumulate turn usage into session totals.
addUsageToSession :: TokenUsage -> Bool -> SessionTokenUsage -> SessionTokenUsage
addUsageToSession u isEval s =
  let promptInc = tuPromptTokens u
      compInc   = tuCompletionTokens u
      totalInc  = tuTotalTokens u
      cacheInc  = tuCachedTokens u
      evalInc   = if isEval then totalInc else 0
      costInc   = case (stuTotalCost s, tuCost u) of
                    (Just c1, Just c2) -> Just (c1 + c2)
                    (Just c1, Nothing) -> Just c1
                    (Nothing, Just c2) -> Just c2
                    (Nothing, Nothing) -> Nothing
  in s
       { stuPromptTokens     = stuPromptTokens s + promptInc
       , stuCompletionTokens = stuCompletionTokens s + compInc
       , stuTotalTokens      = stuTotalTokens s + totalInc
       , stuCachedTokens     = stuCachedTokens s + cacheInc
       , stuEvaluationTokens = stuEvaluationTokens s + evalInc
       , stuTotalCost        = costInc
       }

validModelId :: Text -> Bool
validModelId model = not (T.null model) && T.length model <= 200
  && not (T.any (\c -> isSpace c || isControl c || generalCategory c == Format) model)

-- | Resolve a model's context limit from metadata, supporting exact IDs and aliases.
-- Returns 'Nothing' when metadata is missing or the model is not found.
modelContextLimit :: Map Text Int -> Text -> Maybe Int
modelContextLimit limits model =
  Map.lookup model limits
    <|> Map.lookup (T.toLower model) lowerLimits
    <|> (if "~" `T.isPrefixOf` model then Map.lookup (T.drop 1 model) limits else Map.lookup ("~" <> model) limits)
    <|> (if "~" `T.isPrefixOf` model then Map.lookup (T.toLower (T.drop 1 model)) lowerLimits else Map.lookup (T.toLower ("~" <> model)) lowerLimits)
  where
    lowerLimits = Map.mapKeys T.toLower limits

-- | Calculate context window saturation percentage (clamped to 0..100) given token count and context limit.
contextSaturationPercent :: Int -> Int -> Int
contextSaturationPercent tokens limit =
  if limit <= 0 then 0 else max 0 (min 100 ((tokens * 100) `div` limit))

-- | The model's response for a turn.
data AssistantResponse = AssistantResponse
  { respContent   :: !(Maybe Text)
  , respToolCalls :: ![ToolCall]
  , respUsage     :: !(Maybe TokenUsage)
  } deriving (Show, Eq, Generic)

instance ToJSON AssistantResponse where
  toJSON AssistantResponse{..} = object
    ( [ "content" .= respContent
      , "tool_calls" .= respToolCalls
      ]
      ++ maybe [] (\u -> ["usage" .= u]) respUsage
    )

instance FromJSON AssistantResponse where
  parseJSON = withObject "AssistantResponse" $ \o ->
    AssistantResponse
      <$> (o .:? "content" >>= parseOptionalContent)
      <*> (o .:? "tool_calls" .!= [])
      <*> o .:? "usage"

data ToolProfile = StandardTools | Slimline deriving (Eq, Show)

-- | Definition of a tool exposed to the model.
data ToolDef = ToolDef
  { toolName        :: !Text
  , toolDescription :: !Text
  , toolParameters  :: !Value
  } deriving (Show, Eq, Generic)

instance ToJSON ToolDef where
  toJSON ToolDef{..} = object
    [ "type" .= ("function" :: Text)
    , "function" .= object
        [ "name" .= toolName
        , "description" .= toolDescription
        , "parameters" .= toolParameters
        ]
    ]

instance FromJSON ToolDef where
  parseJSON = withObject "ToolDef" $ \o -> do
    fObj <- o .: "function"
    ToolDef
      <$> fObj .: "name"
      <*> fObj .: "description"
      <*> fObj .: "parameters"

-- | Result of executing a tool.
data ToolResult
  = ToolSuccess !Text
  | ToolError !Text
  deriving (Show, Eq, Generic)

instance ToJSON ToolResult where
  toJSON (ToolSuccess t) = object ["status" .= ("success" :: Text), "output" .= t]
  toJSON (ToolError err) = object ["status" .= ("error" :: Text), "error" .= err]

instance FromJSON ToolResult where
  parseJSON = withObject "ToolResult" $ \o -> do
    status <- o .: "status"
    case (status :: Text) of
      "success" -> ToolSuccess <$> o .: "output"
      "error"   -> ToolError <$> o .: "error"
      _         -> fail "Invalid ToolResult status"

-- | Render a tool result as text suitable for message content.
toolResultToText :: ToolResult -> Text
toolResultToText (ToolSuccess t) = t
toolResultToText (ToolError err) = "Error: " <> err

-- | Verdict returned by the goal evaluator LLM.
data GoalVerdict
  = GoalMet
  | GoalNotYetMet
  | GoalImpossible
  deriving (Show, Eq, Generic)

instance ToJSON GoalVerdict where
  toJSON = \case
    GoalMet         -> "met"
    GoalNotYetMet   -> "not_yet_met"
    GoalImpossible  -> "impossible"

instance FromJSON GoalVerdict where
  parseJSON = Aeson.withText "GoalVerdict" $ \v ->
    case v of
      "met"          -> pure GoalMet
      "not_yet_met"  -> pure GoalNotYetMet
      "impossible"   -> pure GoalImpossible
      other          -> fail ("Unknown goal verdict: " <> show other)

data GoalEvaluation
  = GoalEvaluation
    { geVerdict :: !GoalVerdict
    , geReason  :: !Text
    , geUsage   :: !(Maybe TokenUsage)
    }
  | GoalEvaluatorError !Text !(Maybe TokenUsage)
  deriving (Show, Eq, Generic)

instance FromJSON GoalEvaluation where
  parseJSON = withObject "GoalEvaluation" $ \o ->
    GoalEvaluation
      <$> o .: "verdict"
      <*> o .:? "reason" .!= ""
      <*> pure Nothing

-- | Lifecycle status of a session goal.
data GoalStatus
  = GoalActive
  | GoalAchieved
  | GoalFailed
  | GoalCleared
  deriving (Show, Eq, Generic)

-- | Canonical lowercase name of a goal status.
goalStatusName :: GoalStatus -> Text
goalStatusName = \case
  GoalActive   -> "active"
  GoalAchieved -> "achieved"
  GoalFailed   -> "failed"
  GoalCleared  -> "cleared"

instance ToJSON GoalStatus where
  toJSON = Aeson.String . goalStatusName

instance FromJSON GoalStatus where
  parseJSON = Aeson.withText "GoalStatus" $ \case
    "active"       -> pure GoalActive
    "achieved"     -> pure GoalAchieved
    "failed"       -> pure GoalFailed
    "cleared"      -> pure GoalCleared
    "GoalActive"   -> pure GoalActive
    "GoalAchieved" -> pure GoalAchieved
    "GoalFailed"   -> pure GoalFailed
    "GoalCleared"  -> pure GoalCleared
    other          -> fail ("Unknown goal status: " <> T.unpack other)

-- | Per-session goal condition store.
-- Holds one active condition at a time, plus evaluation metadata.
data GoalState = GoalState
  { gsCondition       :: !Text
  , gsStatus          :: !GoalStatus
  , gsTurnCount       :: !Int
  , gsLastReason      :: !(Maybe Text)
  , gsLastVerdict     :: !(Maybe GoalVerdict)
  , gsNoProgressCount :: !Int
  , gsStartedAt       :: !(Maybe Double)
  , gsElapsedSeconds  :: !Double
  , gsTokens          :: !Int
  } deriving (Show, Eq)

-- | Construct an active goal state from a condition.
initialGoalState :: Text -> GoalState
initialGoalState cond = GoalState
  { gsCondition       = cond
  , gsStatus          = GoalActive
  , gsTurnCount       = 0
  , gsLastReason      = Nothing
  , gsLastVerdict     = Nothing
  , gsNoProgressCount = 0
  , gsStartedAt       = Nothing
  , gsElapsedSeconds  = 0
  , gsTokens          = 0
  }

-- | Refresh an active goal with the current monotonic time in seconds.
goalStateAt :: Double -> GoalState -> GoalState
goalStateAt now gs
  | gsStatus gs /= GoalActive = gs
  | otherwise = case gsStartedAt gs of
      Nothing    -> gs { gsStartedAt = Just now }
      Just start -> gs { gsElapsedSeconds = max (gsElapsedSeconds gs) (now - start) }

goalDurationText :: Double -> Text
goalDurationText elapsed
  | seconds < 60 = showText seconds <> "s"
  | minutes < 60 = showText minutes <> "m " <> showText (seconds `mod` 60) <> "s"
  | otherwise = showText (minutes `div` 60) <> "h " <> showText (minutes `mod` 60) <> "m"
  where
    seconds = max 0 (floor (elapsed + 0.5) :: Integer)
    minutes = seconds `div` 60

goalTokensText :: Int -> Text
goalTokensText tokens
  | tokens >= 1000000 = scaled 1000000 <> "M"
  | tokens >= 1000 = scaled 1000 <> "k"
  | otherwise = showText tokens
  where
    scaled scale =
      let tenths = floor (toRational (fromIntegral tokens / scale :: Double) * 10 + 0.5) :: Integer
      in showText (tenths `div` 10) <> "." <> showText (tenths `mod` 10)

goalTurnText :: GoalState -> Text
goalTurnText gs = showText turns <> if turns == 1 then " turn" else " turns"
  where turns = gsTurnCount gs

goalSummaryText :: GoalState -> Text
goalSummaryText gs = T.intercalate " · "
  [goalDurationText (gsElapsedSeconds gs), goalTurnText gs, goalTokensText (gsTokens gs) <> " tokens"]

goalStatusText :: Maybe GoalState -> Text
goalStatusText = \case
  Just gs | gsStatus gs == GoalActive -> T.intercalate "\n" $
    [ "Goal active: " <> gsCondition gs <> " (" <> turns gs <> ")"
    , "Running for " <> goalDurationText (gsElapsedSeconds gs) <> " · " <> goalTokensText (gsTokens gs) <> " tokens"
    ] <> ["Last check: " <> reason | Just reason <- [gsLastReason gs], not (T.null reason)]
      <> ["/goal clear to stop early"]
  Just gs | gsStatus gs == GoalAchieved ->
    "Goal achieved: " <> gsCondition gs <> " (" <> goalSummaryText gs <> ")\n/goal <condition> to set another"
  _ -> "No goal set. Usage: /goal <condition>"
  where
    turns gs | gsTurnCount gs == 0 = "not yet evaluated"
             | otherwise = goalTurnText gs

showText :: Show a => a -> Text
showText = T.pack . show

-- | Classification of a completed turn's content for goal error handling.
data GoalErrorKind = GoalErrUnrecoverable | GoalErrTransient | GoalNoError
  deriving (Show, Eq)

-- | Classify the text returned by a completed agent turn.
-- Returns 'GoalErrUnrecoverable' for auth, credit, context-overflow,
-- and model-unavailable errors; 'GoalErrTransient' for other errors;
-- 'GoalNoError' for normal completions.
--
-- Only text carrying the explicit @"[API Error]: "@ prefix is treated as an
-- error, so normal model output that happens to mention words like "model"
-- or "credit" is left as 'GoalNoError'.
classifyCompletion :: Text -> GoalErrorKind
classifyCompletion content
  | not (errPrefix `T.isPrefixOf` content) = GoalNoError
  | otherwise = classifyError (T.drop (T.length errPrefix) content)
  where
    errPrefix = "[API Error]: "

classifyError :: Text -> GoalErrorKind
classifyError = maybe GoalErrTransient (const GoalErrUnrecoverable) . goalUnrecoverableReason

data PromptFailureView = PromptFailureView
  { pfvLower    :: !Text
  , pfvStatuses :: ![Text]
  , pfvWords    :: ![Text]
  }

-- | Pass a prompt failure, not assistant or tool output.
goalUnrecoverableReason :: Text -> Maybe Text
goalUnrecoverableReason err
  | isTransientFailure view = Nothing
  | otherwise = fst <$> find (\(_, rule) -> rule view) unrecoverableRules
  where
    view = parsePromptFailure err

parsePromptFailure :: Text -> PromptFailureView
parsePromptFailure err =
  PromptFailureView
    { pfvLower = lower
    , pfvStatuses = extractExplicitHttpStatuses lower
    , pfvWords = T.split (not . isIdentifierChar) lower
    }
  where
    lower = T.toLower (T.stripStart err)

isIdentifierChar :: Char -> Bool
isIdentifierChar c = isAlphaNum c || c == '_'

httpErrorPrefixes :: [Text]
httpErrorPrefixes =
  [ "openrouter api error (http "
  , "openai-compatible api error (http "
  , "opencode go api error (http "
  , "chatgpt (http "
  , "http "
  , "openrouter api error:"
  , "openai-compatible api error:"
  , "opencode go api error:"
  ]

extractExplicitHttpStatuses :: Text -> [Text]
extractExplicitHttpStatuses lower =
  mapMaybe (`extractStatusAfterPrefix` lower) httpErrorPrefixes

extractStatusAfterPrefix :: Text -> Text -> Maybe Text
extractStatusAfterPrefix prefix lower = do
  rest <- T.stripPrefix prefix lower
  let (code, suffix) = T.span isDigit (T.stripStart rest)
  if T.length code == 3 && hasStatusBoundary suffix
    then Just code
    else Nothing

hasStatusBoundary :: Text -> Bool
hasStatusBoundary suffix = case T.uncons suffix of
  Nothing -> True
  Just (c, _) -> isSpace c || c == ':' || c == ')'

isTransientHttpStatus :: Text -> Bool
isTransientHttpStatus code =
  code `elem` ["408", "425", "429"]
    || (T.length code == 3 && "5" `T.isPrefixOf` code)

isTransientFailure :: PromptFailureView -> Bool
isTransientFailure view =
  any isTransientHttpStatus (pfvStatuses view)
    || matchesErrorRule [] rateLimitPhrases view

matchesErrorRule :: [Text] -> [Text] -> PromptFailureView -> Bool
matchesErrorRule codes phrases view =
  any (`elem` pfvStatuses view) codes || any (`T.isInfixOf` pfvLower view) phrases

hasCreditWord :: PromptFailureView -> Bool
hasCreditWord = any ("credit" `T.isPrefixOf`) . pfvWords

hasModelUnavailablePhrase :: PromptFailureView -> Bool
hasModelUnavailablePhrase view =
  any (`T.isInfixOf` afterModel) modelUnavailablePhrases
  where
    afterModel = snd (T.breakOn "model" (pfvLower view))

modelUnavailablePhrases :: [Text]
modelUnavailablePhrases =
  ["not found", "unavailable", "does not exist", "not available", "unsupported"]

unrecoverableRules :: [(Text, PromptFailureView -> Bool)]
unrecoverableRules =
  [ ("authentication", matchesErrorRule ["401", "403"] authPhrases)
  , ("credits", \v -> matchesErrorRule ["402"] creditPhrases v || hasCreditWord v)
  , ("context overflow", matchesErrorRule [] contextPhrases)
  , ("model unavailable", \v -> matchesErrorRule ["404"] modelPhrases v || hasModelUnavailablePhrase v)
  ]

unrecoverableKeywords :: [Text]
unrecoverableKeywords = ["401", "403", "402", "404", "credit"]
  <> authPhrases <> creditPhrases <> contextPhrases <> modelPhrases

rateLimitPhrases, authPhrases, creditPhrases, contextPhrases, modelPhrases :: [Text]
rateLimitPhrases = ["rate limit", "rate_limit", "per-minute", "per minute", "per-second", "per second"]
authPhrases =
  [ "unauthorized", "unauthorised", "authentication", "invalid api key", "invalid api-key", "invalid key", "x-api-key"
  , "chatgpt sign-in was rejected", "the chatgpt connection lacks permission"
  , "this chatgpt account or workspace is ineligible for plan sharing"
  , "sign in with chatgpt", "chatgpt sign-in returned an invalid access token"
  , "check your chatgpt plan permissions", "chatgpt did not grant the permissions"
  , "chatgpt returned a different account"
  ]
creditPhrases =
  ["payment required", "billing", "insufficient funds", "insufficient balance", "insufficient quota"
  , "insufficient_funds", "insufficient_balance", "insufficient_quota"]
contextPhrases =
  ["context length", "context window", "context overflow", "prompt is too long", "input is too long"
  , "maximum input length", "maximum input tokens", "maximum context tokens"]
modelPhrases = ["unknown model", "no such model", "not_found_error"]

-- | Maximum length of a goal condition text.
maxGoalConditionLength :: Int
maxGoalConditionLength = 4000

-- | Aliases for clearing the goal via @/goal <alias>@.
goalClearAliases :: [Text]
goalClearAliases = ["clear", "stop", "off", "reset", "none", "cancel"]

-- | True when the @/goal@ argument is a bare clear-alias with no trailing
-- text, e.g. @/goal clear@ or @/goal stop@.  A condition whose first word
-- happens to be a clear alias — @/goal stop the server@ — is NOT a clear
-- command, because text follows the alias word.  The argument is the text
-- after the @\"/goal \"@ prefix (optionally with leading\/trailing spaces).
goalArgIsClear :: Text -> Bool
goalArgIsClear argText =
  let clean   = T.stripStart argText
      argWord = T.toLower (T.takeWhile (not . isSpace) clean)
      rest    = T.strip (T.dropWhile (not . isSpace) clean)
  in argWord `elem` goalClearAliases && T.null rest

goalKickoff :: Text -> Text
goalKickoff condition =
  "A session-scoped Stop hook is now active with condition: \"" <> condition
  <> "\". Briefly acknowledge the goal, then immediately start (or continue) working toward it: "
  <> "treat the condition itself as your directive and do not pause to ask the user what to do. "
  <> "The hook will block stopping until the condition holds. It auto-clears once the condition is met, "
  <> "so do not tell the user to run `/goal clear` after success; that is only for clearing a goal early."

-- | Pi checks the condition length in UTF-16 code units.
goalLength :: Text -> Int
goalLength = T.foldl' (\n c -> n + if c > '\xFFFF' then 2 else 1) 0

goalLengthError :: Text -> Text
goalLengthError condition = "Goal condition is limited to " <> showText maxGoalConditionLength
  <> " characters (got " <> showText (goalLength condition) <> ")"

data ExternalAgent = AntigravityAgent | GrokAgent
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)

data ExternalAgentConfig = ExternalAgentConfig
  { externalAgentProvider :: !Text
  , externalAgentName :: !Text
  , externalAgentRunner :: !Text
  , externalAgentLoginArgs :: ![String]
  , externalAgentStdioArgs :: ![String]
  }

externalAgentConfig :: ExternalAgent -> ExternalAgentConfig
externalAgentConfig AntigravityAgent =
  ExternalAgentConfig "antigravity" "Antigravity" "agy" ["acp", "--login"] ["acp", "--stdio"]
externalAgentConfig GrokAgent =
  ExternalAgentConfig "xai" "Grok Build" "grok" ["login", "--oauth"] ["agent", "stdio"]

externalAgentRunnerLabel :: ExternalAgent -> Text
externalAgentRunnerLabel agent = externalAgentName config <> " (" <> externalAgentRunner config <> ")"
  where config = externalAgentConfig agent

data ToolExecutionOwner
  = HachOwnedTools
  | ExternalAgentTools !ExternalAgent
  deriving (Show, Eq, Generic)

-- | Configuration parameters for the agent.
data AgentConfig = AgentConfig
  { cfgModel        :: !Text
  , cfgSystemPrompt :: !(Maybe Text)
  -- | Maximum number of agent turns. 'Nothing' means unlimited.
  , cfgMaxTurns     :: !(Maybe Int)
  -- | Spending ceiling in USD. 'Nothing' means unlimited.
  , cfgMaxBudgetUsd :: !(Maybe Double)
  -- | Response context token threshold for compaction. 'Nothing' disables it.
  , cfgAutoCompactLimit :: !(Maybe Int)
  } deriving (Show, Eq)

-- | Final result of running the agent harness.
data AgentResult
  = AgentCompleted !Text
  | AgentMaxTurnsReached !Int
  | AgentBudgetExceeded !Double !Double
  | AgentFailed !Text
  deriving (Show, Eq)

data TurnEvent
  = TurnStart !Int
  | PromptingLLM !Int
  | InferenceRetry !Text
  | LLMResponse !(Maybe Text) ![ToolCall] !(Maybe TokenUsage)
  | PartialResponse !Text
  | ContextCompacted
  | TurnComplete !Int
  | TurnDone !Text
  deriving (Show, Eq)

data ToolEvent
  = ToolCallDelta !Text
  | ToolCallStarted !Text !Text
  | ToolCallResult !Text !ToolResult
  | PostToolContext !Text
  deriving (Show, Eq)

data GoalEvent
  = GoalSetEv !Text
  | GoalEvaluatedEv !GoalVerdict !Text
  | GoalEvaluationUsageEv !TokenUsage
  | GoalAchievedEv !Text
  | GoalFailedEv !Text !Text
  | GoalClearedEv !Text
  | GoalBlockedEv !Text
  | GoalCheckpointEv !GoalState ![Message] !Double
  | GoalUpdatedEv !GoalState
  | GoalMessageEv !Text
  deriving (Show, Eq)

data SessionPolicyEvent
  = PolicyWarning !Text
  | PolicyError !Text
  | PermissionDeniedEv !Text !Text
  | PermissionAskEv !Int !Text !Text !Text
  | PermissionModeChangedEv !PermissionMode
  | HookTriggeredEv !Text !Text
  | SessionSavedEv !Text
  | NotificationSentEv !Text
  deriving (Show, Eq)

-- | Events emitted during harness execution for telemetry / UI rendering.
data AgentEvent
  = TurnEv !TurnEvent
  | ToolEv !ToolEvent
  | GoalEv !GoalEvent
  | SessionPolicyEv !SessionPolicyEvent
  deriving Eq

showCon1 :: Show a => String -> a -> Int -> ShowS
showCon1 name a p = showParen (p > 10) (showString name . showChar ' ' . showsPrec 11 a)

showCon2 :: (Show a, Show b) => String -> a -> b -> Int -> ShowS
showCon2 name a b p =
  showParen (p > 10) (showString name . showChar ' ' . showsPrec 11 a . showChar ' ' . showsPrec 11 b)

showCon3 :: (Show a, Show b, Show c) => String -> a -> b -> c -> Int -> ShowS
showCon3 name a b c p =
  showParen (p > 10)
    (showString name . showChar ' ' . showsPrec 11 a . showChar ' ' . showsPrec 11 b . showChar ' ' . showsPrec 11 c)

showCon4 :: (Show a, Show b, Show c, Show d) => String -> a -> b -> c -> d -> Int -> ShowS
showCon4 name a b c d p =
  showParen (p > 10)
    ( showString name . showChar ' ' . showsPrec 11 a . showChar ' ' . showsPrec 11 b
        . showChar ' ' . showsPrec 11 c . showChar ' ' . showsPrec 11 d
    )

showsPrecTurnEvent :: Int -> TurnEvent -> ShowS
showsPrecTurnEvent p = \case
  TurnStart n             -> showCon1 "EvTurnStart" n p
  PromptingLLM n          -> showCon1 "EvPromptingLLM" n p
  InferenceRetry msg      -> showCon1 "EvInferenceRetry" msg p
  LLMResponse c t u       -> showCon3 "EvLLMResponse" c t u p
  PartialResponse d       -> showCon1 "EvPartialResponse" d p
  ContextCompacted        -> showString "EvContextCompacted"
  TurnComplete n          -> showCon1 "EvTurnComplete" n p
  TurnDone ans            -> showCon1 "EvDone" ans p

showsPrecToolEvent :: Int -> ToolEvent -> ShowS
showsPrecToolEvent p = \case
  ToolCallDelta d         -> showCon1 "EvToolCallDelta" d p
  ToolCallStarted n a     -> showCon2 "EvToolCall" n a p
  ToolCallResult n r      -> showCon2 "EvToolResult" n r p
  PostToolContext ctx     -> showCon1 "EvPostToolContext" ctx p

showsPrecGoalEvent :: Int -> GoalEvent -> ShowS
showsPrecGoalEvent p = \case
  GoalSetEv c             -> showCon1 "EvGoalSet" c p
  GoalEvaluatedEv v r     -> showCon2 "EvGoalEvaluated" v r p
  GoalEvaluationUsageEv u -> showCon1 "EvGoalEvaluationUsage" u p
  GoalAchievedEv c        -> showCon1 "EvGoalAchieved" c p
  GoalFailedEv c r        -> showCon2 "EvGoalFailed" c r p
  GoalClearedEv c         -> showCon1 "EvGoalCleared" c p
  GoalBlockedEv c         -> showCon1 "EvGoalBlocked" c p
  GoalCheckpointEv g h s  -> showCon3 "EvGoalCheckpoint" g h s p
  GoalUpdatedEv g         -> showCon1 "EvGoalUpdated" g p
  GoalMessageEv m         -> showCon1 "EvGoalMessage" m p

showsPrecSessionPolicyEvent :: Int -> SessionPolicyEvent -> ShowS
showsPrecSessionPolicyEvent p = \case
  PolicyWarning m         -> showCon1 "EvWarning" m p
  PolicyError e           -> showCon1 "EvError" e p
  PermissionDeniedEv t r  -> showCon2 "EvPermissionDenied" t r p
  PermissionAskEv i t a r -> showCon4 "EvPermissionAsk" i t a r p
  PermissionModeChangedEv m -> showCon1 "EvPermissionModeChanged" m p
  HookTriggeredEv h m     -> showCon2 "EvHookTriggered" h m p
  SessionSavedEv s        -> showCon1 "EvSessionSaved" s p
  NotificationSentEv m    -> showCon1 "EvNotificationSent" m p

instance Show AgentEvent where
  showsPrec p = \case
    TurnEv e          -> showsPrecTurnEvent p e
    ToolEv e          -> showsPrecToolEvent p e
    GoalEv e          -> showsPrecGoalEvent p e
    SessionPolicyEv e -> showsPrecSessionPolicyEvent p e

pattern EvTurnStart :: Int -> AgentEvent
pattern EvTurnStart n = TurnEv (TurnStart n)

pattern EvPromptingLLM :: Int -> AgentEvent
pattern EvPromptingLLM n = TurnEv (PromptingLLM n)

pattern EvInferenceRetry :: Text -> AgentEvent
pattern EvInferenceRetry msg = TurnEv (InferenceRetry msg)

pattern EvLLMResponse :: Maybe Text -> [ToolCall] -> Maybe TokenUsage -> AgentEvent
pattern EvLLMResponse mContent calls mUsage = TurnEv (LLMResponse mContent calls mUsage)

pattern EvPartialResponse :: Text -> AgentEvent
pattern EvPartialResponse delta = TurnEv (PartialResponse delta)

pattern EvToolCallDelta :: Text -> AgentEvent
pattern EvToolCallDelta delta = ToolEv (ToolCallDelta delta)

pattern EvToolCall :: Text -> Text -> AgentEvent
pattern EvToolCall name args = ToolEv (ToolCallStarted name args)

pattern EvToolResult :: Text -> ToolResult -> AgentEvent
pattern EvToolResult name res = ToolEv (ToolCallResult name res)

pattern EvPostToolContext :: Text -> AgentEvent
pattern EvPostToolContext ctx = ToolEv (PostToolContext ctx)

pattern EvContextCompacted :: AgentEvent
pattern EvContextCompacted = TurnEv ContextCompacted

pattern EvTurnComplete :: Int -> AgentEvent
pattern EvTurnComplete n = TurnEv (TurnComplete n)

pattern EvDone :: Text -> AgentEvent
pattern EvDone ans = TurnEv (TurnDone ans)

pattern EvWarning :: Text -> AgentEvent
pattern EvWarning msg = SessionPolicyEv (PolicyWarning msg)

pattern EvError :: Text -> AgentEvent
pattern EvError err = SessionPolicyEv (PolicyError err)

pattern EvGoalSet :: Text -> AgentEvent
pattern EvGoalSet cond = GoalEv (GoalSetEv cond)

pattern EvGoalEvaluated :: GoalVerdict -> Text -> AgentEvent
pattern EvGoalEvaluated verdict reason = GoalEv (GoalEvaluatedEv verdict reason)

pattern EvGoalEvaluationUsage :: TokenUsage -> AgentEvent
pattern EvGoalEvaluationUsage usage = GoalEv (GoalEvaluationUsageEv usage)

pattern EvGoalAchieved :: Text -> AgentEvent
pattern EvGoalAchieved cond = GoalEv (GoalAchievedEv cond)

pattern EvGoalFailed :: Text -> Text -> AgentEvent
pattern EvGoalFailed cond reason = GoalEv (GoalFailedEv cond reason)

pattern EvGoalCleared :: Text -> AgentEvent
pattern EvGoalCleared cond = GoalEv (GoalClearedEv cond)

pattern EvGoalBlocked :: Text -> AgentEvent
pattern EvGoalBlocked cond = GoalEv (GoalBlockedEv cond)

pattern EvGoalCheckpoint :: GoalState -> [Message] -> Double -> AgentEvent
pattern EvGoalCheckpoint gs hist spent = GoalEv (GoalCheckpointEv gs hist spent)

pattern EvGoalUpdated :: GoalState -> AgentEvent
pattern EvGoalUpdated gs = GoalEv (GoalUpdatedEv gs)

pattern EvGoalMessage :: Text -> AgentEvent
pattern EvGoalMessage msg = GoalEv (GoalMessageEv msg)

pattern EvPermissionDenied :: Text -> Text -> AgentEvent
pattern EvPermissionDenied tool reason = SessionPolicyEv (PermissionDeniedEv tool reason)

pattern EvPermissionAsk :: Int -> Text -> Text -> Text -> AgentEvent
pattern EvPermissionAsk askId tool args reason = SessionPolicyEv (PermissionAskEv askId tool args reason)

pattern EvPermissionModeChanged :: PermissionMode -> AgentEvent
pattern EvPermissionModeChanged mode = SessionPolicyEv (PermissionModeChangedEv mode)

pattern EvHookTriggered :: Text -> Text -> AgentEvent
pattern EvHookTriggered hook msg = SessionPolicyEv (HookTriggeredEv hook msg)

pattern EvSessionSaved :: Text -> AgentEvent
pattern EvSessionSaved sid = SessionPolicyEv (SessionSavedEv sid)

pattern EvNotificationSent :: Text -> AgentEvent
pattern EvNotificationSent msg = SessionPolicyEv (NotificationSentEv msg)

{-# COMPLETE
  EvTurnStart, EvPromptingLLM, EvInferenceRetry, EvLLMResponse, EvPartialResponse,
  EvToolCallDelta, EvToolCall, EvToolResult, EvPostToolContext,
  EvContextCompacted, EvTurnComplete, EvDone,
  EvWarning, EvError,
  EvGoalSet, EvGoalEvaluated, EvGoalEvaluationUsage, EvGoalAchieved, EvGoalFailed,
  EvGoalCleared, EvGoalBlocked, EvGoalCheckpoint, EvGoalUpdated, EvGoalMessage,
  EvPermissionDenied, EvPermissionAsk, EvPermissionModeChanged,
  EvHookTriggered, EvSessionSaved, EvNotificationSent
  #-}

--------------------------------------------------------------------------------
-- Permissions
--------------------------------------------------------------------------------

-- | Six operating modes for the permission subsystem.
data PermissionMode
  = ModeDefault           -- ^ Ask for writes/commands
  | ModeAcceptEdits       -- ^ Auto-approve file edits, ask for commands
  | ModePlan              -- ^ Read-only, block all writes/commands
  | ModeAuto              -- ^ Classifier decides
  | ModeDontAsk           -- ^ Auto-approve all
  | ModeBypassPermissions -- ^ Skip all permission checks
  deriving (Show, Eq, Enum, Bounded, Generic)

-- | Canonical lowercase name of a permission mode, matching the spelling
-- used in settings JSON and on the command line.
permissionModeName :: PermissionMode -> Text
permissionModeName = \case
  ModeDefault           -> "default"
  ModeAcceptEdits       -> "acceptEdits"
  ModePlan              -> "plan"
  ModeAuto              -> "auto"
  ModeDontAsk           -> "dontAsk"
  ModeBypassPermissions -> "bypassPermissions"

instance ToJSON PermissionMode where
  toJSON = Aeson.String . permissionModeName

instance FromJSON PermissionMode where
  parseJSON = Aeson.withText "PermissionMode" $ \case
    "default"           -> pure ModeDefault
    "acceptEdits"       -> pure ModeAcceptEdits
    "plan"              -> pure ModePlan
    "auto"              -> pure ModeAuto
    "dontAsk"           -> pure ModeDontAsk
    "bypassPermissions" -> pure ModeBypassPermissions
    other               -> fail ("Unknown permission mode: " <> T.unpack other)

-- | Outcome of evaluating permission for an action.
data PermissionDecision
  = PermAllow
  | PermAsk !Text
  | PermDeny !Text
  deriving (Show, Eq, Generic)

instance ToJSON PermissionDecision where
  toJSON = \case
    PermAllow    -> object ["decision" .= ("allow" :: Text)]
    PermAsk msg  -> object ["decision" .= ("ask" :: Text), "reason" .= msg]
    PermDeny msg -> object ["decision" .= ("deny" :: Text), "reason" .= msg]

instance FromJSON PermissionDecision where
  parseJSON = withObject "PermissionDecision" $ \o -> do
    dec <- o .: "decision"
    case (dec :: Text) of
      "allow" -> pure PermAllow
      "ask"   -> PermAsk <$> (o .:? "reason" .!= "")
      "deny"  -> PermDeny <$> (o .:? "reason" .!= "")
      other   -> fail ("Unknown permission decision: " <> T.unpack other)

-- | Denial reason when an interactive (TUI) PermAsk is refused by the user.
interactiveAskDeniedReason :: Text
interactiveAskDeniedReason = "The user denied this tool call. Stop and ask the user how to proceed instead of retrying with another tool."

-- | Shared prefix for all headless PermAsk refusal reasons.
headlessAskDeniedReasonPrefix :: Text
headlessAskDeniedReasonPrefix = "No interactive approval available in --no-tui."

-- | Denial reason when headless mode cannot prompt for a PermAsk.
headlessAskDeniedReason :: PermissionMode -> ToolAuthority -> Text
headlessAskDeniedReason mode authority =
  headlessAskDeniedReasonPrefix <> headlessAskRecovery mode [authority]

-- | Shared prefix for all headless blocked task messages.
headlessAskBlockedPrefix :: Text
headlessAskBlockedPrefix =
  "Task blocked: every write and command was denied because --no-tui cannot prompt for approval."

-- | Final result text when every write/command in a run was a headless PermAsk deny.
headlessAskBlockedMessage :: PermissionMode -> [ToolAuthority] -> Text
headlessAskBlockedMessage mode authorities =
  headlessAskBlockedPrefix <> headlessAskRecovery mode authorities

headlessAskRecovery :: PermissionMode -> [ToolAuthority] -> Text
headlessAskRecovery mode authorities =
  " Run interactively. For built-in Hach tools, add a matching allow rule under permission_rules in .hach/settings.json."
    <> guidance
  where
    guidance
      | AuthorityCommand `elem` authorities =
          " For Bash, use run_command as the tool name."
            <> if mode `elem` [ModeDefault, ModeAcceptEdits, ModeAuto]
                 then " --permission-mode dontAsk approves all commands without a matching rule."
                 else ""
      | mode == ModeDefault && not (null authorities) && all (== AuthorityWorkspaceWrite) authorities =
          " Without a matching rule, --permission-mode acceptEdits allows file edits."
      | otherwise = ""

-- | Test whether a string is a headless PermAsk denial reason.
isHeadlessAskDeniedReason :: Text -> Bool
isHeadlessAskDeniedReason msg = headlessAskDeniedReasonPrefix `T.isInfixOf` msg

-- | Action in a permission rule.
data RuleAction = RuleAllow | RuleAsk | RuleDeny
  deriving (Show, Eq, Generic)

instance ToJSON RuleAction where
  toJSON = \case
    RuleAllow -> "allow"
    RuleAsk   -> "ask"
    RuleDeny  -> "deny"

instance FromJSON RuleAction where
  parseJSON = Aeson.withText "RuleAction" $ \case
    "allow" -> pure RuleAllow
    "ask"   -> pure RuleAsk
    "deny"  -> pure RuleDeny
    other   -> fail ("Unknown rule action: " <> T.unpack other)

-- | Why a permission check refused a call. Headless approval failures retain
-- the mode and resolved authority at the decision point, not in parsed prose.
data PermissionDenial
  = PolicyDenied !Text
  | ApprovalDenied !Text
  | HeadlessAskDenied !PermissionMode !ToolAuthority
  deriving (Show, Eq, Generic)

permissionDenialReason :: PermissionDenial -> Text
permissionDenialReason (PolicyDenied reason) = reason
permissionDenialReason (ApprovalDenied reason) = reason
permissionDenialReason (HeadlessAskDenied mode authority) = headlessAskDeniedReason mode authority

-- | Permission rule matching by tool and optional path glob.
data PermissionRule = PermissionRule
  { prAction   :: !RuleAction
  , prTool     :: !(Maybe Text)
  , prPathGlob :: !(Maybe Text)
  } deriving (Show, Eq, Generic)

instance ToJSON PermissionRule where
  toJSON PermissionRule{..} = object
    [ "action" .= prAction
    , "tool" .= prTool
    , "path" .= prPathGlob
    ]

instance FromJSON PermissionRule where
  parseJSON = withObject "PermissionRule" $ \o ->
    PermissionRule
      <$> o .: "action"
      <*> o .:? "tool"
      <*> (o .:? "path" .!= Nothing)

--------------------------------------------------------------------------------
-- Sessions
--------------------------------------------------------------------------------

-- | Unique identifier for a session.
type SessionId = Text

-- | Persistent metadata describing a recorded session.
data SessionInfo = SessionInfo
  { siId        :: !SessionId
  , siCreatedAt :: !Text
  , siModel     :: !Text
  , siTurns     :: !Int
  , siCostUsd   :: !Double
  , siProvider  :: !(Maybe Text)
  } deriving (Show, Eq, Generic)

instance ToJSON SessionInfo where
  toJSON SessionInfo{..} = object
    [ "id" .= siId
    , "created_at" .= siCreatedAt
    , "model" .= siModel
    , "turns" .= siTurns
    , "cost_usd" .= siCostUsd
    , "provider" .= siProvider
    ]

instance FromJSON SessionInfo where
  parseJSON = withObject "SessionInfo" $ \o ->
    SessionInfo
      <$> o .: "id"
      <*> o .: "created_at"
      <*> o .: "model"
      <*> o .:? "turns" .!= 0
      <*> o .:? "cost_usd" .!= 0.0
      <*> o .:? "provider"

-- | Event item stored in session JSONL lines.
data SessionEvent
  = SeMessage !Message
  | SeEvent !AgentEvent
  deriving (Show, Eq, Generic)

--------------------------------------------------------------------------------
-- Hooks
--------------------------------------------------------------------------------

-- | Hook event points in the agent lifecycle.
data HookEvent
  = HookPreToolUse
  | HookPostToolUse
  | HookUserPromptSubmit
  | HookStop
  | HookSessionStart
  | HookNotification
  | HookPreCompact
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)

-- | Authority required by a resolved tool capability.
data ToolAuthority
  = AuthorityRead
  | AuthorityWorkspaceWrite
  | AuthorityCommand
  | AuthorityInteraction
  deriving (Show, Eq)

-- | The settings-file name of a hook event.
hookEventName :: HookEvent -> Text
hookEventName = \case
  HookPreToolUse       -> "pre_tool_use"
  HookPostToolUse      -> "post_tool_use"
  HookUserPromptSubmit -> "user_prompt_submit"
  HookStop             -> "stop"
  HookSessionStart     -> "session_start"
  HookNotification     -> "notification"
  HookPreCompact       -> "pre_compact"

parseHookEventName :: Text -> Parser HookEvent
parseHookEventName = \case
  "pre_tool_use"       -> pure HookPreToolUse
  "post_tool_use"      -> pure HookPostToolUse
  "user_prompt_submit" -> pure HookUserPromptSubmit
  "stop"               -> pure HookStop
  "session_start"      -> pure HookSessionStart
  "notification"       -> pure HookNotification
  "pre_compact"        -> pure HookPreCompact
  other                -> fail ("Unknown hook event: " <> T.unpack other)

instance ToJSON HookEvent where
  toJSON = toJSON . hookEventName

instance FromJSON HookEvent where
  parseJSON = Aeson.withText "HookEvent" parseHookEventName

-- | Hook maps are keyed by event name, so they encode and decode as
-- @{"pre_tool_use": [...]}@ rather than aeson's default array of pairs.
instance ToJSONKey HookEvent where
  toJSONKey = toJSONKeyText hookEventName

instance FromJSONKey HookEvent where
  fromJSONKey = FromJSONKeyTextParser parseHookEventName

data HookHandlerType
  = HookCommand !Text
  | HookHttp !Text
  deriving (Show, Eq, Generic)

instance ToJSON HookHandlerType where
  toJSON = \case
    HookCommand cmd   -> object ["type" .= ("command" :: Text), "command" .= cmd]
    HookHttp url      -> object ["type" .= ("http" :: Text), "url" .= url]

instance FromJSON HookHandlerType where
  parseJSON = withObject "HookHandlerType" $ \o -> do
    t <- o .: "type"
    case (t :: Text) of
      "command" -> HookCommand <$> o .: "command"
      "http"    -> HookHttp <$> o .: "url"
      -- Rejected rather than accepted as a no-op: a silent mcp handler would
      -- allow every event it was meant to police (#203).
      "mcp"     -> fail "mcp hook handlers are not supported yet; use a command or http handler"
      other     -> fail ("Unknown hook handler type: " <> T.unpack other)

data HookHandler = HookHandler
  { hhType    :: !HookHandlerType
  , hhMatcher :: !(Maybe Text)  -- ^ Optional tool name matcher
  , hhAsync   :: !Bool
  } deriving (Show, Eq, Generic)

instance ToJSON HookHandler where
  toJSON HookHandler{..} = object
    [ "handler" .= hhType
    , "matcher" .= hhMatcher
    , "async"   .= hhAsync
    ]

instance FromJSON HookHandler where
  parseJSON = withObject "HookHandler" $ \o ->
    HookHandler
      <$> o .: "handler"
      <*> o .:? "matcher"
      <*> o .:? "async" .!= False

data HookResult = HookResult
  { hrDecision          :: !(Maybe PermissionDecision)
  , hrAdditionalContext :: !(Maybe Text)
  , hrModifiedInput     :: !(Maybe Value)
  , hrError             :: !(Maybe Text)
  } deriving (Show, Eq, Generic)

defaultHookResult :: HookResult
defaultHookResult = HookResult Nothing Nothing Nothing Nothing

instance ToJSON HookResult where
  toJSON HookResult{..} = object
    [ "permissionDecision" .= hrDecision
    , "additionalContext"  .= hrAdditionalContext
    , "modifiedToolInput"  .= hrModifiedInput
    , "error"              .= hrError
    ]

instance FromJSON HookResult where
  parseJSON = withObject "HookResult" $ \o ->
    HookResult
      <$> o .:? "permissionDecision"
      <*> o .:? "additionalContext"
      <*> o .:? "modifiedToolInput"
      <*> o .:? "error"

--------------------------------------------------------------------------------
-- Subagents
--------------------------------------------------------------------------------

newtype AgentId = AgentId { unAgentId :: Text }
  deriving (Show, Eq, Ord, Generic)

instance ToJSON AgentId where
  toJSON (AgentId t) = toJSON t

instance FromJSON AgentId where
  parseJSON v = AgentId <$> parseJSON v

data AgentInfo = AgentInfo
  { aiId     :: !AgentId
  , aiName   :: !Text
  , aiModel  :: !Text
  , aiStatus :: !Text
  } deriving (Show, Eq, Generic)

instance ToJSON AgentInfo where
  toJSON AgentInfo{..} = object
    [ "id" .= aiId
    , "name" .= aiName
    , "model" .= aiModel
    , "status" .= aiStatus
    ]

instance FromJSON AgentInfo where
  parseJSON = withObject "AgentInfo" $ \o ->
    AgentInfo
      <$> o .: "id"
      <*> o .: "name"
      <*> o .: "model"
      <*> o .: "status"

--------------------------------------------------------------------------------
-- Background Tasks
--------------------------------------------------------------------------------

newtype TaskId = TaskId { unTaskId :: Text }
  deriving (Show, Eq, Ord, Generic)

instance ToJSON TaskId where
  toJSON (TaskId t) = toJSON t

instance FromJSON TaskId where
  parseJSON v = TaskId <$> parseJSON v

data TaskInfo = TaskInfo
  { tiTaskId  :: !TaskId
  , tiCommand :: !Text
  , tiStatus  :: !Text
  , tiOutput  :: !Text
  } deriving (Show, Eq, Generic)

instance ToJSON TaskInfo where
  toJSON TaskInfo{..} = object
    [ "id" .= tiTaskId
    , "command" .= tiCommand
    , "status" .= tiStatus
    , "output" .= tiOutput
    ]

instance FromJSON TaskInfo where
  parseJSON = withObject "TaskInfo" $ \o ->
    TaskInfo
      <$> o .: "id"
      <*> o .: "command"
      <*> o .: "status"
      <*> o .:? "output" .!= ""

--------------------------------------------------------------------------------
-- Git
--------------------------------------------------------------------------------

data GitStatusInfo = GitStatusInfo
  { gsiBranch    :: !Text
  , gsiClean     :: !Bool
  , gsiModified  :: ![FilePath]
  , gsiUntracked :: ![FilePath]
  } deriving (Show, Eq, Generic)

instance ToJSON GitStatusInfo where
  toJSON GitStatusInfo{..} = object
    [ "branch" .= gsiBranch
    , "clean" .= gsiClean
    , "modified" .= gsiModified
    , "untracked" .= gsiUntracked
    ]

instance FromJSON GitStatusInfo where
  parseJSON = withObject "GitStatusInfo" $ \o ->
    GitStatusInfo
      <$> o .: "branch"
      <*> o .: "clean"
      <*> o .:? "modified" .!= []
      <*> o .:? "untracked" .!= []

--------------------------------------------------------------------------------
-- Reasoning effort
--------------------------------------------------------------------------------

-- | OpenRouter `reasoning.effort` values.
data EffortLevel
  = EffortMax
  | EffortXHigh
  | EffortHigh
  | EffortMedium
  | EffortLow
  | EffortMinimal
  | EffortNone
  deriving (Show, Eq, Enum, Bounded, Generic)

-- | Canonical lowercase name matching OpenRouter's effort vocabulary.
effortLevelName :: EffortLevel -> Text
effortLevelName = \case
  EffortMax     -> "max"
  EffortXHigh   -> "xhigh"
  EffortHigh    -> "high"
  EffortMedium  -> "medium"
  EffortLow     -> "low"
  EffortMinimal -> "minimal"
  EffortNone    -> "none"

-- | Supported `effort_level` strings, in descending-effort order.
supportedEffortLevels :: [Text]
supportedEffortLevels = fmap effortLevelName [minBound ..]

-- | Parse a configured effort string. Comparison is case-insensitive after
-- stripping whitespace. Unknown values are rejected rather than dropped.
parseEffortLevel :: Text -> Either String EffortLevel
parseEffortLevel raw =
  case T.toLower (T.strip raw) of
    "max"     -> Right EffortMax
    "xhigh"   -> Right EffortXHigh
    "high"    -> Right EffortHigh
    "medium"  -> Right EffortMedium
    "low"     -> Right EffortLow
    "minimal" -> Right EffortMinimal
    "none"    -> Right EffortNone
    _         ->
      Left
        ( "Unsupported effort_level: "
            <> T.unpack (T.strip raw)
            <> ". Supported values: "
            <> T.unpack (T.intercalate ", " supportedEffortLevels)
        )

instance ToJSON EffortLevel where
  toJSON = Aeson.String . effortLevelName

instance FromJSON EffortLevel where
  parseJSON = Aeson.withText "EffortLevel" $ \t ->
    case parseEffortLevel t of
      Right e  -> pure e
      Left err -> fail err

--------------------------------------------------------------------------------
-- Output Styles
--------------------------------------------------------------------------------

data OutputStyle
  = StyleDefault
  | StyleConcise
  | StyleExplanatory
  | StyleCodeOnly
  | StyleCustom !Text
  deriving (Show, Eq, Generic)

instance ToJSON OutputStyle where
  toJSON = \case
    StyleDefault     -> "default"
    StyleConcise     -> "concise"
    StyleExplanatory -> "explanatory"
    StyleCodeOnly    -> "code_only"
    StyleCustom t    -> toJSON t

instance FromJSON OutputStyle where
  parseJSON = Aeson.withText "OutputStyle" $ \case
    "default"     -> pure StyleDefault
    "concise"     -> pure StyleConcise
    "explanatory" -> pure StyleExplanatory
    "code_only"   -> pure StyleCodeOnly
    other         -> pure (StyleCustom other)
