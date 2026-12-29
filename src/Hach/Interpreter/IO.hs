{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.Interpreter.IO
  ( IOEnv(..)
  , ModelCatalogEndpoint
  , ModelCatalog
  , catalogEntriesFor
  , endpointCatalogLoaded
  , endpointCatalogEntries
  , lookupModelCatalog
  , replaceEndpointCatalog
  , readIOModelCatalog
  , replaceIOModelCatalog
  , IOEnvPermissions(..)
  , initializeProjectWorkspace
  , defaultIOEnvPermissions
  , newIOEnv
  , newIOEnvWithPermissions
  , setIOPermissionMode
  , currentIOPermissionMode
  , ioSkillCommandPolicy
  , currentIOWorkspace
  , currentIOWorkspaceScope
  , currentIOWorktree
  , ioAlgebra
  , ioAlgebraWithLog
  , ioAlgebraWithAsyncHookFailure
  , renderEventIO
  , runIO
  , evaluatorSystemPrompt
  , parseGoalEvaluation
  , evaluateGoalIOWithTimeout
  , chatRequestFor
  , sessionInference
  ) where

import Hach.Core
import Hach.Critic
  ( CriticPlan(..)
  , ResolvedCritic(..)
  , consultCriticWith
  , renderTranscriptForReview
  , resolveLiveCriticWithCatalog
  )
import Hach.ChatGPT.Responses (ResponsesReplay, sendChatGPTResponsesWithRetry)
import Hach.Env (EnvConfig(envConnection, envModel), InferenceFlags(..), StartupConfig, inferenceEnvNames, noInferenceFlags, readDotEnv, resolveStoredInferenceConfig, withholdUntrustedDotEnv)
import qualified Hach.Git as Git
import Hach.Hooks (executeHooks)
import Hach.Memory (ProjectInitializationResult(..), initializeWorkspaceInstructionsFile, loadHierarchicalMemory, resolveMemoryImports)
import Hach.Notifications (sendDesktopNotification)
import Hach.Paths (Workspace(..), relativeToWorkspace, resolveWorkspacePath)
import Hach.Exception (trySync)
import Hach.Inference
import Hach.Permissions (evalPermission, evalPermissionForAuthorityPaths, extractPathArg)
import qualified Hach.Sessions as Sessions
import Hach.Settings (GoalAvailability(..), defaultSettings, goalAvailability)
import Hach.Skills (Skill(..), SkillCommandPolicy, SkillSource(..))
import Hach.Tools
import Hach.Types
import Hach.UsageTelemetry (UsageTelemetrySink, recordTelemetryEvent, recordTelemetryEventForEpoch)
import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race, wait, withAsync)
import Control.Exception (IOException, try)
import Control.Monad (when)
import qualified Data.Aeson as Aeson
import Data.Aeson ((.:), (.:?), (.=))
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString.Lazy as BSL
import Data.Char (isAlphaNum, isAscii)
import Data.Either (fromRight)
import Data.Foldable (forM_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (find, nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import GHC.Clock (getMonotonicTime)
import Network.HTTP.Client (Manager)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (stderr)

-- | Create the active project's 'CLAUDE.md' without replacing an existing file.
-- The active workspace is read at action time so worktree switches are honoured.
initializeProjectWorkspace :: IOEnv -> IO ProjectInitializationResult
initializeProjectWorkspace env =
  currentIOWorkspace env >>= initializeWorkspaceInstructionsFile

-- | Static permission and hook configuration threaded from CLI flags and
-- layered settings into the IO interpreter.
data IOEnvPermissions = IOEnvPermissions
  { iopInitialMode :: !PermissionMode
  , iopRules       :: ![PermissionRule]
  , iopHooks       :: !(Map HookEvent [HookHandler])
  }

-- | Open defaults: ask-by-default policy with no rules or hooks configured.
defaultIOEnvPermissions :: IOEnvPermissions
defaultIOEnvPermissions = IOEnvPermissions ModeDefault [] Map.empty

-- | Live permission runtime. Rules and hooks are fixed for the session; the
-- mode is mutable so slash commands can switch enforcement mid-session.
data PermissionRuntime = PermissionRuntime
  { prtMode           :: !(IORef PermissionMode)
  , prtModeBeforePlan :: !(IORef (Maybe PermissionMode))
  , prtRules          :: ![PermissionRule]
  , prtHooks          :: !(Map HookEvent [HookHandler])
  }

-- | Runtime environment for executing an agent harness in real IO.
data IOEnv = IOEnv
  { ioManager          :: !Manager
  , ioPlanReplay       :: !(IORef (Maybe ResponsesReplay))
  , ioConnection       :: !InferenceConnection
  , ioModel            :: !Text
  , ioWorkspace        :: !FilePath
  , ioToolProfile      :: !ToolProfile
  , ioWorkingDirs      :: ![FilePath]
  , ioCurrentWorkspace :: !(IORef FilePath)
  , ioCurrentWorktree  :: !(IORef (Maybe FilePath))
  , ioVerbose          :: !Bool
  , ioPerms            :: !PermissionRuntime
  , ioSessionId          :: !Text
  , ioEffortLevel        :: !(Maybe EffortLevel)
  , ioImplicitEffort     :: !(Maybe EffortLevel)
  , ioModelCatalogRef    :: !(IORef ModelCatalog)
  , ioCriticPlan         :: !CriticPlan
  , ioUsageTelemetry    :: !(Maybe UsageTelemetrySink)
  , ioTelemetryEpoch    :: !(Maybe Int)
  , ioLastGoalEvalTarget :: !(IORef (Maybe (Text, Text)))
  , ioResolveAsk        :: Text -> Text -> Text -> IO (Maybe PermissionDenial)
  }

-- | Initialize a new 'IOEnv' for the default OpenRouter connection with the
-- given key and open permission defaults.
newIOEnv :: Text -> Text -> FilePath -> Bool -> IO IOEnv
newIOEnv apiKey = newIOEnvWithPermissions defaultIOEnvPermissions (openRouterConnection apiKey)

-- | Initialize a new 'IOEnv' with an inference connection and explicit
-- permission mode, rules, and hooks.
newIOEnvWithPermissions
  :: IOEnvPermissions -> InferenceConnection -> Text -> FilePath -> Bool -> IO IOEnv
newIOEnvWithPermissions perms conn model workspace verbose = do
  sessionId <- Sessions.generateSessionId
  mgr <- newInferenceManager
  replay <- newIORef Nothing
  modeRef <- newIORef (iopInitialMode perms)
  modeBeforePlanRef <- newIORef Nothing
  wsRef <- newIORef workspace
  wtRef <- newIORef Nothing
  catalogRef <- newIORef Map.empty
  goalEvalTargetRef <- newIORef Nothing
  pure IOEnv
    { ioManager           = mgr
    , ioPlanReplay        = replay
    , ioConnection        = conn
    , ioModel             = model
    , ioWorkspace         = workspace
    , ioToolProfile       = StandardTools
    , ioWorkingDirs       = []
    , ioCurrentWorkspace  = wsRef
    , ioCurrentWorktree   = wtRef
    , ioVerbose           = verbose
    , ioPerms             = PermissionRuntime modeRef modeBeforePlanRef (iopRules perms) (iopHooks perms)
    , ioSessionId          = sessionId
    , ioEffortLevel        = Nothing
    , ioImplicitEffort     = Nothing
    , ioModelCatalogRef    = catalogRef
    , ioCriticPlan         = CriticInheritPrimary Nothing Nothing
    , ioUsageTelemetry    = Nothing
    , ioTelemetryEpoch    = Nothing
    , ioLastGoalEvalTarget = goalEvalTargetRef
    , ioResolveAsk        = \tool args _ -> do
        mode <- readIORef modeRef
        let auth = case resolveTool (ToolCall "" tool args) of
              Just (Right resolved) -> resolvedToolAuthority resolved
              _ | Just (_, a) <- resolveToolIdentity tool -> a
              _ -> AuthorityCommand
        pure (Just (HeadlessAskDenied mode auth))
    }

-- | Switch the live permission mode; subsequent tool calls are checked
-- against the new mode. Entering plan mode remembers the prior mode once,
-- while any other explicit selection replaces it and clears that saved mode.
setIOPermissionMode :: IOEnv -> PermissionMode -> IO ()
setIOPermissionMode env mode = do
  let runtime = ioPerms env
  current <- readIORef (prtMode runtime)
  if mode == ModePlan
    then when (current /= ModePlan) $
      writeIORef (prtModeBeforePlan runtime) (Just current)
    else writeIORef (prtModeBeforePlan runtime) Nothing
  writeIORef (prtMode runtime) mode

-- | Leave plan mode and restore the permission mode that was active before it.
-- Sessions that started in plan mode have no saved mode, so they return to the
-- ordinary default policy.
restoreIOPermissionMode :: IOEnv -> IO PermissionMode
restoreIOPermissionMode env = do
  let runtime = ioPerms env
  saved <- readIORef (prtModeBeforePlan runtime)
  let restored = fromMaybe ModeDefault saved
  writeIORef (prtModeBeforePlan runtime) Nothing
  writeIORef (prtMode runtime) restored
  pure restored

-- | Read the currently active permission mode.
currentIOPermissionMode :: IOEnv -> IO PermissionMode
currentIOPermissionMode = readIORef . prtMode . ioPerms

-- | Apply the workspace trust boundary before a slash-invoked skill can run
-- shell content. Global skills are user-owned; workspace skills are trusted by
-- the saved workspace decision or by the ordinary command permission policy.
ioSkillCommandPolicy :: IOEnv -> SkillCommandPolicy
ioSkillCommandPolicy env skill command =
  case skillSource skill of
    SkillGlobal -> pure (Right ())
    SkillWorkspace -> currentIOWorkspace env >>= goalAvailability >>= \case
      GoalAvailable -> pure (Right ())
      GoalUnavailable reason -> pure (Left reason)
      GoalNeedsTrust _ -> ioPermissionHandler env "run_command" args
        >>= pure . maybe (Right ()) (Left . permissionDenialReason)
  where
    args = TE.decodeUtf8 (BSL.toStrict (Aeson.encode (Aeson.object
      [ "command" .= command
      , "timeout" .= (10 :: Int)
      ])))

-- | Read the currently active workspace directory.
currentIOWorkspace :: IOEnv -> IO FilePath
currentIOWorkspace = readIORef . ioCurrentWorkspace

-- | Every directory tools may reach right now: the active workspace (which
-- follows worktree entry and exit) plus the session's additional working
-- directories.
currentIOWorkspaceScope :: IOEnv -> IO Workspace
currentIOWorkspaceScope env =
  flip Workspace (ioWorkingDirs env) <$> currentIOWorkspace env

-- | Read the currently active worktree directory, if inside one.
currentIOWorktree :: IOEnv -> IO (Maybe FilePath)
currentIOWorktree = readIORef . ioCurrentWorktree

readIOModelCatalog :: IOEnv -> IO ModelCatalog
readIOModelCatalog = readIORef . ioModelCatalogRef

replaceIOModelCatalog :: IOEnv -> InferenceInterface -> Text -> [ModelInfo] -> IO ()
replaceIOModelCatalog env iface endpoint entries =
  atomicModifyIORef' (ioModelCatalogRef env) $ \catalog ->
    (replaceEndpointCatalog iface endpoint entries catalog, ())

data RenderedEvent
  = RenderSilent
  | RenderVerboseLines ![Text]
  | RenderVerboseChunk !Text
  | RenderNotice !Text

-- | Format and print events to the console for CLI observability.
-- With @verbose@ off (@--print@ / @-p@) nothing reaches stdout: the caller
-- prints the formatted result there.
renderEventIO :: Bool -> AgentEvent -> IO ()
renderEventIO verbose = emitRenderedEvent verbose . renderAgentEvent

renderAgentEvent :: AgentEvent -> RenderedEvent
renderAgentEvent = \case
  TurnEv e          -> renderTurnEvent e
  ToolEv e          -> renderToolEvent e
  GoalEv e          -> renderGoalEvent e
  SessionPolicyEv e -> renderSessionPolicyEvent e

emitRenderedEvent :: Bool -> RenderedEvent -> IO ()
emitRenderedEvent verbose = \case
  RenderSilent -> pure ()
  RenderVerboseLines ls -> when verbose (mapM_ TIO.putStrLn ls)
  RenderVerboseChunk chunk -> when verbose (TIO.putStr chunk)
  RenderNotice msg ->
    -- Quiet runs ('--print' / '-p') reserve stdout for the final answer,
    -- so notices move to stderr instead of disappearing.
    (if verbose then TIO.putStrLn else TIO.hPutStrLn stderr) msg

renderTurnEvent :: TurnEvent -> RenderedEvent
renderTurnEvent = \case
  TurnStart n ->
    RenderVerboseLines ["\n=== Turn " <> showText n <> " ==="]
  PromptingLLM msgCount ->
    RenderVerboseLines ["-> Prompting LLM with " <> showText msgCount <> " messages in context..."]
  InferenceRetry msg ->
    RenderNotice msg
  LLMResponse mContent calls mUsage ->
    RenderVerboseLines (formatLLMResponseLines mContent calls mUsage)
  PrimaryErrorUsage usage ->
    RenderVerboseLines [formatPrimaryErrorUsageLine usage]
  PartialResponse delta ->
    RenderVerboseChunk delta
  ContextCompacted ->
    RenderSilent
  TurnComplete n ->
    RenderVerboseLines ["--- Completed Turn " <> showText n <> " ---"]
  TurnDone ans ->
    RenderVerboseLines
      [ "\n==================== Final Answer ===================="
      , ans
      , "======================================================"
      ]

formatLLMResponseLines :: Maybe Text -> [ToolCall] -> Maybe TokenUsage -> [Text]
formatLLMResponseLines mContent calls mUsage =
  usageLines <> contentLines <> callLines
  where
    usageLines = case mUsage of
      Just TokenUsage{..} ->
        [ "<- Context tokens: " <> showText tuTotalTokens
            <> " (prompt: " <> showText tuPromptTokens
            <> ", completion: " <> showText tuCompletionTokens <> ")"
        ]
      Nothing -> []
    contentLines = case mContent of
      Just c | not (T.null c) -> ["<- Assistant:", c]
      _ -> []
    callLines =
      ["<- Assistant requested " <> showText (length calls) <> " tool call(s)" | not (null calls)]

formatPrimaryErrorUsageLine :: TokenUsage -> Text
formatPrimaryErrorUsageLine TokenUsage{..} =
  "\n[Primary Error Usage] " <> showText tuPromptTokens <> " prompt, "
    <> showText tuCompletionTokens <> " completion, "
    <> showText tuTotalTokens <> " total tokens"

renderToolEvent :: ToolEvent -> RenderedEvent
renderToolEvent = \case
  ToolCallDelta delta ->
    RenderVerboseChunk delta
  ToolCallStarted name args ->
    RenderVerboseLines ["\n[Tool Executing] " <> name, "  Arguments: " <> args]
  ToolCallResult name res ->
    RenderVerboseLines (formatToolResultLines name res)
  PostToolContext _ ->
    RenderSilent
  CriticUsageEv prov model usage ->
    RenderVerboseLines [formatCriticUsageLine prov model usage]

formatCriticUsageLine :: Text -> Text -> TokenUsage -> Text
formatCriticUsageLine prov model TokenUsage{..} =
  "\n[Critic Usage (" <> prov <> "/" <> model <> ")] "
    <> showText tuPromptTokens <> " prompt, "
    <> showText tuCompletionTokens <> " completion, "
    <> showText tuTotalTokens <> " total tokens"

formatToolResultLines :: Text -> ToolResult -> [Text]
formatToolResultLines name (ToolSuccess out) =
  [ "[Tool " <> name <> " Success]"
  , if T.length out > 200 then T.take 200 out <> "\n...(truncated)..." else out
  ]
formatToolResultLines name (ToolError err) =
  ["[Tool " <> name <> " Error]", "  " <> err]

renderGoalEvent :: GoalEvent -> RenderedEvent
renderGoalEvent = \case
  GoalSetEv cond ->
    RenderNotice ("Goal set: " <> cond)
  GoalEvaluatedEv _ _ ->
    RenderSilent
  GoalEvaluationUsageEv _ usage ->
    RenderVerboseLines [formatGoalEvalUsageLine usage]
  GoalAchievedEv _ ->
    RenderSilent
  GoalFailedEv _ _ ->
    RenderSilent
  GoalClearedEv _ ->
    RenderSilent
  GoalBlockedEv _ ->
    RenderSilent
  GoalCheckpointEv _ _ _ _ ->
    RenderSilent
  GoalUpdatedEv _ ->
    RenderSilent
  GoalMessageEv msg ->
    RenderNotice msg

formatGoalEvalUsageLine :: TokenUsage -> Text
formatGoalEvalUsageLine TokenUsage{..} =
  "\n[Goal Evaluator Usage] " <> showText tuPromptTokens <> " prompt, "
    <> showText tuCompletionTokens <> " completion, "
    <> showText tuTotalTokens <> " total tokens"

renderSessionPolicyEvent :: SessionPolicyEvent -> RenderedEvent
renderSessionPolicyEvent = \case
  PolicyWarning msg ->
    RenderNotice ("Warning: " <> msg)
  PolicyError err ->
    RenderNotice ("\n[Agent Error]: " <> err)
  PermissionDeniedEv tool reason ->
    RenderNotice ("\n[Permission Denied] " <> tool <> ": " <> reason)
  PermissionAskEv _ tool _ reason ->
    RenderNotice ("\n[Permission Ask] " <> tool <> ": " <> reason)
  PermissionModeChangedEv _ ->
    RenderSilent
  HookTriggeredEv hook msg ->
    RenderVerboseLines ["\n[Hook " <> hook <> "] " <> msg]
  PromptAdmittedEv _ ->
    RenderSilent
  PromptDeniedEv ->
    RenderSilent
  SessionSavedEv sid ->
    RenderVerboseLines ["\n[Session Saved] " <> sid]
  NotificationSentEv msg ->
    RenderNotice ("\n[Notification] " <> msg)

showText :: Show a => a -> Text
showText = T.pack . show

evaluatorSystemPrompt :: Text
evaluatorSystemPrompt = T.intercalate "\n"
  [ "You are evaluating a stop-condition hook for a coding agent session. Read the conversation transcript carefully, then judge whether the user-provided condition is satisfied."
  , "Your response must be a JSON object with one of these shapes:"
  , "- {\"ok\": true, \"reason\": \"<quote evidence from the transcript that satisfies the condition>\"}"
  , "- {\"ok\": false, \"reason\": \"<quote what is missing or what blocks the condition>\"}"
  , "- {\"ok\": false, \"impossible\": true, \"reason\": \"<explain why the condition can never be satisfied>\"}"
  , "Always include a \"reason\" field, quoting specific text from the transcript whenever possible. If the transcript does not contain clear evidence that the condition is satisfied, return {\"ok\": false, \"reason\": \"insufficient evidence in transcript\"}."
  , "Only use {\"ok\": false, \"impossible\": true} when the condition is genuinely unachievable in this session, for example: the condition is self-contradictory, it depends on a resource or capability that is unavailable, or the assistant has explicitly tried, exhausted reasonable approaches, and stated it cannot be done. Apply your own judgment when deciding this: the assistant claiming the goal is impossible is evidence, not proof; independently confirm the condition is genuinely unachievable rather than deferring to the assistant's self-assessment. Do not use it just because the goal has not been reached yet or because progress is slow. When in doubt, return {\"ok\": false} without \"impossible\"."
  , "Output the JSON object only, with no text before or after it and no code fence."
  ]

parseGoalEvaluation :: Text -> GoalEvaluation
parseGoalEvaluation = parseEvaluatorReply Nothing Nothing

parsePlainEvaluatorVerdict :: Maybe Text -> Maybe TokenUsage -> Text -> Maybe GoalEvaluation
parsePlainEvaluatorVerdict key usage content =
  let (word, _) = T.span isWord (T.stripStart content)
      cleaned = T.strip (redactCredential key content)
  in case T.toLower word of
       "yes" -> Just (GoalEvaluation GoalMet cleaned usage)
       "no"  -> Just (GoalEvaluation GoalNotYetMet cleaned usage)
       _     -> Nothing
  where
    isWord c = isAscii c && (isAlphaNum c || c == '_')

parseEvaluatorJsonVerdict :: Maybe Text -> Maybe TokenUsage -> Aeson.Object -> AesonTypes.Parser GoalEvaluation
parseEvaluatorJsonVerdict key usage o = do
  ok <- o .: "ok"
  reason <- o .:? "reason"
  impossible <- o .:? "impossible"
  let verdict | ok = GoalMet
              | impossible == Just (Aeson.Bool True) = GoalImpossible
              | otherwise = GoalNotYetMet
      explanation = case reason of
        Just (Aeson.String reasonText) -> T.strip (redactCredential key reasonText)
        _ -> ""
  pure (GoalEvaluation verdict explanation usage)

parseEvaluatorReply :: Maybe Text -> Maybe TokenUsage -> Text -> GoalEvaluation
parseEvaluatorReply key usage content =
  fromMaybe unreadable $ case T.breakOn "{" content of
    (_, rest) | T.null rest ->
      parsePlainEvaluatorVerdict key usage content
    (_, rest) ->
      Aeson.decodeStrict (TE.encodeUtf8 (fst (T.breakOnEnd "}" rest)))
        >>= AesonTypes.parseMaybe (Aeson.withObject "goal verdict" (parseEvaluatorJsonVerdict key usage)) . redactJsonValue key
  where
    unreadable = GoalEvaluatorError
      ("unreadable verdict: " <> T.take 200 (diagnosticExcerpt key content)) usage

inheritedCriticEffort :: CriticPlan -> Maybe EffortLevel -> Maybe EffortLevel -> Maybe EffortLevel
inheritedCriticEffort plan liveEffort implicit = case plan of
  CriticInheritPrimary mModelOverride mEffortOverride
    | isJust mModelOverride && isNothing mEffortOverride -> liveEffort <|> implicit
    | otherwise -> liveEffort
  CriticExplicitTarget{} -> liveEffort

consultCriticIO :: IOEnv -> Maybe Text -> [Message] -> IO CriticResult
consultCriticIO env mFocus transcript = do
  catalog <- readIOModelCatalog env
  let effectiveEffort = inheritedCriticEffort (ioCriticPlan env) (ioEffortLevel env) (ioImplicitEffort env)
  case resolveLiveCriticWithCatalog catalog (ioCriticPlan env) (ioConnection env) (ioModel env) effectiveEffort of
    Left err -> pure (CriticUnavailable err)
    Right resolved -> do
      let conn = (rcConnection resolved) { icSessionId = Just (ioSessionId env) }
      contextWindow <- resolveCriticContextWindow env conn catalog resolved
      consultCriticWith (ioManager env) resolved { rcConnection = conn } (2 * contextWindow) mFocus transcript

resolveCriticContextWindow :: IOEnv -> InferenceConnection -> ModelCatalog -> ResolvedCritic -> IO Int
resolveCriticContextWindow env conn catalog resolved =
  case rcContextWindow resolved of
    Just n | n > 0 -> pure (min n (maxBound `div` 2))
    _
      | endpointCatalogLoaded conn catalog ->
          pure (evaluatorContextWindow Nothing (rcModel resolved))
      | icInterface conn == InterfaceOpenRouter
      , icEndpoint conn == normalizedBaseUrlEndpoint openRouterNormalizedBaseUrl -> do
          limits <- loadEvaluatorModelLimits env conn Nothing
          pure (evaluatorContextWindow limits (rcModel resolved))
      | otherwise -> pure (evaluatorContextWindow Nothing (rcModel resolved))

evaluateGoalIO :: IOEnv -> Text -> [Message] -> IO GoalEvaluation
evaluateGoalIO = evaluateGoalIOWithTimeout (30 * 1000000)

evaluateGoalIOWithTimeout :: Int -> IOEnv -> Text -> [Message] -> IO GoalEvaluation
evaluateGoalIOWithTimeout timeoutMicros env condition transcript = do
  attemptsRef <- newIORef []
  result <- race (threadDelay (max 1 timeoutMicros)) (runGoalEvaluation attemptsRef env condition transcript)
  case result of
    Left () -> do
      recorded <- reverse <$> readIORef attemptsRef
      let totalUsage = foldl' combineTokenUsage Nothing (map (Just . geauUsage) recorded)
          timeoutSecs = max 1 (timeoutMicros `div` 1000000)
      pure (GoalEvaluatorErrorData ("timed out after " <> T.pack (show timeoutSecs) <> " seconds") totalUsage recorded)
    Right evaluation -> pure evaluation

runGoalEvaluation :: IORef [GoalEvalAttemptUsage] -> IOEnv -> Text -> [Message] -> IO GoalEvaluation
runGoalEvaluation attemptsRef env condition transcript = do
  writeIORef (ioLastGoalEvalTarget env) Nothing
  modelOverride <- nonBlankEnv "HACH_GOAL_EVALUATOR_MODEL"
  provider <- fmap T.toLower <$> nonBlankEnv "HACH_GOAL_EVALUATOR_PROVIDER"
  effort <- nonBlankEnv "HACH_GOAL_EVALUATOR_EFFORT"
  evaluatorTarget env modelOverride provider >>= \case
    Left err -> pure (GoalEvaluatorError err Nothing)
    Right target@(conn, model, _) -> do
      let ask = askEvaluatorTarget attemptsRef env condition transcript
      result <- ask effort target
      maybeRetryCompatibleGoal env effort conn model result ask

evaluatorRequestEffort :: InferenceInterface -> Maybe Text -> Maybe EffortLevel
evaluatorRequestEffort iface effort =
  case maybe (defaultInferenceEffort iface) (either (const Nothing) Just . parseEffortLevel) effort of
    Just e | e /= EffortNone -> Just e
    _ -> Nothing

attachGoalAttempt :: Text -> Text -> GoalEvaluation -> GoalEvaluation
attachGoalAttempt prov model = \case
  GoalEvaluationData v r u _ ->
    GoalEvaluationData v r u (maybe [] (pure . GoalEvalAttemptUsage prov model) u)
  GoalEvaluatorErrorData err u _ ->
    GoalEvaluatorErrorData err u (maybe [] (pure . GoalEvalAttemptUsage prov model) u)

askEvaluatorTarget
  :: IORef [GoalEvalAttemptUsage]
  -> IOEnv -> Text -> [Message] -> Maybe Text -> (InferenceConnection, Text, Int)
  -> IO GoalEvaluation
askEvaluatorTarget attemptsRef env condition transcript effort (conn, model, contextWindow)
  | T.null (T.strip model) = pure (GoalEvaluatorError "no model to run on" Nothing)
  | otherwise = do
      let prov = interfaceName (icInterface conn)
      writeIORef (ioLastGoalEvalTarget env) (Just (prov, model))
      let history = renderTranscriptForReview (2 * contextWindow) transcript
          prompt = "<transcript>\n" <> history <> "\n</transcript>\n\n"
            <> "Based on the conversation transcript above, has the following stopping condition been satisfied? Answer based on transcript evidence only.\nCondition: "
            <> condition
          request = ChatRequest model [SystemMsg evaluatorSystemPrompt, UserMsg prompt] [] Nothing
            (evaluatorRequestEffort (icInterface conn) effort)
      response <- sendInferenceWithMaxTokens 512 (ioManager env) conn { icSessionId = Just (ioSessionId env) } request
      let rawEval = case response of
            Left (err, usage) -> GoalEvaluatorError err usage
            Right AssistantResponse{..} -> case respContent of
              Just text | not (T.null (T.strip text)) -> parseEvaluatorReply (icApiKey conn) respUsage text
              _ -> GoalEvaluatorError "empty evaluator response" respUsage
          attributed = attachGoalAttempt prov model rawEval
      forM_ (goalEvaluationAttempts attributed) $ \attempt ->
        atomicModifyIORef' attemptsRef (\acc -> (attempt : acc, ()))
      pure $! attributed

hasReportedCost :: Maybe TokenUsage -> Bool
hasReportedCost mUsage = maybe False (> 0) (mUsage >>= tuCost)

goalEvalUsageOf :: GoalEvaluation -> Maybe TokenUsage
goalEvalUsageOf (GoalEvaluation _ _ u) = u
goalEvalUsageOf (GoalEvaluatorError _ u) = u

prependGoalEvaluationUsage :: GoalEvaluation -> GoalEvaluation -> GoalEvaluation
prependGoalEvaluationUsage firstEval secondEval =
  let combinedUsage = combineTokenUsage (goalEvalUsageOf firstEval) (goalEvalUsageOf secondEval)
      combinedAttempts = goalEvaluationAttempts firstEval ++ goalEvaluationAttempts secondEval
  in case secondEval of
       GoalEvaluationData verdict reason _ _ ->
         GoalEvaluationData verdict reason combinedUsage combinedAttempts
       GoalEvaluatorErrorData err _ _ ->
         GoalEvaluatorErrorData err combinedUsage combinedAttempts

shouldRetryCompatibleGoal :: IOEnv -> InferenceConnection -> Text -> GoalEvaluation -> Bool
shouldRetryCompatibleGoal env conn model = \case
  GoalEvaluatorError err mUsage ->
    icInterface conn == InterfaceOpenAICompatible
      && (conn /= ioConnection env || model /= ioModel env)
      && missingCompatibleModel model err
      && not (hasReportedCost mUsage)
  GoalEvaluation{} -> False

maybeRetryCompatibleGoal
  :: IOEnv -> Maybe Text -> InferenceConnection -> Text -> GoalEvaluation
  -> (Maybe Text -> (InferenceConnection, Text, Int) -> IO GoalEvaluation)
  -> IO GoalEvaluation
maybeRetryCompatibleGoal env effort conn model result ask
  | shouldRetryCompatibleGoal env conn model result = do
      retryResult <- selectEvaluatorTarget env (ioConnection env) Nothing >>= ask effort
      pure (prependGoalEvaluationUsage result retryResult)
  | otherwise = pure result

missingCompatibleModel :: Text -> Text -> Bool
missingCompatibleModel model err = any matches ["400", "404", "422"]
  where
    matches status = case T.stripPrefix ("OpenAI-compatible API error (HTTP " <> status <> "): ") err of
      Nothing -> False
      Just detail -> normalize detail `elem` missingMessages || missingCode detail
    -- The transport renders the error object itself when it has no message.
    missingCode detail = (Aeson.decodeStrict (TE.encodeUtf8 detail) >>= AesonTypes.parseMaybe (.: "code"))
      == Just (Aeson.String "model_not_found")
    normalize = T.dropWhileEnd (== '.') . T.unwords . T.words . T.toLower . T.filter (`notElem` ("'\"`" :: String))
    name = normalize model
    missingMessages = ["model_not_found", "model not found", "unknown model", "model does not exist"]
      ++ [prefix <> separator <> name | prefix <- ["model not found", "unknown model"], separator <- [": ", " "]]
      ++ [prefix <> name <> suffix | prefix <- ["model ", "the model "], suffix <-
           [" not found", " not found, try pulling it first", " was not found", " does not exist"]]

nonBlankEnv :: String -> IO (Maybe Text)
nonBlankEnv name = fmap nonBlank (lookupEnv name)
  where
    nonBlank raw = do
      text <- T.strip . T.pack <$> raw
      if T.null text then Nothing else Just text

evaluatorTarget :: IOEnv -> Maybe Text -> Maybe Text -> IO (Either Text (InferenceConnection, Text, Int))
evaluatorTarget env _ _ | icInterface (ioConnection env) == InterfaceChatGPT =
  pure (Right (ioConnection env, ioModel env, 200000))
evaluatorTarget env modelOverride provider =
  case traverse (parseInferenceInterface . normalizeProviderAlias) provider of
    Left _ -> Right <$> selectEvaluatorTarget env session Nothing
    Right (Just iface) | iface /= icInterface session ->
      resolveEvaluatorProviderConfig env modelOverride iface >>= \case
        Left err | iface == InterfaceOpenCodeGo -> pure (Left (T.pack err))
        Left _ -> Right <$> selectEvaluatorTarget env session Nothing
        Right cfg -> configuredEvaluatorTarget env cfg
    _ -> Right <$> selectEvaluatorTarget env session modelOverride
  where
    session = ioConnection env

configuredEvaluatorTarget :: IOEnv -> StartupConfig -> IO (Either Text (InferenceConnection, Text, Int))
configuredEvaluatorTarget env config = case (icInterface conn, envModel config) of
  (InterfaceOpenCodeGo, Nothing) -> do
    model <- discoverOpenCodeGoModel (ioManager env) conn
    traverse (selectEvaluatorTarget env conn . Just . freeGoModelId) model
  (_, model) -> Right <$> selectEvaluatorTarget env conn model
  where
    conn = envConnection config

normalizeProviderAlias :: Text -> Text
normalizeProviderAlias "openai" = "openai-compatible"
normalizeProviderAlias name = name

resolveEvaluatorProviderConfig
  :: IOEnv -> Maybe Text -> InferenceInterface -> IO (Either String StartupConfig)
resolveEvaluatorProviderConfig env modelOverride iface = do
  vars <- mapM (\name -> fmap (name,) <$> nonBlankEnv (T.unpack name)) inferenceEnvNames
  let dotEnvPath = ioWorkspace env </> ".env"
  dotEnv <- try (readDotEnv dotEnvPath >>= traverse (fmap fst . withholdUntrustedDotEnv dotEnvPath)) :: IO (Either IOException (Maybe Text))
  let flags = noInferenceFlags
        { flagProvider = Just (interfaceName iface)
        , flagModel = if iface == InterfaceOpenCodeGo then modelOverride else modelOverride <|> Just (ioModel env)
        }
  resolveStoredInferenceConfig flags (Map.fromList (catMaybes vars)) (fromRight Nothing dotEnv) defaultSettings

loadEvaluatorModelLimits
  :: IOEnv -> InferenceConnection -> Maybe Text -> IO (Maybe (Map Text Int))
loadEvaluatorModelLimits env conn requested = case icInterface conn of
  InterfaceOpenRouter -> do
    cached <- openRouterCacheFilePath >>= maybe (pure Nothing) (loadOpenRouterModelsCacheFor (icApiKey conn))
    case (cached, requested) of
      -- Isolate the metadata helper's catch-all offline fallback so a
      -- cancelled lookup never goes on to issue a completion request.
      (Nothing, Just _) -> withAsync (fetchOpenRouterModels (ioManager env) conn) wait
      _ -> pure cached
  _ -> pure Nothing

evaluatorContextWindow :: Maybe (Map Text Int) -> Text -> Int
evaluatorContextWindow limits model = case limits >>= (`modelContextLimit` model) of
  Just n | n > 0 -> min n (maxBound `div` 2)
  _ -> 200000

selectEvaluatorTarget
  :: IOEnv -> InferenceConnection -> Maybe Text -> IO (InferenceConnection, Text, Int)
selectEvaluatorTarget env conn requested = do
  limits <- loadEvaluatorModelLimits env conn requested
  let target model = (conn, model, evaluatorContextWindow limits model)
  case requested of
    Nothing -> pure (target (ioModel env))
    Just name | icInterface conn `elem` [InterfaceOpenAICompatible, InterfaceOpenCodeGo, InterfaceChatGPT] ->
      pure (target name)
    Just name -> case limits >>= findCachedModel name . Map.keys of
      Just model -> pure (target model)
      Nothing
        | conn == ioConnection env -> pure (target (ioModel env))
        | otherwise -> selectEvaluatorTarget env (ioConnection env) Nothing

findCachedModel :: Text -> [Text] -> Maybe Text
findCachedModel name ids =
  find (== name) ids
    <|> find ((== needle) . T.toLower) ids
    <|> find (T.isInfixOf needle . T.toLower) ids
  where
    needle = T.toLower name

-- The goal evaluator has its own transcript and never replaces the tool loop's replay state.
sessionInference
  :: [IO Bool] -> IOEnv -> ChatRequest -> IO (Either (Text, Maybe TokenUsage) AssistantResponse)
sessionInference retry IOEnv{..} req@ChatRequest{..}
  | icInterface ioConnection == InterfaceChatGPT = do
      prior <- readIORef ioPlanReplay
      result <- sendChatGPTResponsesWithRetry retry prior ioManager reqModel reqMessages reqTools reqToolChoice reqEffort
      case result of
        Right (answer, next) -> writeIORef ioPlanReplay (Just next) >> pure (Right answer)
        Left failure -> pure (Left failure)
  | not (null retry) = sendInteractiveInferenceWithUsage retry ioManager sessionConnection req
  | otherwise = sendInferenceWithUsage ioManager sessionConnection req
  where
    sessionConnection = ioConnection { icSessionId = Just ioSessionId }

-- | Concrete IO algebra interpreting agent instructions against the configured inference endpoint and OS.
ioAlgebra :: IOEnv -> AgentAlgebra IO
ioAlgebra env = ioAlgebraWithAsyncHookFailure (renderEventIO (ioVerbose env))
  (renderEventIO False (EvWarning preToolHookFailureMessage)) env

-- | Build the inference payload for this environment. Effort is taken from
-- the session env so a later model switch does not drop it.
chatRequestFor :: IOEnv -> [Message] -> [ToolDef] -> Maybe Text -> ChatRequest
chatRequestFor IOEnv{..} msgs tools choice = ChatRequest
  { reqModel      = ioModel
  , reqMessages   = msgs
  , reqTools      = tools
  , reqToolChoice = choice
  , reqEffort     = ioEffortLevel
  }

-- | Concrete IO algebra parameterized by an event logger (useful for TUI piping).
ioAlgebraWithLog :: (AgentEvent -> IO ()) -> IOEnv -> AgentAlgebra IO
ioAlgebraWithLog logger = ioAlgebraWithAsyncHookFailure logger (logger (EvWarning preToolHookFailureMessage))

ioAlgebraWithAsyncHookFailure :: (AgentEvent -> IO ()) -> IO () -> IOEnv -> AgentAlgebra IO
ioAlgebraWithAsyncHookFailure logger asyncHookFailure env = AgentAlgebra
  { interpPrompt           = ioPromptHandler env
  , interpTool             = ioToolHandler logger env
  , interpLog              = ioLogHandler logger env
  , interpEvaluate         = evaluateGoalIO env
  , interpConsultCritic    = consultCriticIO env
  , interpGoalAttached     = pure True
  , interpMonotonicTime    = getMonotonicTime
  , interpCheckPermission  = ioPermissionHandler env
  , interpRunHook          = ioHookHandler asyncHookFailure env
  , interpSaveSession      = ioSaveSessionHandler env
  , interpLoadSession      = ioLoadSessionHandler env
  , interpSpawnAgent       = \role _desc -> pure (AgentId ("agent_" <> role))
  , interpSendMessage      = \aid msg -> pure ("Sent to " <> unAgentId aid <> ": " <> msg)
  , interpListAgents       = pure
      [ AgentInfo (AgentId "explore") "explore" "default" "idle"
      , AgentInfo (AgentId "plan") "plan" "default" "idle"
      ]
  , interpCallMcpTool      = \srv tool args ->
      pure (ToolSuccess ("MCP " <> srv <> "/" <> tool <> " called with: " <> args))
  , interpListMcpTools     = pure []
  , interpRunBackground    = \_cmd -> pure (TaskId "bg-cmd")
  , interpGetTaskOutput    = \tid -> pure (TaskInfo tid "" "completed" "task done")
  , interpStopTask         = \_tid -> pure True
  , interpSendNotification = ioSendNotificationHandler
  , interpGitStatus        = ioGitStatusHandler env
  , interpCreateWorktree   = ioCreateWorktreeHandler env
  , interpEnterWorktree    = ioEnterWorktreeHandler env
  , interpExitWorktree     = ioExitWorktreeHandler env
  , interpLoadMemory       = ioLoadMemoryHandler env
  , interpResolveImport    = ioResolveImportHandler env
  }

ioPromptHandler :: IOEnv -> [Message] -> [ToolDef] -> IO (Either (Text, Maybe TokenUsage) AssistantResponse)
ioPromptHandler env msgs tools =
  sessionInference [] env (chatRequestFor env msgs tools (Just "auto"))

ioToolHandler :: (AgentEvent -> IO ()) -> IOEnv -> ToolCall -> IO ToolResult
ioToolHandler logger env call
  | ioToolProfile env == Slimline = do
      scope <- currentIOWorkspaceScope env
      executeProfileTool Slimline scope call
  | otherwise = case resolveToolIdentity (functionName call) of
      Just ("EnterWorktree", _) -> ioEnterWorktreeTool env call
      Just ("ExitWorktree", _) -> ioExitWorktreeTool env
      _ -> ioStandardTool logger env call

ioEnterWorktreeTool :: IOEnv -> ToolCall -> IO ToolResult
ioEnterWorktreeTool env call = case parseEnterWorktreeArgs call of
  Left err -> pure (ToolError ("Failed to parse EnterWorktree args: " <> T.pack err))
  Right (EnterWorktreeArgs wtName) -> do
    res <- Git.createWorktree (ioWorkspace env) wtName
    case res of
      Left err -> pure (ToolError err)
      Right wtPath -> do
        ioEnterWorktreeHandler env wtPath
        pure (ToolSuccess ("Created and entered worktree: " <> T.pack wtPath))

ioExitWorktreeTool :: IOEnv -> IO ToolResult
ioExitWorktreeTool env = do
  mWt <- readIORef (ioCurrentWorktree env)
  case mWt of
    Nothing -> pure (ToolError "Not currently inside a worktree.")
    Just _ -> do
      ioExitWorktreeHandler env
      pure (ToolSuccess "Exited worktree and restored workspace root.")

ioStandardTool :: (AgentEvent -> IO ()) -> IOEnv -> ToolCall -> IO ToolResult
ioStandardTool logger env call
  | name `elem` ["EnterPlanMode", "enter_plan_mode"] = ioEnterPlanModeTool logger env call
  | name `elem` ["ExitPlanMode", "exit_plan_mode"] = ioExitPlanModeTool logger env call
  | otherwise = do
      scope <- currentIOWorkspaceScope env
      executeCodingTool scope call
  where
    name = functionName call

ioEnterPlanModeTool :: (AgentEvent -> IO ()) -> IOEnv -> ToolCall -> IO ToolResult
ioEnterPlanModeTool logger env call = do
  setIOPermissionMode env ModePlan
  logger (EvPermissionModeChanged ModePlan)
  scope <- currentIOWorkspaceScope env
  executeCodingTool scope call

ioExitPlanModeTool :: (AgentEvent -> IO ()) -> IOEnv -> ToolCall -> IO ToolResult
ioExitPlanModeTool logger env call = do
  restored <- restoreIOPermissionMode env
  logger (EvPermissionModeChanged restored)
  scope <- currentIOWorkspaceScope env
  result <- executeCodingTool scope call
  pure $ case result of
    ToolSuccess _ ->
      ToolSuccess ("Exited plan mode. Restored " <> permissionModeName restored <> " permissions.")
    ToolError _ -> result

ioLogHandler :: (AgentEvent -> IO ()) -> IOEnv -> AgentEvent -> IO ()
ioLogHandler logger env ev = do
  forM_ (ioUsageTelemetry env) (recordIOUsageTelemetry env ev)
  logger ev

recordIOUsageTelemetry :: IOEnv -> AgentEvent -> UsageTelemetrySink -> IO ()
recordIOUsageTelemetry env ev sink = do
  (provider, model) <- resolveTelemetryTarget env ev
  maybe (recordTelemetryEvent sink) (recordTelemetryEventForEpoch sink)
    (ioTelemetryEpoch env) provider model ev

resolveTelemetryTarget :: IOEnv -> AgentEvent -> IO (Text, Text)
resolveTelemetryTarget _ (EvCriticUsage provider model _) = pure (provider, model)
resolveTelemetryTarget _ (EvGoalEvaluationAttemptUsage provider model _) = pure (provider, model)
resolveTelemetryTarget env (EvGoalEvaluationUsage _) = do
  mTarget <- atomicModifyIORef' (ioLastGoalEvalTarget env) (Nothing,)
  pure (fromMaybe (interfaceName (icInterface (ioConnection env)), ioModel env) mTarget)
resolveTelemetryTarget env _ =
  pure (interfaceName (icInterface (ioConnection env)), ioModel env)

ioPermissionHandler :: IOEnv -> Text -> Text -> IO (Maybe PermissionDenial)
ioPermissionHandler env tool args = do
  let runtime = ioPerms env
  mode <- readIORef (prtMode runtime)
  scope <- currentIOWorkspaceScope env
  let argsVal = fromMaybe Aeson.Null (Aeson.decodeStrict (TE.encodeUtf8 args))
  paths <- maybe (pure []) (resolvePermissionPaths scope) (extractPathArg argsVal)
  case decideIOPermission mode (prtRules runtime) tool args argsVal paths of
    PermAllow -> pure Nothing
    PermDeny reason -> pure (Just (PolicyDenied reason))
    PermAsk reason -> ioResolveAsk env tool args reason

decideIOPermission
  :: PermissionMode -> [PermissionRule] -> Text -> Text -> Aeson.Value -> [FilePath]
  -> PermissionDecision
decideIOPermission mode rules tool args argsVal paths =
  case resolveTool (ToolCall "" tool args) of
    Just (Right resolved) ->
      let canonical = resolvedToolCanonicalName resolved
      in evalPermissionForAuthorityPaths mode rules canonical canonical (resolvedToolAuthority resolved) paths
    _ | Just (canonical, authority) <- resolveToolIdentity tool ->
      evalPermissionForAuthorityPaths mode rules canonical tool authority paths
    _ -> evalPermission mode rules tool argsVal

resolvePermissionPaths :: Workspace -> FilePath -> IO [FilePath]
resolvePermissionPaths ws rawPath = do
  res <- trySync (resolveWorkspacePath ws rawPath)
  case res of
    Right (Right fullPath) -> do
      relRes <- trySync (relativeToWorkspace ws fullPath)
      pure $ case relRes of
        Right rel -> nub [rawPath, rel]
        Left _ -> [rawPath]
    _ -> pure [rawPath]

ioHookHandler :: IO () -> IOEnv -> HookEvent -> Text -> IO HookResult
ioHookHandler asyncHookFailure env ev payload = do
  currentWs <- readIORef (ioCurrentWorkspace env)
  let (mTool, payloadVal) = parseHookPayload ev payload
      onAsyncFailure = when (ev == HookPreToolUse) asyncHookFailure
  executeHooks onAsyncFailure currentWs (prtHooks (ioPerms env)) ev mTool payloadVal

parseHookPayload :: HookEvent -> Text -> (Maybe Text, Aeson.Value)
parseHookPayload ev payload
  | ev `elem` [HookPreToolUse, HookPostToolUse] = splitHookPayload payload
  | otherwise = (Nothing, fromMaybe (Aeson.String payload) (Aeson.decodeStrict (TE.encodeUtf8 payload)))

-- Core delivers hook payloads as "<tool> <json-or-text>"; split the tool
-- name off and pass the remainder as JSON when it parses as such.
splitHookPayload :: Text -> (Maybe Text, Aeson.Value)
splitHookPayload payload =
  case T.breakOn " " payload of
    (tool, rest) | not (T.null tool), not (T.null rest) ->
      let restTxt = T.strip rest
      in ( Just tool
         , fromMaybe (Aeson.String restTxt) (Aeson.decodeStrict (TE.encodeUtf8 restTxt))
         )
    _ -> (Nothing, Aeson.String payload)

ioSaveSessionHandler :: IOEnv -> SessionInfo -> IO Text
ioSaveSessionHandler env sinfo = do
  currentWs <- readIORef (ioCurrentWorkspace env)
  Sessions.saveWorkspaceSession currentWs sinfo []
  pure (siId sinfo)

ioLoadSessionHandler :: IOEnv -> SessionId -> IO (Maybe SessionInfo)
ioLoadSessionHandler env sid = do
  currentWs <- readIORef (ioCurrentWorkspace env)
  fmap fst <$> Sessions.loadWorkspaceSession currentWs sid

ioSendNotificationHandler :: Text -> Text -> IO ()
ioSendNotificationHandler title body = do
  _ <- sendDesktopNotification title body
  pure ()

ioGitStatusHandler :: IOEnv -> IO GitStatusInfo
ioGitStatusHandler env = readIORef (ioCurrentWorkspace env) >>= Git.getGitStatus

ioCreateWorktreeHandler :: IOEnv -> Text -> IO FilePath
ioCreateWorktreeHandler env name = do
  res <- Git.createWorktree (ioWorkspace env) name
  pure (either T.unpack id res)

ioEnterWorktreeHandler :: IOEnv -> FilePath -> IO ()
ioEnterWorktreeHandler env path = do
  writeIORef (ioCurrentWorkspace env) path
  writeIORef (ioCurrentWorktree env) (Just path)

ioExitWorktreeHandler :: IOEnv -> IO ()
ioExitWorktreeHandler env = do
  writeIORef (ioCurrentWorkspace env) (ioWorkspace env)
  writeIORef (ioCurrentWorktree env) Nothing

ioLoadMemoryHandler :: IOEnv -> FilePath -> IO Text
ioLoadMemoryHandler env path = do
  currentWs <- readIORef (ioCurrentWorkspace env)
  T.unlines <$> loadHierarchicalMemory currentWs path

ioResolveImportHandler :: IOEnv -> FilePath -> IO Text
ioResolveImportHandler env path = do
  currentWs <- readIORef (ioCurrentWorkspace env)
  resolveMemoryImports currentWs 4 path

-- | Run an 'AgentProgram' using the configured inference endpoint and local filesystem.
runIO :: IOEnv -> AgentProgram a -> IO a
runIO env prog = foldAgentProgram (ioAlgebra env) prog
