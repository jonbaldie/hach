{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.Interpreter.IO
  ( IOEnv(..)
  , IOEnvPermissions(..)
  , initializeProjectWorkspace
  , defaultIOEnvPermissions
  , newIOEnv
  , newIOEnvWithPermissions
  , setIOPermissionMode
  , currentIOPermissionMode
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
  , chatRequestFor
  , toolsForPermissionMode
  , sessionInference
  ) where

import Hach.Core
import Hach.ChatGPT.Responses (ResponsesReplay, sendChatGPTResponsesWithRetry)
import Hach.Env (EnvConfig(envConnection), InferenceFlags(..), inferenceEnvNames, noInferenceFlags, readDotEnv, resolveStoredInferenceConfig)
import qualified Hach.Git as Git
import Hach.Hooks (executeHooks)
import Hach.Memory (ProjectInitializationResult(..), initializeWorkspaceInstructionsFile, loadHierarchicalMemory, resolveMemoryImports)
import Hach.Notifications (sendDesktopNotification)
import Hach.Paths (Workspace(..), relativeToWorkspace, resolveWorkspacePath)
import Hach.Exception (trySync)
import Hach.Inference
import Hach.Permissions (evalPermission, evalPermissionForAuthorityPaths, extractPathArg)
import qualified Hach.Sessions as Sessions
import Hach.Settings (defaultSettings)
import Hach.Tools
import Hach.Types
import Hach.UsageTelemetry (UsageTelemetrySink, recordTelemetryEvent, recordTelemetryEventForEpoch)
import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race, wait, withAsync)
import Control.Exception (IOException, try)
import Control.Monad (when)
import qualified Data.Aeson as Aeson
import Data.Aeson ((.:), (.:?))
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isAlphaNum, isAscii)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (find, nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import GHC.Clock (getMonotonicTime)
import Network.HTTP.Client (Manager)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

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
  , ioEffortLevel       :: !(Maybe EffortLevel)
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
  mgr <- newInferenceManager
  replay <- newIORef Nothing
  modeRef <- newIORef (iopInitialMode perms)
  modeBeforePlanRef <- newIORef Nothing
  wsRef <- newIORef workspace
  wtRef <- newIORef Nothing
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
    , ioEffortLevel       = Nothing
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

-- | Format and print events to the console for CLI observability.
-- With @verbose@ off (@--print@ / @-p@) nothing reaches stdout: the caller
-- prints the formatted result there.
renderEventIO :: Bool -> AgentEvent -> IO ()
renderEventIO verbose = \case
  EvTurnStart n ->
    when verbose $ putStrLn ("\n=== Turn " <> show n <> " ===")

  EvPromptingLLM msgCount ->
    when verbose $ putStrLn ("-> Prompting LLM with " <> show msgCount <> " messages in context...")

  EvLLMResponse mContent calls mUsage ->
    when verbose $ do
      case mUsage of
        Just TokenUsage{..} ->
          putStrLn ("<- Context tokens: " <> show tuTotalTokens <> " (prompt: " <> show tuPromptTokens <> ", completion: " <> show tuCompletionTokens <> ")")
        Nothing -> pure ()
      case mContent of
        Just c | not (T.null c) -> do
          putStrLn "<- Assistant:"
          TIO.putStrLn c
        _ -> pure ()
      when (not (null calls)) $
        putStrLn ("<- Assistant requested " <> show (length calls) <> " tool call(s)")

  EvToolCall name args ->
    when verbose $ do
      putStrLn ("\n[Tool Executing] " <> T.unpack name)
      TIO.putStrLn ("  Arguments: " <> args)

  EvToolResult name res ->
    when verbose $ do
      case res of
        ToolSuccess out -> do
          putStrLn ("[Tool " <> T.unpack name <> " Success]")
          let preview = if T.length out > 200 then T.take 200 out <> "\n...(truncated)..." else out
          TIO.putStrLn preview
        ToolError err -> do
          putStrLn ("[Tool " <> T.unpack name <> " Error]")
          TIO.putStrLn ("  " <> err)

  EvPostToolContext{} -> pure ()
  EvContextCompacted -> pure ()

  EvTurnComplete n ->
    when verbose $ putStrLn ("--- Completed Turn " <> show n <> " ---")

  EvDone ans ->
    when verbose $ do
      putStrLn "\n==================== Final Answer ===================="
      TIO.putStrLn ans
      putStrLn "======================================================"

  EvWarning msg -> notice ("Warning: " <> T.unpack msg)
  EvError err ->
    notice ("\n[Agent Error]: " <> T.unpack err)

  EvGoalSet cond -> notice ("Goal set: " <> T.unpack cond)
  EvInferenceRetry msg -> notice (T.unpack msg)
  EvGoalMessage msg -> notice (T.unpack msg)
  EvGoalUpdated _ -> pure ()
  EvGoalCheckpoint{} -> pure ()
  EvGoalEvaluated _ _ -> pure ()
  EvGoalAchieved _ -> pure ()
  EvGoalFailed _ _ -> pure ()
  EvGoalCleared _ -> pure ()
  EvGoalBlocked _ -> pure ()

  EvGoalEvaluationUsage TokenUsage{..} ->
    when verbose $
      putStrLn ("\n[Goal Evaluator Usage] " <> show tuPromptTokens <> " prompt, "
                <> show tuCompletionTokens <> " completion, "
                <> show tuTotalTokens <> " total tokens")

  EvPartialResponse delta ->
    when verbose $ TIO.putStr delta

  EvToolCallDelta delta ->
    when verbose $ TIO.putStr delta

  EvPermissionDenied tool reason ->
    notice ("\n[Permission Denied] " <> T.unpack tool <> ": " <> T.unpack reason)

  EvPermissionAsk _ tool _ reason ->
    notice ("\n[Permission Ask] " <> T.unpack tool <> ": " <> T.unpack reason)

  EvHookTriggered hook msg ->
    when verbose $ putStrLn ("\n[Hook " <> T.unpack hook <> "] " <> T.unpack msg)

  EvSessionSaved sid ->
    when verbose $ putStrLn ("\n[Session Saved] " <> T.unpack sid)

  EvNotificationSent msg ->
    notice ("\n[Notification] " <> T.unpack msg)

  EvPermissionModeChanged _ -> pure ()
  where
    -- Quiet runs ('--print' / '-p') reserve stdout for the final answer,
    -- so notices move to stderr instead of disappearing.
    notice = if verbose then putStrLn else hPutStrLn stderr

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

parseEvaluatorReply :: Maybe Text -> Maybe TokenUsage -> Text -> GoalEvaluation
parseEvaluatorReply key usage content =
  fromMaybe unreadable $ case T.breakOn "{" content of
    (_, rest) | T.null rest ->
      let (word, _) = T.span isWord (T.stripStart content)
      in case T.toLower word of
        "yes" -> Just (evaluation GoalMet (T.strip content))
        "no" -> Just (evaluation GoalNotYetMet (T.strip content))
        _ -> Nothing
    (_, rest) ->
      Aeson.decodeStrict (TE.encodeUtf8 (fst (T.breakOnEnd "}" rest)))
        >>= AesonTypes.parseMaybe (Aeson.withObject "goal verdict" parseVerdict)
  where
    isWord c = isAscii c && (isAlphaNum c || c == '_')
    parseVerdict o = do
      ok <- o .: "ok"
      reason <- o .:? "reason"
      impossible <- o .:? "impossible"
      let verdict | ok = GoalMet
                  | impossible == Just (Aeson.Bool True) = GoalImpossible
                  | otherwise = GoalNotYetMet
          explanation = case reason of
            Just (Aeson.String reasonText) -> T.strip reasonText
            _ -> ""
      pure (evaluation verdict explanation)
    evaluation verdict reason = GoalEvaluation verdict reason usage
    unreadable = GoalEvaluatorError
      ("unreadable verdict: " <> T.take 200 (diagnosticExcerpt key content)) usage

renderGoalTranscript :: Int -> [Message] -> Text
renderGoalTranscript budget messages =
  case reverse (mapMaybe (fmap (truncateGoalText 6000) . renderMessage) messages) of
    [] -> ""
    newest : rest
      | goalLength newest > budget -> takeGoalChars budget newest
      | otherwise -> T.intercalate "\n\n" (keep (budget - goalLength newest) [newest] rest)
  where
    keep _ kept [] = kept
    keep remaining kept (block : older)
      | cost <= remaining = keep (remaining - cost) (block : kept) older
      | otherwise = "[earlier transcript omitted]" : kept
      where cost = goalLength block + 2

    renderMessage = \case
      SystemMsg _ -> Nothing
      UserMsg text -> Just ("User: " <> text)
      GoalGuidanceMsg guidance -> Just ("Goal evaluator: " <> guidance)
      GoalNoticeMsg notice -> Just ("Goal evaluator: " <> notice)
      AssistantMsg content calls -> Just
        ("Assistant: " <> T.intercalate "\n" (maybe [] pure content ++ map renderCall calls))
      ToolMsg _ name text -> Just
        ("Tool result (" <> (if T.null name then "tool" else name) <> "): " <> text)
      ToolOutcomeMsg outcome _ name text -> Just
        (outcomeLabel outcome <> " (" <> (if T.null name then "tool" else name) <> "): " <> text)
      where
        outcomeLabel = \case
          ToolOutcomeError -> "Tool error"
          ToolOutcomeDenied -> "Tool denied"
          ToolOutcomeCancelled -> "Tool cancelled"

    renderCall call =
      let raw = callArgsRaw call
          args = case parseCallArgs call of
            Right value -> TE.decodeUtf8 (LBS.toStrict (Aeson.encode value))
            Left _ -> raw
      in "[tool call " <> functionName call <> "(" <> truncateGoalText 400 args <> ")]"

truncateGoalText :: Int -> Text -> Text
truncateGoalText limit text
  | extra <= 0 = text
  | otherwise = takeGoalChars limit text <> "... [truncated " <> T.pack (show extra) <> " chars]"
  where extra = goalLength text - limit

takeGoalChars :: Int -> Text -> Text
takeGoalChars limit text = T.take (go limit 0 text) text
  where
    go remaining !count rest = case T.uncons rest of
      Just (c, tailText) | let width = if c > '\xffff' then 2 else 1, remaining >= width ->
        go (remaining - width) (count + 1) tailText
      _ -> count

evaluateGoalIO :: IOEnv -> Text -> [Message] -> IO GoalEvaluation
evaluateGoalIO env condition transcript = do
  result <- race (threadDelay (timeoutSeconds * 1000000)) evaluate
  pure $ case result of
    Left () -> GoalEvaluatorError ("timed out after " <> T.pack (show timeoutSeconds) <> " seconds") Nothing
    Right evaluation -> evaluation
  where
    timeoutSeconds = 30
    evaluate = do
      writeIORef (ioLastGoalEvalTarget env) Nothing
      modelOverride <- nonBlankEnv "ANTHROPIC_DEFAULT_HAIKU_MODEL"
      provider <- fmap T.toLower <$> nonBlankEnv "CLAUDE_CODE_GOAL_PROVIDER"
      effort <- nonBlankEnv "CLAUDE_CODE_GOAL_REASONING_EFFORT"
      target@(conn, model, _) <- evaluatorTarget env modelOverride provider
      result <- ask effort target
      case result of
        GoalEvaluatorError err _
          | icInterface conn == InterfaceOpenAICompatible
          , conn /= ioConnection env || model /= ioModel env
          , missingCompatibleModel model err -> evaluatorTarget env Nothing Nothing >>= ask effort
        _ -> pure result

    ask effort (conn, model, contextWindow) =
      if T.null (T.strip model)
        then pure (GoalEvaluatorError "no model to run on" Nothing)
        else do
          writeIORef (ioLastGoalEvalTarget env) (Just (interfaceName (icInterface conn), model))
          let history = renderGoalTranscript (2 * contextWindow) transcript
              prompt = "<transcript>\n" <> history <> "\n</transcript>\n\n"
                <> "Based on the conversation transcript above, has the following stopping condition been satisfied? Answer based on transcript evidence only.\nCondition: "
                <> condition
              request = ChatRequest model [SystemMsg evaluatorSystemPrompt, UserMsg prompt] [] Nothing
                (case maybe (Just EffortMedium) (either (const Nothing) Just . parseEffortLevel) effort of
                   Just e | e /= EffortNone -> Just e
                   _ -> Nothing)
          response <- sendInferenceWithMaxTokens 512 (ioManager env) conn request
          pure $! case response of
            Left (err, usage) -> GoalEvaluatorError err usage
            Right AssistantResponse{..} -> case respContent of
              Just text | not (T.null (T.strip text)) -> parseEvaluatorReply (icApiKey conn) respUsage text
              _ -> GoalEvaluatorError "empty evaluator response" respUsage

-- Compatible endpoints have no local model catalog. Only a model-specific
-- rejection counts as a lookup miss; a missing route or failed run does not.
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

evaluatorTarget :: IOEnv -> Maybe Text -> Maybe Text -> IO (InferenceConnection, Text, Int)
evaluatorTarget env _ _ | icInterface (ioConnection env) == InterfaceChatGPT =
  pure (ioConnection env, ioModel env, 200000)
evaluatorTarget env modelOverride provider =
  case traverse (parseInferenceInterface . providerName) provider of
    Left _ -> select session Nothing
    Right (Just iface) | iface /= icInterface session -> do
      vars <- mapM (\name -> fmap ((,) name) <$> nonBlankEnv (T.unpack name)) inferenceEnvNames
      dotEnv <- try (readDotEnv (ioWorkspace env </> ".env")) :: IO (Either IOException (Maybe Text))
      let flags = noInferenceFlags
            { flagProvider = Just (interfaceName iface), flagModel = modelOverride <|> Just (ioModel env) }
      result <- resolveStoredInferenceConfig flags (Map.fromList (catMaybes vars))
             (either (const Nothing) id dotEnv) defaultSettings
      case result of
        Left _ -> select session Nothing
        Right config -> select (envConnection config) (modelOverride <|> Just (ioModel env))
    _ -> select session modelOverride
  where
    session = ioConnection env
    providerName "openai" = "openai-compatible"
    providerName name = name

    select conn requested = do
      limits <- case icInterface conn of
        InterfaceOpenRouter -> do
          cached <- openRouterCacheFilePath >>= maybe (pure Nothing) loadOpenRouterModelsCache
          case (cached, requested) of
            -- Isolate the metadata helper's catch-all offline fallback so a
            -- cancelled lookup never goes on to issue a completion request.
            (Nothing, Just _) -> withAsync (fetchOpenRouterModels (ioManager env) conn) wait
            _ -> pure cached
        _ -> pure Nothing
      let target model = (conn, model, case limits >>= Map.lookup model of
            Just n | n > 0 -> min n (maxBound `div` 2)
            _ -> 200000)
      case requested of
        Nothing -> pure (target (ioModel env))
        Just name | icInterface conn == InterfaceOpenAICompatible -> pure (target name)
        Just name -> case limits >>= findCachedModel name . Map.keys of
          Just model -> pure (target model)
          Nothing | conn == session -> pure (target (ioModel env))
                  | otherwise -> select session Nothing

    findCachedModel name ids = find (== name) ids <|> find ((== needle) . T.toLower) ids
      <|> find (T.isInfixOf needle . T.toLower) ids
      where needle = T.toLower name

-- The goal evaluator has its own transcript and never replaces the tool loop's replay state.
sessionInference :: [IO Bool] -> IOEnv -> ChatRequest -> IO (Either Text AssistantResponse)
sessionInference retry IOEnv{..} req@ChatRequest{..}
  | icInterface ioConnection == InterfaceChatGPT = do
      prior <- readIORef ioPlanReplay
      result <- sendChatGPTResponsesWithRetry retry prior ioManager reqModel reqMessages reqTools reqToolChoice reqEffort
      case result of
        Right (answer, next) -> writeIORef ioPlanReplay (Just next) >> pure (Right answer)
        Left (err, _) -> pure (Left err)
  | not (null retry) = sendInteractiveInference retry ioManager ioConnection req
  | otherwise = sendInference ioManager ioConnection req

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

-- | Filter advertised tool schemas to what the active permission mode allows.
-- In read-only plan mode, omitting write and command tools reduces prompt
-- tokens and prevents the model from calling tools that ModePlan always denies.
toolsForPermissionMode :: PermissionMode -> [ToolDef] -> [ToolDef]
toolsForPermissionMode ModePlan = filter isPlanAllowed
  where
    isPlanAllowed td = case resolveToolIdentity (toolName td) of
      Just (_, auth) -> auth `elem` [AuthorityRead, AuthorityInteraction]
      Nothing        -> False
toolsForPermissionMode _ = id

-- | Concrete IO algebra parameterized by an event logger (useful for TUI piping).
ioAlgebraWithLog :: (AgentEvent -> IO ()) -> IOEnv -> AgentAlgebra IO
ioAlgebraWithLog logger = ioAlgebraWithAsyncHookFailure logger (logger (EvWarning preToolHookFailureMessage))

ioAlgebraWithAsyncHookFailure :: (AgentEvent -> IO ()) -> IO () -> IOEnv -> AgentAlgebra IO
ioAlgebraWithAsyncHookFailure logger asyncHookFailure env@IOEnv{..} = AgentAlgebra
  { interpPrompt = \msgs tools -> do
      mode <- currentIOPermissionMode env
      let req = chatRequestFor env msgs (toolsForPermissionMode mode tools) (Just "auto")
      sessionInference [] env req

  , interpTool = \call -> do
      case resolveToolIdentity (functionName call) of
        _ | ioToolProfile == Slimline -> do
          scope <- currentIOWorkspaceScope env
          executeProfileTool Slimline scope call
        Just ("EnterWorktree", _) ->
          case parseEnterWorktreeArgs call of
            Left err   -> pure $ ToolError ("Failed to parse EnterWorktree args: " <> T.pack err)
            Right (EnterWorktreeArgs wtName) -> do
              res <- Git.createWorktree ioWorkspace wtName
              case res of
                Left err -> pure $ ToolError err
                Right wtPath -> do
                  writeIORef ioCurrentWorkspace wtPath
                  writeIORef ioCurrentWorktree (Just wtPath)
                  pure $ ToolSuccess ("Created and entered worktree: " <> T.pack wtPath)
        Just ("ExitWorktree", _) -> do
          mWt <- readIORef ioCurrentWorktree
          case mWt of
            Nothing -> pure $ ToolError "Not currently inside a worktree."
            Just _  -> do
              writeIORef ioCurrentWorkspace ioWorkspace
              writeIORef ioCurrentWorktree Nothing
              pure $ ToolSuccess "Exited worktree and restored workspace root."
        _ -> case functionName call of
          name | name `elem` ["EnterPlanMode", "enter_plan_mode"] -> do
            setIOPermissionMode env ModePlan
            logger (EvPermissionModeChanged ModePlan)
            scope <- currentIOWorkspaceScope env
            executeCodingTool scope call
          name | name `elem` ["ExitPlanMode", "exit_plan_mode"] -> do
            restored <- restoreIOPermissionMode env
            logger (EvPermissionModeChanged restored)
            scope <- currentIOWorkspaceScope env
            result <- executeCodingTool scope call
            pure $ case result of
              ToolSuccess _ -> ToolSuccess
                ("Exited plan mode. Restored " <> permissionModeName restored <> " permissions.")
              ToolError _ -> result
          _ -> do
            scope <- currentIOWorkspaceScope env
            executeCodingTool scope call

  , interpLog = \ev -> do
      case ioUsageTelemetry of
        Nothing -> pure ()
        Just sink -> do
          (provider, model) <- case ev of
            EvGoalEvaluationUsage _ -> do
              mTarget <- atomicModifyIORef' ioLastGoalEvalTarget (\t -> (Nothing, t))
              pure (fromMaybe (interfaceName (icInterface ioConnection), ioModel) mTarget)
            _ -> pure (interfaceName (icInterface ioConnection), ioModel)
          maybe (recordTelemetryEvent sink) (recordTelemetryEventForEpoch sink) ioTelemetryEpoch provider model ev
      logger ev

  , interpEvaluate = evaluateGoalIO env
  , interpGoalAttached = pure True
  , interpMonotonicTime = getMonotonicTime

  , interpCheckPermission = \tool args -> do
      mode <- readIORef prtMode
      scope <- currentIOWorkspaceScope env
      let argsVal = fromMaybe Aeson.Null (Aeson.decodeStrict (TE.encodeUtf8 args))
          capability = resolveTool (ToolCall "" tool args)
      paths <- case extractPathArg argsVal of
        Nothing      -> pure []
        Just rawPath -> resolvePermissionPaths scope rawPath
      let decision = case capability of
            Just (Right resolved) ->
              let canonical = resolvedToolCanonicalName resolved
              in evalPermissionForAuthorityPaths mode prtRules canonical canonical (resolvedToolAuthority resolved) paths
            _ | Just (canonical, authority) <- resolveToolIdentity tool ->
              evalPermissionForAuthorityPaths mode prtRules canonical tool authority paths
            _ -> evalPermission mode prtRules tool argsVal
      case decision of
        PermAllow      -> pure Nothing
        PermDeny reason -> pure (Just (PolicyDenied reason))
        PermAsk reason -> ioResolveAsk tool args reason

  , interpRunHook = \ev payload -> do
      currentWs <- readIORef ioCurrentWorkspace
      let (mTool, payloadVal)
            | ev `elem` [HookPreToolUse, HookPostToolUse] = splitHookPayload payload
            | otherwise = (Nothing, fromMaybe (Aeson.String payload) (Aeson.decodeStrict (TE.encodeUtf8 payload)))
          onAsyncFailure = when (ev == HookPreToolUse) asyncHookFailure
      executeHooks onAsyncFailure currentWs prtHooks ev mTool payloadVal
  , interpSaveSession = \sinfo -> do
      currentWs <- readIORef ioCurrentWorkspace
      Sessions.saveWorkspaceSession currentWs sinfo []
      pure (siId sinfo)
  , interpLoadSession = \sid -> do
      currentWs <- readIORef ioCurrentWorkspace
      fmap fst <$> Sessions.loadWorkspaceSession currentWs sid
  , interpSpawnAgent = \role _desc -> pure (AgentId ("agent_" <> role))
  , interpSendMessage = \aid msg -> pure ("Sent to " <> unAgentId aid <> ": " <> msg)
  , interpListAgents = pure
      [ AgentInfo (AgentId "explore") "explore" "default" "idle"
      , AgentInfo (AgentId "plan") "plan" "default" "idle"
      ]
  , interpCallMcpTool = \srv tool args ->
      pure (ToolSuccess ("MCP " <> srv <> "/" <> tool <> " called with: " <> args))
  , interpListMcpTools = pure []
  , interpRunBackground = \_cmd -> pure (TaskId "bg-cmd")
  , interpGetTaskOutput = \tid -> pure (TaskInfo tid "" "completed" "task done")
  , interpStopTask = \_tid -> pure True
  , interpSendNotification = \title body -> do
      _ <- sendDesktopNotification title body
      pure ()
  , interpGitStatus = do
      currentWs <- readIORef ioCurrentWorkspace
      Git.getGitStatus currentWs
  , interpCreateWorktree = \name -> do
      res <- Git.createWorktree ioWorkspace name
      case res of
        Right p -> pure p
        Left err -> pure (T.unpack err)
  , interpEnterWorktree = \path -> do
      writeIORef ioCurrentWorkspace path
      writeIORef ioCurrentWorktree (Just path)
  , interpExitWorktree = do
      writeIORef ioCurrentWorkspace ioWorkspace
      writeIORef ioCurrentWorktree Nothing
  , interpLoadMemory = \path -> do
      currentWs <- readIORef ioCurrentWorkspace
      T.unlines <$> loadHierarchicalMemory currentWs path
  , interpResolveImport = \path -> do
      currentWs <- readIORef ioCurrentWorkspace
      resolveMemoryImports currentWs 4 path
  }
  where
    PermissionRuntime{..} = ioPerms

    -- Core delivers hook payloads as "<tool> <json-or-text>"; split the tool
    -- name off and pass the remainder as JSON when it parses as such.
    splitHookPayload :: Text -> (Maybe Text, Aeson.Value)
    splitHookPayload payload =
      case T.breakOn " " payload of
        (tool, rest) | not (T.null tool), not (T.null rest) ->
          let restTxt = T.strip rest
          in ( Just tool
             , fromMaybe (Aeson.String restTxt)
                 (Aeson.decodeStrict (TE.encodeUtf8 restTxt))
             )
        _ -> (Nothing, Aeson.String payload)

    resolvePermissionPaths :: Workspace -> FilePath -> IO [FilePath]
    resolvePermissionPaths ws rawPath = do
      res <- trySync (resolveWorkspacePath ws rawPath)
      case res of
        Right (Right fullPath) -> do
          relRes <- trySync (relativeToWorkspace ws fullPath)
          pure $ case relRes of
            Right rel -> nub [rawPath, rel]
            Left _    -> [rawPath]
        _ -> pure [rawPath]

-- | Run an 'AgentProgram' using the configured inference endpoint and local filesystem.
runIO :: IOEnv -> AgentProgram a -> IO a
runIO env prog = foldAgentProgram (ioAlgebra env) prog
