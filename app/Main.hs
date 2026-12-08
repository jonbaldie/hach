{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Main (main) where

import Hach.Antigravity.Runner
  ( AntigravityLaunch(..)
  , AntigravityTurnResult(..)
  , externalAgentLogin
  , externalAgentModels
  , markAcpMessage
  , runAntigravityTurn
  , startExternalRuntime
  , stopAntigravityRuntime
  )
import Hach.Core
import Hach.ChatGPT.Auth (chatGPTLogin, chatGPTModelOptions, chatGPTModels)
import Hach.CLI
import Hach.OpenRouterAuth (loginOpenRouter)
import Hach.Env
import Hach.Exception (trySync)
import Hach.GoalCommand
import Hach.GoalTrust (GoalTrustChange(..), changeGoalTrust)
import Hach.HTTP (httpClientInitializationError)
import Hach.Logout (logoutProvider, parseLogoutProvider)
import Hach.Update (updateHach)
import Hach.Memory (ProjectInitializationResult(..), initializeWorkspaceInstructionsFile)
import Hach.Inference
  ( InferenceConnection(..)
  , InferenceInterface(..)
  , ProviderCapabilities(..)
  , interfaceLabel
  , interfaceName
  , parseInferenceInterface
  , providerCapabilities
  )
import qualified Hach.Git as Git
import Hach.Interpreter.IO
import Hach.Sessions
  ( SessionDestination
  , buildSessionHistory
  , checkpointRunSession
  , cleanHistoryForSession
  , generateSessionId
  , loadSessionAcpRoute
  , loadSessionGoal
  , saveSessionAcpId
  , saveSessionGoal
  , resolveSessionLoad
  , resolveSessionTarget
  , saveRunSession
  )
import Hach.Skills (expandSlashInvokedPrompt)
import Hach.Settings (Settings (..), defaultSettings, goalUnavailable, loadLayeredSettings)
import Hach.Tools
import Hach.TUI.App (runTui)
import Hach.Types
import Hach.UsageTelemetry (newUsageTelemetrySink)
import Control.Exception (finally, tryJust)
import Control.Monad (forM_, unless, void, when)
import Data.Char (isSpace)
import Data.List ((\\))
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (doesDirectoryExist, getCurrentDirectory, makeAbsolute)
import System.Environment (getArgs)
import Data.Version (showVersion)
import qualified Paths_hach as Paths
import System.Exit (ExitCode(..), exitFailure, exitSuccess, exitWith)
import System.IO (hFlush, hIsTerminalDevice, hPutStrLn, hSetEncoding, stderr, stdin, stdout, utf8)
import System.IO.Error (catchIOError, isEOFError, tryIOError)

-- | Background tasks run in their own process groups, so nothing else would
-- stop them when Hach exits, however it exits.
main :: IO ()
main = do
  installForegroundSignalHandler
  runHach `finally` stopBackgroundTasks

runHach :: IO ()
runHach = do
  rawArgs <- getArgs
  case rawArgs of
    ["update"] -> runAuth updateHach TIO.putStrLn
    ["auth", "login", "openrouter"] -> runAuth loginOpenRouter (const (putStrLn "Saved OpenRouter key for this user."))
    ["auth", "login", "chatgpt"] -> runAuth chatGPTLogin (const (putStrLn "Connected. Run hach auth models chatgpt to choose a model."))
    ["auth", "login", provider] | Just agent <- authAgent provider ->
      runAuth (externalAgentLogin agent) (const (putStrLn ("Connected. Run hach auth models " <> provider <> " to choose a model.")))
    ["auth", "logout", provider] | Just selected <- parseLogoutProvider (T.pack provider) ->
      runAuth (logoutProvider selected) (mapM_ TIO.putStrLn)
    ["auth", "models", "chatgpt"] -> runAuth chatGPTModels (mapM_ TIO.putStrLn)
    ["auth", "models", provider] | Just agent <- authAgent provider ->
      runAuth (requireCurrentDirectory dieCommand >>= externalAgentModels agent) (mapM_ TIO.putStrLn)
    "auth" : _ -> dieCommand "Usage: hach auth login {openrouter|chatgpt|antigravity|xai}; hach auth logout {openrouter|chatgpt|antigravity|xai}; hach auth models {chatgpt|antigravity|xai}"
    ["goal", "trust"] -> runGoalTrust TrustWorkspace "Saved /goal approval for "
    ["goal", "untrust"] -> runGoalTrust UntrustWorkspace "Removed saved /goal approval for "
    "goal" : action : _ | action `elem` ["trust", "untrust"] ->
      dieCommand "Usage: hach goal {trust|untrust}"
    _ -> pure ()

  opts@CliOptions{..} <- case parseCliArgs rawArgs of
    Left err -> do
      putStrLn ("Argument error: " <> err)
      putStrLn cliUsageHint
      exitFailure
    Right parsed -> pure parsed

  let intent = startupIntent opts
      toolProfile = fromMaybe Slimline optToolProfile
  when (intent == IntentHeadless) $ mapM_ (`hSetEncoding` utf8) [stdout, stderr]
  case intent of
    IntentHelp -> do
      putStr cliHelpText
      exitSuccess
    IntentVersion -> do
      putStrLn ("hach " <> showVersion Paths.version)
      exitSuccess
    _ -> pure ()

  -- Under '--print' even a configuration failure is the run's result, so it
  -- honours '--output-format' like any other failed run.
  let failConfiguration :: String -> IO a
      failConfiguration err = do
        if optPrint
          then TIO.putStrLn (formatPrintResult optOutputFormat (AgentFailed (T.pack err)))
          else putStrLn err
        exitFailure

  cwd <- requireCurrentDirectory (if optPrint then failConfiguration . T.unpack else dieCommand)
  let resolveWorkspace = resolveStartupWorkspace cwd opts
      validateFlagDirs onError = validateWorkingDirs onError (resolveWorkingDirs optAddDir defaultSettings)

  case intent of
    IntentExec cmd -> do
      _ <- validateFlagDirs (dieCommand . T.pack)
      workspace <- resolveWorkspace
      (code, out, err) <- runExecCommand workspace
          (Just (fromMaybe defaultExecTimeoutSeconds optExecTimeout)) cmd
      TIO.putStr out
      TIO.hPutStr stderr err
      exitWith code
    IntentInit -> do
      workspace <- resolveWorkspace
      result <- initializeWorkspaceInstructionsFile workspace
      case result of
        ProjectInitialized -> do
          putStrLn "Initialized CLAUDE.md guidelines template."
          exitSuccess
        ProjectAlreadyPresent -> do
          putStrLn "CLAUDE.md already exists; left it unchanged."
          exitSuccess
        ProjectInitializationFailed err -> do
          TIO.putStrLn ("Error: " <> err)
          exitFailure
    _ -> pure ()

  flagDirs <- validateFlagDirs failConfiguration
  let validateSettingsDirs settings =
        validateWorkingDirs failConfiguration (resolveWorkingDirs [] settings \\ optAddDir)
  -- Preflight only when worktree creation would otherwise happen first.
  mWorktreeConfig <- case optWorktree of
    Nothing -> pure Nothing
    Just _ -> do
      settings <- loadLayeredSettings cwd >>= either (failConfiguration . renderEnvError . EnvSettingsInvalid) pure
      dirs <- validateSettingsDirs settings
      pure (Just (settings, dirs))
  activeWorkspace <- resolveWorkspace

  let sessionTarget = resolveSessionTarget optContinue optResume optSessionId
  sessionRes <- resolveSessionLoad activeWorkspace sessionTarget
  (destination, mLoadedSession) <- either failConfiguration pure sessionRes
  activeSid <- maybe generateSessionId (pure . siId . fst) mLoadedSession
  let mPrevInfo = fmap fst mLoadedSession
      mLoadedHistory = fmap snd mLoadedSession

  when ((mPrevInfo >>= siProvider) == Just "xai") $
    failConfiguration grokResumeError

  restored <- if isJust mLoadedSession then
    loadSessionGoal destination activeSid `catchIOError` \_ -> failConfiguration "Cannot restore the saved session goal."
    else pure Nothing

  let externalProvider = maybe False (isJust . authAgent . T.unpack)
      cliOrLockedExternal = externalProvider (mPrevInfo >>= siProvider) || externalProvider optProvider

  headlessTurn <- case intent of
    IntentHeadless -> do
      mapM_ (TIO.hPutStrLn stderr . ("Goal restored: " <>)) restored
      Just <$> prepareHeadlessTurn (not cliOrLockedExternal) opts cwd activeWorkspace destination activeSid restored
    _ -> pure Nothing

  flags <- case mPrevInfo of
    Just info | Just locked <- siProvider info, locked `elem` ["chatgpt", "antigravity"] -> do
      let label = if locked == "chatgpt" then "the ChatGPT plan" else "Antigravity"
      when (maybe False ((/= locked) . T.strip) optProvider) $
        failConfiguration ("This session uses " <> label <> ". Start a new session to use another provider.")
      let model = case optModel of
            Just requested | not (T.null (T.strip requested)) -> requested
            _ -> siModel info
      pure (InferenceFlags (Just locked) optBaseUrl (Just model))
    _ -> pure (InferenceFlags optProvider optBaseUrl optModel)
  envRes <- case mWorktreeConfig of
    Nothing -> resolveEnvConfig flags (Just ".env")
    Just (settings, _) -> resolveEnvConfigWithSettings flags (Just ".env") settings
  EnvConfig{..} <- either (failConfiguration . renderEnvError) pure envRes

  let caps = providerCapabilities (icInterface envConnection)
      runnerLabel = case pcToolOwner caps of
        ExternalAgentTools agent -> T.unpack (externalAgentRunnerLabel agent)
        HachOwnedTools -> "Hach"
      goalError = "/goal is not supported when " <> runnerLabel <> " runs tools."
  case (mPrevInfo, pcToolOwner caps) of
    (Just _, ExternalAgentTools GrokAgent) -> failConfiguration grokResumeError
    (Just info, ExternalAgentTools agent)
      | Just prev <- siProvider info, prev /= interfaceName (icInterface envConnection) ->
          failConfiguration ("This session uses " <> T.unpack prev <> ". Start a new session to use " <> T.unpack (externalAgentName (externalAgentConfig agent)) <> ".")
    _ -> pure ()

  either failConfiguration pure (validateProviderOptions caps opts envSettings)
  case headlessTurn of
    Just (NewGoal _) | not (pcSupportsGoals caps) ->
      failConfiguration goalError
    Just (UserTurn _ (Just _)) | not (pcSupportsGoals caps) ->
      failConfiguration goalError
    _ -> pure ()

  settingDirs <- case mWorktreeConfig of
    Nothing -> validateSettingsDirs envSettings
    Just (_, dirs) -> pure dirs
  planModels <- if icInterface envConnection /= InterfaceChatGPT then pure Nothing else do
    available <- chatGPTModelOptions >>= either (failConfiguration . T.unpack) pure
    when (envModel `notElem` map fst available) $
      failConfiguration "Model not available for this ChatGPT plan. Run hach auth models chatgpt."
    pure (Just available)

  effort <- case optEffort of
    Just override -> pure override
    Nothing -> either (failConfiguration . ("Configuration error: " <>)) pure
      (resolveEffortLevel envSettings)

  when (intent == IntentTui) $ do
    forM_ [(stdin, "stdin"), (stdout, "stdout")] $ \(handle, stream) -> do
      terminal <- hIsTerminalDevice handle
      unless terminal $
        dieCommand ("The Hach TUI requires a terminal on " <> stream <> ". Run in a terminal or use --no-tui.")

  let perms = defaultIOEnvPermissions
        { iopInitialMode = resolvePermissionMode optPermissionMode optDangerouslySkipPerms envSettings
        , iopRules       = setPermissionRules envSettings
        , iopHooks       = setHooks envSettings
        }
  ioEnvResult <- trySync (newIOEnvWithPermissions perms envConnection envModel cwd (headlessVerbose opts))
  ioEnv0 <- case ioEnvResult of
    Left _ -> failConfiguration (T.unpack httpClientInitializationError)
    Right env -> pure env
  mTelemetrySink <- mapM newUsageTelemetrySink (resolveUsageLog optUsageLog envSettings)
  let ioEnv = ioEnv0
        { ioEffortLevel = effort
        , ioWorkingDirs = flagDirs <> settingDirs
        , ioToolProfile = toolProfile
        , ioUsageTelemetry = mTelemetrySink
        }
  case optWorktree of
    Nothing -> pure ()
    Just _  -> interpEnterWorktree (ioAlgebra ioEnv) activeWorkspace

  _ <- runIO ioEnv (sessionStartHook activeSid (isJust mLoadedSession))

  let maxBudgetUsd = resolveMaxBudgetUsd optMaxBudgetUsd envSettings
      autoCompactLimit = resolveAutoCompactLimit optAutoCompactLimit envSettings
      modelPolicy targetCaps = validateProviderOptions targetCaps opts { optBaseUrl = Nothing }
        envSettings { setEffortLevel = Nothing }

  case pcToolOwner caps of
    ExternalAgentTools agent -> do
      case headlessTurn of
        Just (UserTurn input _) | T.null input ->
          failConfiguration "Empty task prompt provided. Exiting."
        _ -> pure ()
      mAcpRoute <- case mLoadedSession of
        Nothing -> pure Nothing
        Just _ -> do
          saved <- loadSessionAcpRoute destination activeSid
          case saved of
            Nothing -> failConfiguration "Cannot resume this session with Antigravity: no saved ACP session ID was found."
            Just route -> pure (Just route)
      let mAcpSid = fst <$> mAcpRoute
          loadedExternal = case mAcpRoute of
            Just (_, False) -> fmap (fmap (map markAcpMessage)) mLoadedSession
            _ -> mLoadedSession
          mRequestedModel = if T.null (T.strip envModel) then Nothing else Just envModel
      launch <- startExternalRuntime agent activeWorkspace mAcpSid mRequestedModel
        >>= either (failConfiguration . T.unpack) pure
      let ioEnv' = ioEnv { ioModel = alModel launch }
      case headlessTurn of
        Nothing ->
          runTui (Just launch) modelPolicy optMouse ioEnv' planModels optPrompt optMaxTurns maxBudgetUsd autoCompactLimit optAppendSystemPrompt (setTheme envSettings) destination activeSid loadedExternal restored
        Just turn -> flip finally (stopAntigravityRuntime (alRuntime launch)) $ do
          currentWorkspace <- currentIOWorkspace ioEnv'
          when (headlessEmitsBanners opts) $
            printHeadlessBanner currentWorkspace
              [ "Provider:    " <> T.unpack (interfaceLabel (icInterface envConnection))
              , "Tool runner: " <> runnerLabel
              ]
              (ioModel ioEnv') (iopInitialMode perms)
          rawPrompt <- case turn of
            NewGoal _ -> failConfiguration goalError
            UserTurn input _ -> expandSlashInvokedPrompt currentWorkspace input
          when (not optPrint) $
            putStrLn ("\nStarting " <> runnerLabel <> " turn for task: " <> T.unpack rawPrompt)
          let emitEvent ev = do
                renderEventIO (headlessVerbose opts) ev
                case ev of
                  EvPartialResponse _ | headlessVerbose opts -> hFlush stdout
                  _ -> pure ()
          turnRes <- runAntigravityTurn (alRuntime launch) ioEnv' emitEvent rawPrompt
          let priorHistory = maybe [] (cleanHistoryForSession . snd) loadedExternal
              fullHistory = priorHistory ++ map markAcpMessage (atrMessages turnRes)
          saved <- saveRunSession destination activeSid envConnection (ioModel ioEnv') mPrevInfo 0 fullHistory
          when (agent == AntigravityAgent && saved) $
            saveSessionAcpId destination activeSid (atrSessionId turnRes)
              `catchIOError` \err -> hPutStrLn stderr ("ACP session sidecar save error: " <> show err)
          if optPrint
            then TIO.putStrLn (formatPrintResult optOutputFormat (atrResult turnRes))
            else reportHeadlessOutcome "Task successfully completed!" fullHistory (runOutcome (atrResult turnRes) Nothing)
          exitOnHeadlessFailure (atrResult turnRes)
    HachOwnedTools -> case headlessTurn of
      Nothing -> runTui Nothing modelPolicy optMouse ioEnv planModels optPrompt optMaxTurns maxBudgetUsd autoCompactLimit optAppendSystemPrompt (setTheme envSettings) destination activeSid mLoadedSession restored
      Just turn -> do
        currentWorkspace <- currentIOWorkspace ioEnv
        when (headlessEmitsBanners opts) $
          printHeadlessBanner currentWorkspace
            [ "Provider:  " <> T.unpack (interfaceName (icInterface envConnection))
                <> " (" <> T.unpack (icEndpoint envConnection) <> ")"
            ]
            envModel (iopInitialMode perms)

        case turn of
          UserTurn input _ | T.null input -> failConfiguration "Empty task prompt provided. Exiting."
          _ -> pure ()
        prompt <- case turn of
          NewGoal c -> pure (goalKickoff c)
          UserTurn input _ -> expandSlashInvokedPrompt currentWorkspace input
        (sysPrompt, _) <- loadProfilePrompt toolProfile currentWorkspace optAppendSystemPrompt
        let tools = toolsForProfile toolProfile
            agentConfig = AgentConfig envModel (Just sysPrompt) optMaxTurns maxBudgetUsd autoCompactLimit
            initialHistory = buildSessionHistory sysPrompt mLoadedHistory prompt
            goalCheckpoint action = action `catchIOError` \err ->
              failConfiguration ("Goal checkpoint failed: " <> show err)
            save spent history = goalCheckpoint $ void
              (checkpointRunSession destination activeSid envConnection envModel mPrevInfo spent history)
            saveGoal condition = goalCheckpoint (saveSessionGoal destination activeSid condition)

        let goalRun = case turn of
              NewGoal c -> Just (goalLoop agentConfig tools c)
              UserTurn _ condition -> goalLoopFrom agentConfig tools . initialGoalState <$> condition
        case goalRun of
          Just run -> do
            case turn of
              NewGoal c -> do
                saveGoal (Just c)
                save 0 initialHistory
              _ -> pure ()
            cap <- goalBlockCap
            let algebra = ioAlgebra ioEnv
                checkpoint ev = case ev of
                  EvGoalCheckpoint goal history spent -> do
                    save spent history
                    when (gsStatus goal /= GoalActive) (saveGoal Nothing)
                  _ -> interpLog algebra ev
            (result, finalHistory, goalState, spentUsd) <-
              foldAgentProgram algebra { interpLog = checkpoint } (run cap initialHistory)
            when (gsStatus goalState == GoalActive) (save spentUsd finalHistory)

            if optPrint
              then TIO.putStrLn (formatPrintGoalResult optOutputFormat goalState result)
              else do
                reportHeadlessOutcome "Task completed." finalHistory (runOutcome result (Just goalState))
                printGoalSummary goalState

            exitOnHeadlessFailureWith (Just goalState) result

          Nothing -> do
            when (not optPrint) $
              putStrLn ("\nStarting agent loop for task: " <> T.unpack prompt)
            (result, finalHistory, spentUsd) <- runIO ioEnv (agentLoop agentConfig tools initialHistory)
            _ <- saveRunSession destination activeSid envConnection envModel mPrevInfo spentUsd finalHistory

            if optPrint
              then TIO.putStrLn (formatPrintResult optOutputFormat result)
              else reportHeadlessOutcome "Task successfully completed!" finalHistory (runOutcome result Nothing)

            exitOnHeadlessFailure result

authAgent :: String -> Maybe ExternalAgent
authAgent provider = case parseInferenceInterface (T.pack provider) of
  Right iface | ExternalAgentTools agent <- pcToolOwner (providerCapabilities iface) -> Just agent
  _ -> Nothing

grokResumeError :: String
grokResumeError = "Resuming saved sessions is not supported with Grok Build. Start a new session."

printHeadlessBanner :: FilePath -> [String] -> T.Text -> PermissionMode -> IO ()
printHeadlessBanner workspace providerLines model permMode = do
  putStrLn "========================================================"
  putStrLn "  Haskell Agentic Coding Harness (hach)                 "
  putStrLn "========================================================"
  putStrLn ("Workspace: " <> workspace)
  mapM_ putStrLn providerLines
  putStrLn ("Model:     " <> T.unpack model)
  putStrLn ("Permissions: " <> T.unpack (permissionModeName permMode))
  putStrLn "========================================================"

runAuth :: IO (Either T.Text a) -> (a -> IO ()) -> IO b
runAuth action render = action >>= either dieCommand (\value -> render value >> exitSuccess)

runGoalTrust :: GoalTrustChange -> String -> IO a
runGoalTrust change message = do
  result <- tryIOError (changeGoalTrust change)
  case result of
    Left err -> dieCommand ("Could not update workspace goal trust: " <> T.pack (show err))
    Right workspace -> putStrLn (message <> show workspace) >> exitSuccess

requireCurrentDirectory :: (T.Text -> IO FilePath) -> IO FilePath
requireCurrentDirectory failStartup = getCurrentDirectory `catchIOError` \_ ->
  failStartup "Cannot determine the current working directory. Change to an existing directory and retry."

dieCommand :: T.Text -> IO a
dieCommand err = TIO.hPutStrLn stderr err >> exitFailure

data HeadlessTurn = NewGoal T.Text | UserTurn T.Text (Maybe T.Text)

-- Status and clear are session commands, not inference requests. They also
-- work without a configured model or credential.
prepareHeadlessTurn :: Bool -> CliOptions -> FilePath -> FilePath -> SessionDestination -> T.Text -> Maybe T.Text -> IO HeadlessTurn
prepareHeadlessTurn goalsAllowed CliOptions{..} startup workspace destination sid restored = do
  input <- case optPrompt of
    Just p -> pure p
    Nothing -> do
      when (not optPrint) (putStrLn "Enter your task/request:")
      result <- tryJust (\err -> if isEOFError err then Just () else Nothing) TIO.getLine
      pure (either (const T.empty) id result)
  let report :: AgentResult -> IO a
      report result = do
        TIO.putStrLn (formatPrintResult (if optPrint then optOutputFormat else OutputText) result)
        case result of
          AgentFailed _ -> exitFailure
          _ -> exitSuccess
      checkGate root = goalUnavailable root >>= mapM_ (report . AgentFailed)
      requireGoal = do
        checkGate workspace
        when (startup /= workspace) (checkGate startup)
  case parseGoalCommand input of
    Just GoalStatusQuery -> report (AgentCompleted (goalStatusText (initialGoalState <$> restored)))
    Just ClearGoal -> do
      saveSessionGoal destination sid Nothing
      report (AgentCompleted (maybe "No goal set" ("Goal cleared: " <>) restored))
    Just (InvalidGoal err) -> report (AgentFailed err)
    Just (SetGoal condition) -> do
      when goalsAllowed requireGoal
      pure (NewGoal condition)
    Nothing -> do
      when (isJust restored && goalsAllowed) requireGoal
      pure (UserTurn (T.strip input) restored)

-- | Print how a headless (non-'--print') run ended, from its classified
-- outcome.
reportHeadlessOutcome :: String -> [Message] -> RunOutcome -> IO ()
reportHeadlessOutcome successBanner finalHistory outcome = case outcome of
  RunSucceeded _ -> do
    putStrLn ("\n" <> successBanner)
    putStrLn ("Total dialogue messages in history: " <> show (length finalHistory))
  RunFailed (AgentError err) ->
    putStrLn ("\nAgent failed with error: " <> T.unpack err)
  _ ->
    putStrLn ("\n" <> T.unpack (renderRunOutcome outcome))

-- | Headless failures must be visible to shell callers through the process
-- status, after the result has been rendered in the requested format.
exitOnHeadlessFailure :: AgentResult -> IO ()
exitOnHeadlessFailure = exitOnHeadlessFailureWith Nothing

-- | Headless failure exit taking optional goal state into account.
exitOnHeadlessFailureWith :: Maybe GoalState -> AgentResult -> IO ()
exitOnHeadlessFailureWith mGs result =
  case resolveHeadlessExitCode result mGs of
    ExitSuccess      -> pure ()
    ExitFailure code -> exitWith (ExitFailure code)

validateWorkingDirs :: (String -> IO FilePath) -> [FilePath] -> IO [FilePath]
validateWorkingDirs failStartup = traverse validate
  where
    validate path
      | all isSpace path = invalid
      | otherwise = do
          absolute <- makeAbsolute path
          exists <- doesDirectoryExist absolute
          if exists then pure absolute else invalid
      where
        invalid = failStartup ("Configuration error: Additional working directory " <> show path <>
          " does not exist or is not a directory. Check --add-dir and working_directories.")

-- | Resolve the workspace selected by the CLI before any task, command, or TUI
-- work begins. The process remains rooted at the repository checkout so the
-- interpreter can still create sibling worktrees and exit back to that root.
resolveStartupWorkspace :: FilePath -> CliOptions -> IO FilePath
resolveStartupWorkspace cwd CliOptions{..} = case optWorktree of
  Nothing -> pure cwd
  Just name -> do
    result <- Git.createWorktree cwd name
    case result of
      Left err -> do
        let worktreeError = "Worktree error: " <> err
        if optPrint
          then TIO.putStrLn (formatPrintResult optOutputFormat (AgentFailed worktreeError))
          else TIO.putStrLn worktreeError
        exitFailure
      Right workspace -> pure workspace

-- | Print a summary of the goal state after a headless goal run.
printGoalSummary :: GoalState -> IO ()
printGoalSummary gs = do
  putStrLn "\n--- Goal Summary ---"
  TIO.putStrLn ("  Condition: " <> gsCondition gs)
  putStrLn ("  Status:    " <> show (gsStatus gs))
  putStrLn ("  Turns:     " <> show (gsTurnCount gs))
  case gsLastReason gs of
    Just r  -> TIO.putStrLn ("  Reason:    " <> r)
    Nothing -> pure ()
  case gsLastVerdict gs of
    Just v  -> putStrLn ("  Verdict:   " <> show v)
    Nothing -> pure ()
