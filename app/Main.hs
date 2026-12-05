{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Main (main) where

import Hach.Core
import Hach.ChatGPT.Auth (chatGPTLogin, chatGPTModels)
import Hach.CLI
import Hach.OpenRouterAuth (loginOpenRouter)
import Hach.Env
import Hach.GoalCommand
import Hach.GoalTrust (GoalTrustChange(..), changeGoalTrust)
import Hach.Memory (ProjectInitializationResult(..), initializeWorkspaceInstructionsFile)
import Hach.Inference (InferenceConnection(..), InferenceInterface(..), interfaceName)
import qualified Hach.Git as Git
import Hach.Interpreter.IO
import Hach.Sessions
  ( SessionDestination
  , buildSessionHistory
  , checkpointRunSession
  , generateSessionId
  , loadSessionGoal
  , saveSessionGoal
  , resolveSessionLoad
  , resolveSessionTarget
  , saveRunSession
  )
import Hach.Skills (expandSlashInvokedPrompt)
import Hach.Settings (Settings (..), goalUnavailable)
import Hach.Tools
import Hach.TUI.App (runTui)
import Hach.Types
import Control.Exception (finally, tryJust)
import Control.Monad (when)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (getCurrentDirectory, makeAbsolute)
import System.Environment (getArgs)
import Data.Version (showVersion)
import qualified Paths_hach as Paths
import System.Exit (ExitCode(..), exitFailure, exitSuccess, exitWith)
import System.IO (hSetEncoding, stderr, stdout, utf8)
import System.IO.Error (catchIOError, isEOFError, tryIOError)

-- | Background tasks run in their own process groups, so nothing else would
-- stop them when Hach exits, however it exits.
main :: IO ()
main = runHach `finally` stopBackgroundTasks

runHach :: IO ()
runHach = do
  rawArgs <- getArgs
  case rawArgs of
    ["auth", "login", "openrouter"] -> runAuth loginOpenRouter (const (putStrLn "Saved OpenRouter key for this user."))
    ["auth", "login", "chatgpt"] -> runAuth chatGPTLogin (const (putStrLn "Connected. Run hach auth models chatgpt to choose a model."))
    ["auth", "models", "chatgpt"] -> runAuth chatGPTModels (mapM_ TIO.putStrLn)
    "auth" : _ -> dieCommand "Usage: hach auth login {openrouter|chatgpt}; hach auth models chatgpt"
    ["goal", "trust"] -> runGoalTrust TrustWorkspace "Saved /goal approval for "
    ["goal", "untrust"] -> runGoalTrust UntrustWorkspace "Removed saved /goal approval for "
    "goal" : action : _ | action `elem` ["trust", "untrust"] ->
      dieCommand "Usage: hach goal {trust|untrust}"
    _ -> pure ()
  cwd     <- getCurrentDirectory

  opts@CliOptions{..} <- case parseCliArgs rawArgs of
    Left err -> do
      putStrLn ("Argument error: " <> err)
      putStrLn cliUsageHint
      exitFailure
    Right parsed -> pure parsed

  let intent = startupIntent opts
  when (intent == IntentHeadless) $ mapM_ (`hSetEncoding` utf8) [stdout, stderr]
  case intent of
    IntentHelp -> do
      putStr cliHelpText
      exitSuccess
    IntentVersion -> do
      putStrLn ("hach " <> showVersion Paths.version)
      exitSuccess
    _ -> pure ()

  activeWorkspace <- resolveStartupWorkspace cwd opts

  case intent of
    IntentExec cmd -> do
      (code, out, err) <- runExecCommand activeWorkspace
          (Just (fromMaybe defaultExecTimeoutSeconds optExecTimeout)) cmd
      TIO.putStr out
      TIO.hPutStr stderr err
      exitWith code
    IntentInit -> do
      result <- initializeWorkspaceInstructionsFile activeWorkspace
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
    IntentTui -> pure ()
    IntentHeadless -> pure ()
    IntentHelp -> pure ()
    IntentVersion -> pure ()

  -- Under '--print' even a configuration failure is the run's result, so it
  -- honours '--output-format' like any other failed run.
  let failConfiguration :: String -> IO a
      failConfiguration err = do
        if optPrint
          then TIO.putStrLn (formatPrintResult optOutputFormat (AgentFailed (T.pack err)))
          else putStrLn err
        exitFailure

  let sessionTarget = resolveSessionTarget optContinue optResume optSessionId
  sessionRes <- resolveSessionLoad activeWorkspace sessionTarget
  (destination, mLoadedSession) <- either failConfiguration pure sessionRes
  activeSid <- maybe generateSessionId (pure . siId . fst) mLoadedSession
  let mPrevInfo = fmap fst mLoadedSession
      mLoadedHistory = fmap snd mLoadedSession

  restored <- if isJust mLoadedSession then
    loadSessionGoal destination activeSid `catchIOError` \_ -> failConfiguration "Cannot restore the saved session goal."
    else pure Nothing

  headlessTurn <- case intent of
    IntentHeadless -> do
      mapM_ (TIO.hPutStrLn stderr . ("Goal restored: " <>)) restored
      Just <$> prepareHeadlessTurn opts cwd activeWorkspace destination activeSid restored
    _ -> pure Nothing

  flags <- case mPrevInfo of
    Just info | siProvider info == Just "chatgpt" -> do
      when (maybe False ((/= "chatgpt") . T.strip) optProvider) $
        failConfiguration "This session uses the ChatGPT plan. Start a new session to use another provider."
      let model = case optModel of
            Just requested | not (T.null (T.strip requested)) -> requested
            _ -> siModel info
      pure (InferenceFlags (Just "chatgpt") optBaseUrl (Just model))
    _ -> pure (InferenceFlags optProvider optBaseUrl optModel)
  envRes <- resolveEnvConfig flags (Just ".env")
  EnvConfig{..} <- either (failConfiguration . renderEnvError) pure envRes

  planModels <- if icInterface envConnection /= InterfaceChatGPT then pure Nothing else do
    -- Discovery can fail before either the headless loop or the TUI gets to save.
    when ((mPrevInfo >>= siProvider) /= Just "chatgpt") $
      checkpointRunSession destination activeSid envConnection envModel mPrevInfo 0
        (fromMaybe [] mLoadedHistory) `catchIOError` \err ->
          failConfiguration ("Could not save ChatGPT session before model discovery: " <> show err)
    available <- chatGPTModels >>= either (failConfiguration . T.unpack) pure
    when (envModel `notElem` available) $
      failConfiguration "Model not available for this ChatGPT plan. Run hach auth models chatgpt."
    pure (Just available)

  effort <- either (failConfiguration . ("Configuration error: " <>)) pure
    (resolveEffortLevel envSettings)

  let perms = defaultIOEnvPermissions
        { iopInitialMode = resolvePermissionMode optPermissionMode optDangerouslySkipPerms envSettings
        , iopRules       = setPermissionRules envSettings
        , iopHooks       = setHooks envSettings
        }
  -- Additional working directories are resolved against the startup cwd so a
  -- relative @--add-dir@ keeps meaning the same directory after the agent
  -- enters a worktree.
  workingDirs <- mapM makeAbsolute (resolveWorkingDirs optAddDir envSettings)
  ioEnv0 <- newIOEnvWithPermissions perms envConnection envModel cwd (headlessVerbose opts)
  let ioEnv = ioEnv0 { ioEffortLevel = effort, ioWorkingDirs = workingDirs, ioToolProfile = optToolProfile }
  case optWorktree of
    Nothing -> pure ()
    Just _  -> interpEnterWorktree (ioAlgebra ioEnv) activeWorkspace

  _ <- runIO ioEnv (sessionStartHook activeSid (isJust mLoadedSession))

  let maxBudgetUsd = resolveMaxBudgetUsd optMaxBudgetUsd envSettings
      autoCompactLimit = resolveAutoCompactLimit optAutoCompactLimit envSettings

  case headlessTurn of
    Nothing -> runTui optMouse ioEnv planModels optPrompt optMaxTurns maxBudgetUsd autoCompactLimit optAppendSystemPrompt (setTheme envSettings) destination activeSid mLoadedSession restored
    Just turn -> do
      currentWorkspace <- currentIOWorkspace ioEnv
      when (headlessEmitsBanners opts) $ do
        putStrLn "========================================================"
        putStrLn "  Haskell Agentic Coding Harness (hach)                 "
        putStrLn "========================================================"
        putStrLn ("Workspace: " <> currentWorkspace)
        putStrLn ("Provider:  " <> T.unpack (interfaceName (icInterface envConnection))
                    <> " (" <> T.unpack (icEndpoint envConnection) <> ")")
        putStrLn ("Model:     " <> T.unpack envModel)
        putStrLn ("Permissions: " <> T.unpack (permissionModeName (iopInitialMode perms)))
        putStrLn "========================================================"

      case turn of
        UserTurn input _ | T.null input -> failConfiguration "Empty task prompt provided. Exiting."
        _ -> pure ()
      prompt <- case turn of
        NewGoal c -> pure (goalKickoff c)
        UserTurn input _ -> expandSlashInvokedPrompt currentWorkspace input
      (sysPrompt, _) <- loadProfilePrompt optToolProfile currentWorkspace optAppendSystemPrompt
      let tools = toolsForProfile optToolProfile
          agentConfig = AgentConfig envModel (Just sysPrompt) optMaxTurns maxBudgetUsd autoCompactLimit
          initialHistory = buildSessionHistory sysPrompt mLoadedHistory prompt
          goalCheckpoint action = action `catchIOError` \err ->
            failConfiguration ("Goal checkpoint failed: " <> show err)
          save spent history = goalCheckpoint (checkpointRunSession destination activeSid envConnection envModel mPrevInfo spent history)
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
          saveRunSession destination activeSid envConnection envModel mPrevInfo spentUsd finalHistory

          if optPrint
            then TIO.putStrLn (formatPrintResult optOutputFormat result)
            else reportHeadlessOutcome "Task successfully completed!" finalHistory (runOutcome result Nothing)

          exitOnHeadlessFailure result

runAuth :: IO (Either T.Text a) -> (a -> IO ()) -> IO b
runAuth action render = action >>= either dieCommand (\value -> render value >> exitSuccess)

runGoalTrust :: GoalTrustChange -> String -> IO a
runGoalTrust change message = do
  result <- tryIOError (changeGoalTrust change)
  case result of
    Left err -> dieCommand ("Could not update workspace goal trust: " <> T.pack (show err))
    Right workspace -> putStrLn (message <> show workspace) >> exitSuccess

dieCommand :: T.Text -> IO a
dieCommand err = TIO.hPutStrLn stderr err >> exitFailure

data HeadlessTurn = NewGoal T.Text | UserTurn T.Text (Maybe T.Text)

-- Status and clear are session commands, not inference requests. They also
-- work without a configured model or credential.
prepareHeadlessTurn :: CliOptions -> FilePath -> FilePath -> SessionDestination -> T.Text -> Maybe T.Text -> IO HeadlessTurn
prepareHeadlessTurn CliOptions{..} startup workspace destination sid restored = do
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
      requireGoal
      pure (NewGoal condition)
    Nothing -> do
      when (isJust restored) requireGoal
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
