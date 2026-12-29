{-# LANGUAGE LambdaCase #-}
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
import Hach.Critic (ConfigLayer(..), CriticBoundStartup(..), CriticEffortSource(..), CriticPlan(..), CriticProvider(..), CriticResolvedStartup(..), PrimaryTrust(..), bindPrimaryStartupCritic, resolveCriticCatalogEffort)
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
  ( CatalogFetchResult(..)
  , InferenceConnection(..)
  , InferenceInterface(..)
  , ProviderCapabilities(..)
  , ModelInfo(ModelInfo, miId, miContext, miEfforts)
  , dedupModelInfos
  , discoverOpenCodeGoCatalog
  , fetchHttpModels
  , fetchHttpModelsCatalog
  , freeGoModelId
  , openCodeGoPreferredModel
  , newInferenceManager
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
import Hach.Settings (Settings (..), defaultSettings, goalUnavailable, loadLayeredSettingsWithUser)
import Hach.Tools
import Hach.TUI.App (runTui)
import Hach.Types
import Hach.UsageTelemetry (newUsageTelemetrySink)
import Control.Applicative ((<|>))
import Control.Exception (finally, tryJust)
import Control.Monad (forM_, unless, void, when)
import Data.Char (isSpace)
import Data.Either (fromRight)
import Data.Fixed (Pico)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List ((\\), find)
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

data WorktreePreflight = WorktreePreflight
  { wpUserSettings      :: !Settings
  , wpWorkspaceSettings :: !Settings
  , wpLayeredSettings   :: !Settings
  , wpWorkingDirs       :: ![FilePath]
  }

data SessionBootstrap = SessionBootstrap
  { sbCwd            :: !FilePath
  , sbWorkspace      :: !FilePath
  , sbFlagDirs       :: ![FilePath]
  , sbWorktreeConfig :: !(Maybe WorktreePreflight)
  , sbDestination    :: !SessionDestination
  , sbSessionId      :: !T.Text
  , sbLoadedSession  :: !(Maybe (SessionInfo, [Message]))
  , sbRestoredGoal   :: !(Maybe T.Text)
  , sbHeadlessTurn   :: !(Maybe HeadlessTurn)
  }

data RuntimeContext = RuntimeContext
  { rcOptions          :: !CliOptions
  , rcBootstrap        :: !SessionBootstrap
  , rcEnvConfig        :: !(EnvConfig T.Text)
  , rcCapabilities     :: !ProviderCapabilities
  , rcPermissions      :: !IOEnvPermissions
  , rcIOEnv            :: !IOEnv
  , rcPlanModels       :: !(Maybe [(T.Text, Maybe [EffortLevel])])
  , rcMaxBudgetUsd     :: !(Maybe Pico)
  , rcAutoCompactLimit :: !(Maybe Int)
  }

runHach :: IO ()
runHach = do
  rawArgs <- getArgs
  dispatchSubcommand rawArgs
  opts <- parseCliOrExit rawArgs
  let intent = startupIntent opts
  handleLocalIntent intent
  cwd <- requireCurrentDirectory (if optPrint opts then failConfigurationFor opts . T.unpack else dieCommand)
  handleWorkspaceIntent cwd opts intent
  bs <- bootstrapSession opts intent cwd
  rc <- buildRuntimeContext opts intent bs
  dispatchRuntimeMode rc

dispatchSubcommand :: [String] -> IO ()
dispatchSubcommand ["update"] = runAuth updateHach TIO.putStrLn
dispatchSubcommand ("auth" : rest) = dispatchAuthSubcommand rest
dispatchSubcommand ("goal" : rest) = dispatchGoalSubcommand rest
dispatchSubcommand _ = pure ()

authUsageMessage :: T.Text
authUsageMessage =
  "Usage: hach auth login {openrouter|chatgpt|antigravity|xai}; hach auth logout {openrouter|chatgpt|antigravity|xai}; hach auth models {chatgpt|antigravity|xai}"

dispatchAuthSubcommand :: [String] -> IO ()
dispatchAuthSubcommand [action, provider] = case action of
  "login"  -> dispatchAuthLogin provider
  "logout" -> dispatchAuthLogout provider
  "models" -> dispatchAuthModels provider
  _        -> dieCommand authUsageMessage
dispatchAuthSubcommand _ = dieCommand authUsageMessage

dispatchAuthLogin :: String -> IO ()
dispatchAuthLogin "openrouter" =
  runAuth loginOpenRouter (const (putStrLn "Saved OpenRouter key for this user."))
dispatchAuthLogin "chatgpt" =
  runAuth chatGPTLogin (const (putStrLn "Connected. Run hach --provider chatgpt to start."))
dispatchAuthLogin provider = case authAgent provider of
  Just agent ->
    runAuth (externalAgentLogin agent)
      (const (putStrLn ("Connected. Run hach --provider " <> provider <> " to start.")))
  Nothing -> dieCommand authUsageMessage

dispatchAuthLogout :: String -> IO ()
dispatchAuthLogout provider = case parseLogoutProvider (T.pack provider) of
  Just selected -> runAuth (logoutProvider selected) (mapM_ TIO.putStrLn)
  Nothing -> dieCommand authUsageMessage

dispatchAuthModels :: String -> IO ()
dispatchAuthModels "chatgpt" = runAuth chatGPTModels (mapM_ TIO.putStrLn)
dispatchAuthModels provider = case authAgent provider of
  Just agent ->
    runAuth (requireCurrentDirectory dieCommand >>= externalAgentModels agent) (mapM_ TIO.putStrLn)
  Nothing -> dieCommand authUsageMessage

dispatchGoalSubcommand :: [String] -> IO ()
dispatchGoalSubcommand ["trust"] =
  runGoalTrust TrustWorkspace "Saved workspace approval for "
dispatchGoalSubcommand ["untrust"] =
  runGoalTrust UntrustWorkspace "Removed saved workspace approval for "
dispatchGoalSubcommand (action : _)
  | action `elem` ["trust", "untrust"] =
      dieCommand "Usage: hach goal {trust|untrust}"
dispatchGoalSubcommand _ = pure ()

parseCliOrExit :: [String] -> IO CliOptions
parseCliOrExit rawArgs = case parseCliArgs rawArgs of
  Left err -> do
    putStrLn ("Argument error: " <> err)
    putStrLn cliUsageHint
    exitFailure
  Right parsed -> pure parsed

handleLocalIntent :: StartupIntent -> IO ()
handleLocalIntent intent = do
  when (intent == IntentHeadless) $ mapM_ (`hSetEncoding` utf8) [stdout, stderr]
  case intent of
    IntentHelp -> putStr cliHelpText >> exitSuccess
    IntentVersion -> putStrLn ("hach " <> showVersion Paths.version) >> exitSuccess
    _ -> pure ()

-- Under '--print' even a configuration failure is the run's result, so it
-- honours '--output-format' like any other failed run.
failConfigurationFor :: CliOptions -> String -> IO a
failConfigurationFor CliOptions{..} err = do
  if optPrint
    then TIO.putStrLn (formatPrintResult optOutputFormat (AgentFailed (T.pack err)))
    else putStrLn err
  exitFailure

handleWorkspaceIntent :: FilePath -> CliOptions -> StartupIntent -> IO ()
handleWorkspaceIntent cwd opts = \case
  IntentExec cmd -> do
    _ <- validateWorkingDirs (dieCommand . T.pack) (resolveWorkingDirs (optAddDir opts) defaultSettings)
    workspace <- resolveStartupWorkspace cwd opts
    code <- runExecCommand workspace
      (Just (fromMaybe defaultExecTimeoutSeconds (optExecTimeout opts))) cmd stdout stderr
    exitWith code
  IntentInit -> runInitIntent cwd opts
  _ -> pure ()

runInitIntent :: FilePath -> CliOptions -> IO ()
runInitIntent cwd opts = do
  workspace <- resolveStartupWorkspace cwd opts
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

validateSettingsDirsFor :: CliOptions -> Settings -> IO [FilePath]
validateSettingsDirsFor opts settings =
  validateWorkingDirs (failConfigurationFor opts) (resolveWorkingDirs [] settings \\ optAddDir opts)

-- Preflight only when worktree creation would otherwise happen first.
preflightWorktreeSettings :: CliOptions -> FilePath -> IO (Maybe WorktreePreflight)
preflightWorktreeSettings opts cwd = case optWorktree opts of
  Nothing -> pure Nothing
  Just _ -> do
    (userSettings, workspaceSettings, layeredSettings) <- loadLayeredSettingsWithUser cwd
      >>= either (failConfigurationFor opts . renderEnvError . EnvSettingsInvalid) pure
    dirs <- validateSettingsDirsFor opts layeredSettings
    pure (Just (WorktreePreflight userSettings workspaceSettings layeredSettings dirs))

loadStartupSession :: CliOptions -> FilePath -> IO (SessionDestination, T.Text, Maybe (SessionInfo, [Message]))
loadStartupSession opts@CliOptions{..} workspace = do
  let sessionTarget = resolveSessionTarget optContinue optResume optSessionId
  (destination, mLoadedSession) <- resolveSessionLoad workspace sessionTarget >>= either (failConfigurationFor opts) pure
  activeSid <- maybe generateSessionId (pure . siId . fst) mLoadedSession
  when ((mLoadedSession >>= siProvider . fst) == Just "xai") $
    failConfigurationFor opts grokResumeError
  pure (destination, activeSid, mLoadedSession)

loadRestoredSessionGoal :: CliOptions -> SessionDestination -> T.Text -> Bool -> IO (Maybe T.Text)
loadRestoredSessionGoal opts destination activeSid hasLoadedSession =
  if hasLoadedSession
    then loadSessionGoal destination activeSid `catchIOError` \_ ->
      failConfigurationFor opts "Cannot restore the saved session goal."
    else pure Nothing

isExternalProviderName :: Maybe T.Text -> Bool
isExternalProviderName = maybe False (isJust . authAgent . T.unpack)

prepareOptionalHeadlessTurn
  :: CliOptions
  -> StartupIntent
  -> FilePath
  -> FilePath
  -> SessionDestination
  -> T.Text
  -> Maybe SessionInfo
  -> Maybe T.Text
  -> IO (Maybe HeadlessTurn)
prepareOptionalHeadlessTurn opts intent cwd workspace destination activeSid mPrevInfo restored =
  case intent of
    IntentHeadless -> do
      mapM_ (TIO.hPutStrLn stderr . ("Goal restored: " <>)) restored
      let cliOrLockedExternal =
            isExternalProviderName (mPrevInfo >>= siProvider) || isExternalProviderName (optProvider opts)
      Just <$> prepareHeadlessTurn (not cliOrLockedExternal) opts cwd workspace destination activeSid restored
    _ -> pure Nothing

bootstrapSession :: CliOptions -> StartupIntent -> FilePath -> IO SessionBootstrap
bootstrapSession opts intent cwd = do
  flagDirs <- validateWorkingDirs (failConfigurationFor opts) (resolveWorkingDirs (optAddDir opts) defaultSettings)
  mWorktreeConfig <- preflightWorktreeSettings opts cwd
  activeWorkspace <- resolveStartupWorkspace cwd opts
  (destination, activeSid, mLoadedSession) <- loadStartupSession opts activeWorkspace
  restored <- loadRestoredSessionGoal opts destination activeSid (isJust mLoadedSession)
  headlessTurn <- prepareOptionalHeadlessTurn opts intent cwd activeWorkspace destination activeSid (fst <$> mLoadedSession) restored
  pure SessionBootstrap
    { sbCwd = cwd
    , sbWorkspace = activeWorkspace
    , sbFlagDirs = flagDirs
    , sbWorktreeConfig = mWorktreeConfig
    , sbDestination = destination
    , sbSessionId = activeSid
    , sbLoadedSession = mLoadedSession
    , sbRestoredGoal = restored
    , sbHeadlessTurn = headlessTurn
    }

lockedProviderLabel :: T.Text -> String
lockedProviderLabel locked =
  if locked == "chatgpt" then "the ChatGPT plan" else "Antigravity"

resolveLockedModel :: Maybe T.Text -> T.Text -> T.Text
resolveLockedModel (Just requested) _ | not (T.null (T.strip requested)) = requested
resolveLockedModel _ fallback = fallback

resolveSessionInferenceFlags :: CliOptions -> Maybe SessionInfo -> IO InferenceFlags
resolveSessionInferenceFlags opts@CliOptions{..} mPrevInfo = case mPrevInfo of
  Just info | Just locked <- siProvider info, locked `elem` ["chatgpt", "antigravity"] -> do
    when (maybe False ((/= locked) . T.strip) optProvider) $
      failConfigurationFor opts ("This session uses " <> lockedProviderLabel locked <> ". Start a new session to use another provider.")
    pure (InferenceFlags (Just locked) optBaseUrl (Just (resolveLockedModel optModel (siModel info))))
  _ -> pure (InferenceFlags optProvider optBaseUrl optModel)

loadStartupEnvConfig
  :: CliOptions -> InferenceFlags -> Maybe WorktreePreflight
  -> IO (StartupConfig, StartupEnvSnapshot)
loadStartupEnvConfig opts flags mWorktreeConfig = do
  let preloaded = (\WorktreePreflight{..} -> (wpUserSettings, wpWorkspaceSettings, wpLayeredSettings)) <$> mWorktreeConfig
  envRes <- resolveEnvConfigSnapshot flags (Just ".env") preloaded
  either (failConfigurationFor opts . renderEnvError) pure envRes

runnerDisplayLabel :: ProviderCapabilities -> String
runnerDisplayLabel caps = case pcToolOwner caps of
  ExternalAgentTools agent -> T.unpack (externalAgentRunnerLabel agent)
  HachOwnedTools -> "Hach"

goalUnsupportedMessage :: ProviderCapabilities -> String
goalUnsupportedMessage caps = "/goal is not supported when " <> runnerDisplayLabel caps <> " runs tools."

validateExternalSessionMatch :: CliOptions -> ProviderCapabilities -> InferenceConnection -> Maybe SessionInfo -> IO ()
validateExternalSessionMatch opts caps conn mPrevInfo = case (mPrevInfo, pcToolOwner caps) of
  (Just _, ExternalAgentTools GrokAgent) -> failConfigurationFor opts grokResumeError
  (Just info, ExternalAgentTools agent)
    | Just prev <- siProvider info, prev /= interfaceName (icInterface conn) ->
        failConfigurationFor opts
          ("This session uses " <> T.unpack prev <> ". Start a new session to use " <> T.unpack (externalAgentName (externalAgentConfig agent)) <> ".")
  _ -> pure ()

validateHeadlessGoalCapability :: CliOptions -> ProviderCapabilities -> Maybe HeadlessTurn -> IO ()
validateHeadlessGoalCapability opts caps headlessTurn = case headlessTurn of
  Just (NewGoal _) | not (pcSupportsGoals caps) -> failConfigurationFor opts (goalUnsupportedMessage caps)
  Just (UserTurn _ (Just _)) | not (pcSupportsGoals caps) -> failConfigurationFor opts (goalUnsupportedMessage caps)
  _ -> pure ()

resolveStartupSettingDirs :: CliOptions -> Maybe WorktreePreflight -> Settings -> IO [FilePath]
resolveStartupSettingDirs opts mWorktreeConfig settings = case mWorktreeConfig of
  Nothing -> validateSettingsDirsFor opts settings
  Just wp -> pure (wpWorkingDirs wp)

data StartupModel = StartupModel
  { startupModelId       :: !T.Text
  , advertisedEfforts    :: !(Maybe [EffortLevel])
  , startupCatalogModels :: !(Maybe [ModelInfo])
  }

derivePlanModels :: InferenceInterface -> Maybe [ModelInfo] -> Maybe [(T.Text, Maybe [EffortLevel])]
derivePlanModels InterfaceChatGPT          = fmap (map (\m -> (miId m, miEfforts m)))
derivePlanModels InterfaceOpenRouter       = const Nothing
derivePlanModels InterfaceOpenAICompatible = const Nothing
derivePlanModels InterfaceOpenCodeGo       = const Nothing
derivePlanModels InterfaceAntigravity      = const Nothing
derivePlanModels InterfaceXAI              = const Nothing

verifyCatalogEndpoint :: CliOptions -> PrimaryTrust -> InferenceConnection -> IO ()
verifyCatalogEndpoint opts primaryTrust conn =
  when (icInterface conn == InterfaceOpenAICompatible && ptBaseUrlLayer primaryTrust == LayerWorkspace) $
    failConfigurationFor opts "Automatic model discovery requires a trusted endpoint. Set --base-url, OPENAI_BASE_URL in your shell, or llm_base_url in user settings."

resolveStartupModel :: CliOptions -> PrimaryTrust -> StartupConfig -> IO StartupModel
resolveStartupModel opts primaryTrust EnvConfig{..} = case icInterface envConnection of
  InterfaceChatGPT -> chatGPTModel
  InterfaceXAI -> externalModel
  InterfaceAntigravity -> externalModel
  InterfaceOpenAICompatible -> httpModel
  InterfaceOpenCodeGo -> httpModel
  InterfaceOpenRouter -> httpModel
  where
    externalModel = pure (StartupModel (fromMaybe "" envModel) Nothing Nothing)
    chatGPTModel = do
      available <- chatGPTModelOptions >>= checked
      selected <- case envModel of
        Nothing -> firstStartupModel opts available
        Just requested -> case lookup requested available of
          Just efforts -> pure (requested, efforts)
          Nothing -> failConfigurationFor opts "Model not available for this ChatGPT plan. Run hach auth models chatgpt."
      pure (StartupModel (fst selected) (snd selected) (Just (chatGPTCatalogInfos available)))
    httpModel = case envModel of
      Just model -> pure (StartupModel model Nothing Nothing)
      Nothing -> discoverStartupHttpModel opts primaryTrust envConnection
    checked :: Either T.Text a -> IO a
    checked = either (failConfigurationFor opts . T.unpack) pure

discoverStartupHttpModel :: CliOptions -> PrimaryTrust -> InferenceConnection -> IO StartupModel
discoverStartupHttpModel opts primaryTrust conn = do
  verifyCatalogEndpoint opts primaryTrust conn
  manager <- trySync newInferenceManager >>= either (const (failConfigurationFor opts (T.unpack httpClientInitializationError))) pure
  if icInterface conn == InterfaceOpenCodeGo
    then do
      (freeModel, entries) <- discoverOpenCodeGoCatalog manager conn >>= checked
      let model = freeGoModelId freeModel
          mInfo = find ((== model) . miId) entries
      when (model /= openCodeGoPreferredModel) $
        TIO.hPutStrLn stderr ("OpenCode Go selected another free model: " <> model)
      pure (StartupModel model (mInfo >>= miEfforts) (Just entries))
    else do
      mEntries <- fetchHttpModels manager conn >>= checked
      entry <- firstStartupModel opts (fromMaybe [] mEntries)
      pure (StartupModel (miId entry) (miEfforts entry) mEntries)
  where
    checked :: Either T.Text a -> IO a
    checked = either (failConfigurationFor opts . T.unpack) pure

firstStartupModel :: CliOptions -> [a] -> IO a
firstStartupModel _ (first : _) = pure first
firstStartupModel opts [] = failConfigurationFor opts
  "No usable model in the provider catalog. Check provider access or specify --model."

resolveStartupEffort :: CliOptions -> InferenceInterface -> Settings -> IO (Maybe EffortLevel)
resolveStartupEffort opts iface settings = case optEffort opts of
  Just override -> pure override
  Nothing -> either (failConfigurationFor opts . ("Configuration error: " <>)) pure (resolveEffortLevel iface settings)

ensureTuiTerminals :: IO ()
ensureTuiTerminals =
  forM_ [(stdin, "stdin"), (stdout, "stdout")] $ \(handle, stream) -> do
    terminal <- hIsTerminalDevice handle
    unless terminal $
      dieCommand ("The Hach TUI requires a terminal on " <> stream <> ". Run in a terminal or use --no-tui.")

resolvePreDiscoveryCritic
  :: CliOptions
  -> PrimaryTrust
  -> StartupEnvSnapshot
  -> ProviderCapabilities
  -> StartupConfig
  -> Maybe EffortLevel
  -> IO (Maybe CriticResolvedStartup)
resolvePreDiscoveryCritic opts primaryTrust snapshot caps EnvConfig{..} configuredEffort
  | pcToolOwner caps /= HachOwnedTools || fromMaybe Slimline (optToolProfile opts) /= StandardTools = pure Nothing
  | otherwise = do
      resolved <- resolveStartupCriticWithTrust primaryTrust (optCritic opts) (icInterface envConnection) envModel configuredEffort snapshot
      either (failConfigurationFor opts . renderEnvError) (pure . Just) resolved

finalizeStartupCriticPlan
  :: CliOptions
  -> EnvConfig T.Text
  -> Maybe EffortLevel
  -> Maybe EffortLevel
  -> ModelCatalog
  -> Maybe [(T.Text, Maybe [EffortLevel])]
  -> Maybe CriticResolvedStartup
  -> IO (CriticPlan, ModelCatalog)
finalizeStartupCriticPlan _ _ _ _ primaryCatalog _ Nothing =
  pure (CriticInheritPrimary Nothing Nothing, primaryCatalog)
finalizeStartupCriticPlan opts EnvConfig{..} configuredEffort primaryEffort primaryCatalog mPlanCatalog (Just resolved0) =
  case bindPrimaryStartupCritic (icInterface envConnection) envModel configuredEffort resolved0 of
    BoundCriticPlan plan ->
      validateStartupCriticPlan opts envConnection envModel primaryEffort primaryCatalog mPlanCatalog plan
    BoundCriticNeedsCatalog prov conn targetEffort effortSource ->
      discoverCriticCatalogPlan opts prov conn targetEffort effortSource primaryCatalog

validateStartupCriticPlan
  :: CliOptions
  -> InferenceConnection
  -> T.Text
  -> Maybe EffortLevel
  -> ModelCatalog
  -> Maybe [(T.Text, Maybe [EffortLevel])]
  -> CriticPlan
  -> IO (CriticPlan, ModelCatalog)
validateStartupCriticPlan opts primaryConn primaryModel primaryEffort primaryCatalog mPlanCatalog = \case
  CriticExplicitTarget conn model targetEffort effortSource mContext ->
    validateExplicitStartupCritic opts primaryCatalog mPlanCatalog effortSource conn model targetEffort mContext
  CriticInheritPrimary mModel mEffortOverride ->
    let effortSource = maybe EffortDefaulted (const EffortExplicit) mEffortOverride
    in validateInheritedStartupCritic opts primaryConn primaryModel primaryEffort primaryCatalog mPlanCatalog effortSource mModel mEffortOverride

maybeProbeHttpCriticCatalog
  :: CliOptions -> InferenceConnection -> ModelCatalog -> IO ModelCatalog
maybeProbeHttpCriticCatalog opts conn catalog
  | icInterface conn `notElem` [InterfaceOpenRouter, InterfaceOpenAICompatible, InterfaceOpenCodeGo] = pure catalog
  | endpointCatalogLoaded conn catalog = pure catalog
  | otherwise = do
      manager <- trySync newInferenceManager >>= either (const (failConfigurationFor opts (T.unpack httpClientInitializationError))) pure
      fetchHttpModelsCatalog manager conn >>= \case
        CatalogFetched entries ->
          pure (replaceEndpointCatalog (icInterface conn) (icEndpoint conn) entries catalog)
        CatalogAuthRejected err ->
          failConfigurationFor opts (T.unpack err)
        CatalogUnavailable ->
          pure catalog

validateExplicitStartupCritic
  :: CliOptions
  -> ModelCatalog
  -> Maybe [(T.Text, Maybe [EffortLevel])]
  -> CriticEffortSource
  -> InferenceConnection
  -> T.Text
  -> Maybe EffortLevel
  -> Maybe Int
  -> IO (CriticPlan, ModelCatalog)
validateExplicitStartupCritic opts primaryCatalog mPlanCatalog effortSource conn model targetEffort mContext
  | icInterface conn == InterfaceChatGPT = do
      (advertised, available) <- lookupChatGPTCriticModel opts mPlanCatalog model
      verifyStartupCriticEffort opts model effortSource targetEffort advertised
      let nextCatalog = replaceEndpointCatalog (icInterface conn) (icEndpoint conn) (chatGPTCatalogInfos available) primaryCatalog
      pure (CriticExplicitTarget conn model targetEffort effortSource mContext, nextCatalog)
  | otherwise = do
      catalog' <- maybeProbeHttpCriticCatalog opts conn primaryCatalog
      let mInfo = lookupModelCatalog conn model catalog'
      verifyStartupCriticEffort opts model effortSource targetEffort (mInfo >>= miEfforts)
      pure (CriticExplicitTarget conn model targetEffort effortSource ((mInfo >>= miContext) <|> mContext), catalog')

validateInheritedStartupCritic
  :: CliOptions
  -> InferenceConnection
  -> T.Text
  -> Maybe EffortLevel
  -> ModelCatalog
  -> Maybe [(T.Text, Maybe [EffortLevel])]
  -> CriticEffortSource
  -> Maybe T.Text
  -> Maybe (Maybe EffortLevel)
  -> IO (CriticPlan, ModelCatalog)
validateInheritedStartupCritic opts primaryConn primaryModel primaryEffort primaryCatalog mPlanCatalog effortSource mModel mEffortOverride = do
  let effectiveModel = fromMaybe primaryModel mModel
      effectiveEffort = fromMaybe primaryEffort mEffortOverride
      shouldProbe = isJust mModel || isJust mEffortOverride
  (advertised, updatedCatalog) <- case icInterface primaryConn of
    InterfaceChatGPT -> do
      (effs, available) <- lookupChatGPTCriticModel opts mPlanCatalog effectiveModel
      pure (effs, replaceEndpointCatalog (icInterface primaryConn) (icEndpoint primaryConn) (chatGPTCatalogInfos available) primaryCatalog)
    InterfaceOpenRouter -> probeInheritedCatalog opts primaryConn effectiveModel shouldProbe primaryCatalog
    InterfaceOpenAICompatible -> probeInheritedCatalog opts primaryConn effectiveModel shouldProbe primaryCatalog
    InterfaceOpenCodeGo -> probeInheritedCatalog opts primaryConn effectiveModel shouldProbe primaryCatalog
    InterfaceAntigravity -> pure (Nothing, primaryCatalog)
    InterfaceXAI -> pure (Nothing, primaryCatalog)
  verifyStartupCriticEffort opts effectiveModel effortSource effectiveEffort advertised
  pure (CriticInheritPrimary mModel mEffortOverride, updatedCatalog)

probeInheritedCatalog
  :: CliOptions -> InferenceConnection -> T.Text -> Bool -> ModelCatalog -> IO (Maybe [EffortLevel], ModelCatalog)
probeInheritedCatalog opts primaryConn effectiveModel shouldProbe primaryCatalog
  | not shouldProbe = pure (lookupModelCatalog primaryConn effectiveModel primaryCatalog >>= miEfforts, primaryCatalog)
  | otherwise = do
      catalog' <- maybeProbeHttpCriticCatalog opts primaryConn primaryCatalog
      pure (lookupModelCatalog primaryConn effectiveModel catalog' >>= miEfforts, catalog')

chatGPTCatalogInfos :: [(T.Text, Maybe [EffortLevel])] -> [ModelInfo]
chatGPTCatalogInfos available =
  dedupModelInfos [ModelInfo mid Nothing Nothing effs | (mid, effs) <- available]

verifyStartupCriticEffort
  :: CliOptions -> T.Text -> CriticEffortSource -> Maybe EffortLevel -> Maybe [EffortLevel] -> IO ()
verifyStartupCriticEffort opts model effortSource targetEffort advertised =
  void (either (failConfigurationFor opts . T.unpack) pure (resolveCriticCatalogEffort model effortSource targetEffort advertised))

lookupChatGPTCriticModel
  :: CliOptions
  -> Maybe [(T.Text, Maybe [EffortLevel])]
  -> T.Text
  -> IO (Maybe [EffortLevel], [(T.Text, Maybe [EffortLevel])])
lookupChatGPTCriticModel opts mPlanCatalog model = do
  available <- maybe (chatGPTModelOptions >>= either (failConfigurationFor opts . T.unpack) pure) pure mPlanCatalog
  case lookup model available of
    Just efforts -> pure (efforts, available)
    Nothing -> failConfigurationFor opts "Critic model not available for this ChatGPT plan. Run hach auth models chatgpt."

discoverCriticCatalogPlan
  :: CliOptions
  -> CriticProvider
  -> InferenceConnection
  -> Maybe EffortLevel
  -> CriticEffortSource
  -> ModelCatalog
  -> IO (CriticPlan, ModelCatalog)
discoverCriticCatalogPlan opts prov conn effort effortSource primaryCatalog = case prov of
  CriticChatGPT -> do
    available <- chatGPTModelOptions >>= checked
    (model, efforts) <- firstStartupModel opts available
    verifyStartupCriticEffort opts model effortSource effort efforts
    let nextCatalog = replaceEndpointCatalog (icInterface conn) (icEndpoint conn) (chatGPTCatalogInfos available) primaryCatalog
    pure (CriticExplicitTarget conn model effort effortSource Nothing, nextCatalog)
  CriticOpenCodeGo -> do
    manager <- trySync newInferenceManager >>= either (const (failConfigurationFor opts (T.unpack httpClientInitializationError))) pure
    (freeModel, entries) <- discoverOpenCodeGoCatalog manager conn >>= checked
    let model = freeGoModelId freeModel
        mInfo = find ((== model) . miId) entries
    verifyStartupCriticEffort opts model effortSource effort (mInfo >>= miEfforts)
    let nextCatalog = replaceEndpointCatalog (icInterface conn) (icEndpoint conn) entries primaryCatalog
    pure (CriticExplicitTarget conn model effort effortSource (mInfo >>= miContext), nextCatalog)
  CriticOpenRouter -> discoverHttpCriticPlan opts conn effort effortSource primaryCatalog
  CriticOpenAICompatible -> discoverHttpCriticPlan opts conn effort effortSource primaryCatalog
  where
    checked :: Either T.Text a -> IO a
    checked = either (failConfigurationFor opts . T.unpack) pure

discoverHttpCriticPlan
  :: CliOptions
  -> InferenceConnection
  -> Maybe EffortLevel
  -> CriticEffortSource
  -> ModelCatalog
  -> IO (CriticPlan, ModelCatalog)
discoverHttpCriticPlan opts conn effort effortSource primaryCatalog = do
  manager <- trySync newInferenceManager >>= either (const (failConfigurationFor opts (T.unpack httpClientInitializationError))) pure
  entries <- fromMaybe [] <$> (fetchHttpModels manager conn >>= either (failConfigurationFor opts . T.unpack) pure)
  entry <- firstStartupModel opts entries
  verifyStartupCriticEffort opts (miId entry) effortSource effort (miEfforts entry)
  let nextCatalog = replaceEndpointCatalog (icInterface conn) (icEndpoint conn) entries primaryCatalog
  pure (CriticExplicitTarget conn (miId entry) effort effortSource (miContext entry), nextCatalog)

initializeStartupIOEnv
  :: CliOptions
  -> SessionBootstrap
  -> EnvConfig T.Text
  -> IOEnvPermissions
  -> [FilePath]
  -> (Maybe EffortLevel, Maybe EffortLevel)
  -> ModelCatalog
  -> CriticPlan
  -> IO IOEnv
initializeStartupIOEnv opts@CliOptions{..} SessionBootstrap{..} EnvConfig{..} perms workingDirs (effort, implicitEffort) modelCatalog criticPlan = do
  ioEnvResult <- trySync (newIOEnvWithPermissions perms envConnection envModel sbCwd (headlessVerbose opts))
  ioEnv0 <- either (const (failConfigurationFor opts (T.unpack httpClientInitializationError))) pure ioEnvResult
  mTelemetrySink <- mapM newUsageTelemetrySink (resolveUsageLog optUsageLog envSettings)
  writeIORef (ioModelCatalogRef ioEnv0) modelCatalog
  let ioEnv = ioEnv0
        { ioSessionId = sbSessionId
        , ioEffortLevel = effort
        , ioImplicitEffort = implicitEffort
        , ioCriticPlan = criticPlan
        , ioWorkingDirs = workingDirs
        , ioToolProfile = fromMaybe Slimline optToolProfile
        , ioUsageTelemetry = mTelemetrySink
        }
  when (isJust optWorktree) $ interpEnterWorktree (ioAlgebra ioEnv) sbWorkspace
  _ <- runIO ioEnv (sessionStartHook sbSessionId (isJust sbLoadedSession))
  pure ioEnv

resolvePrimaryEffortState
  :: CliOptions -> Settings -> Maybe [EffortLevel] -> Maybe EffortLevel
  -> (Maybe EffortLevel, Maybe EffortLevel)
resolvePrimaryEffortState opts settings advertisedEfforts configuredEffort
  | clamped   = (Nothing, configuredEffort)
  | otherwise = (configuredEffort, Nothing)
  where
    clamped = maybe False (EffortMedium `notElem`) advertisedEfforts
      && optEffort opts == Nothing && setEffortLevel settings == Nothing

buildRuntimeContext :: CliOptions -> StartupIntent -> SessionBootstrap -> IO RuntimeContext
buildRuntimeContext opts@CliOptions{..} intent bs@SessionBootstrap{..} = do
  let mPrevInfo = fst <$> sbLoadedSession
  flags <- resolveSessionInferenceFlags opts mPrevInfo
  (startup@EnvConfig{..}, envSnapshot) <- loadStartupEnvConfig opts flags sbWorktreeConfig
  let caps = providerCapabilities (icInterface envConnection)
  validateExternalSessionMatch opts caps envConnection mPrevInfo
  either (failConfigurationFor opts) pure (validateProviderOptions caps opts envSettings)
  validateHeadlessGoalCapability opts caps sbHeadlessTurn
  settingDirs <- resolveStartupSettingDirs opts sbWorktreeConfig envSettings
  configuredEffort <- resolveStartupEffort opts (icInterface envConnection) envSettings
  when (intent == IntentTui) ensureTuiTerminals
  let primaryTrust = snapshotPrimaryTrust flags (icInterface envConnection) envSnapshot
  mInitialCritic <- resolvePreDiscoveryCritic opts primaryTrust envSnapshot caps startup configuredEffort
  StartupModel{..} <- resolveStartupModel opts primaryTrust startup
  let envCfg = startup { envModel = startupModelId }
      effortState@(effort, _) = resolvePrimaryEffortState opts envSettings advertisedEfforts configuredEffort
      perms = defaultIOEnvPermissions
        { iopInitialMode = resolvePermissionMode optPermissionMode optDangerouslySkipPerms envSettings
        , iopRules       = setPermissionRules envSettings
        , iopHooks       = setHooks envSettings
        }
      primaryCatalog = maybe mempty (catalogEntriesFor envConnection) startupCatalogModels
      mPlanModels = derivePlanModels (icInterface envConnection) startupCatalogModels
  (criticPlan, modelCatalog) <- finalizeStartupCriticPlan opts envCfg configuredEffort effort primaryCatalog mPlanModels mInitialCritic
  ioEnv <- initializeStartupIOEnv opts bs envCfg perms (sbFlagDirs <> settingDirs) effortState modelCatalog criticPlan
  pure RuntimeContext
    { rcOptions = opts
    , rcBootstrap = bs
    , rcEnvConfig = envCfg
    , rcCapabilities = caps
    , rcPermissions = perms
    , rcIOEnv = ioEnv
    , rcPlanModels = mPlanModels
    , rcMaxBudgetUsd = resolveMaxBudgetUsd optMaxBudgetUsd envSettings
    , rcAutoCompactLimit = resolveAutoCompactLimit optAutoCompactLimit envSettings
    }

dispatchRuntimeMode :: RuntimeContext -> IO ()
dispatchRuntimeMode rc = case pcToolOwner (rcCapabilities rc) of
  ExternalAgentTools agent -> runExternalAgentMode rc agent
  HachOwnedTools -> runHachOwnedMode rc

launchTui :: Maybe AntigravityLaunch -> RuntimeContext -> IOEnv -> Maybe (SessionInfo, [Message]) -> IO ()
launchTui mLaunch RuntimeContext{..} ioEnv loadedSession =
  runTui
    mLaunch
    modelPolicy
    (optMouse rcOptions)
    ioEnv
    rcPlanModels
    (optPrompt rcOptions)
    (optMaxTurns rcOptions)
    rcMaxBudgetUsd
    rcAutoCompactLimit
    (optAppendSystemPrompt rcOptions)
    (setTheme (envSettings rcEnvConfig))
    (sbDestination rcBootstrap)
    (sbSessionId rcBootstrap)
    loadedSession
    (sbRestoredGoal rcBootstrap)
  where
    modelPolicy targetCaps =
      validateProviderOptions targetCaps rcOptions { optBaseUrl = Nothing }
        (envSettings rcEnvConfig) { setEffortLevel = Nothing }

rejectEmptyUserTurn :: CliOptions -> Maybe HeadlessTurn -> IO ()
rejectEmptyUserTurn opts = \case
  Just (UserTurn input _) | T.null input -> failConfigurationFor opts "Empty task prompt provided. Exiting."
  _ -> pure ()

loadExternalAcpRoute :: CliOptions -> SessionBootstrap -> IO (Maybe (T.Text, Bool))
loadExternalAcpRoute opts SessionBootstrap{..} = case sbLoadedSession of
  Nothing -> pure Nothing
  Just _ -> do
    saved <- loadSessionAcpRoute sbDestination sbSessionId
    maybe (failConfigurationFor opts "Cannot resume this session with Antigravity: no saved ACP session ID was found.")
      (pure . Just)
      saved

markLoadedExternalSession :: Maybe (T.Text, Bool) -> Maybe (SessionInfo, [Message]) -> Maybe (SessionInfo, [Message])
markLoadedExternalSession (Just (_, False)) = fmap (fmap (map markAcpMessage))
markLoadedExternalSession _ = id

nonBlankModelRequest :: T.Text -> Maybe T.Text
nonBlankModelRequest model =
  if T.null (T.strip model) then Nothing else Just model

runExternalAgentMode :: RuntimeContext -> ExternalAgent -> IO ()
runExternalAgentMode rc@RuntimeContext{..} agent = do
  rejectEmptyUserTurn rcOptions (sbHeadlessTurn rcBootstrap)
  mAcpRoute <- loadExternalAcpRoute rcOptions rcBootstrap
  let loadedExternal = markLoadedExternalSession mAcpRoute (sbLoadedSession rcBootstrap)
      mRequestedModel = nonBlankModelRequest (envModel rcEnvConfig)
  launch <- startExternalRuntime agent (sbWorkspace rcBootstrap) (fst <$> mAcpRoute) mRequestedModel
    >>= either (failConfigurationFor rcOptions . T.unpack) pure
  let ioEnv' = rcIOEnv { ioModel = alModel launch }
  case sbHeadlessTurn rcBootstrap of
    Nothing -> launchTui (Just launch) rc ioEnv' loadedExternal
    Just turn -> runExternalHeadlessTurn rc agent launch ioEnv' loadedExternal turn

emitExternalTurnEvent :: CliOptions -> AgentEvent -> IO ()
emitExternalTurnEvent opts ev = do
  renderEventIO (headlessVerbose opts) ev
  case ev of
    EvPartialResponse _ | headlessVerbose opts -> hFlush stdout
    _ -> pure ()

saveExternalTurnSession
  :: RuntimeContext
  -> ExternalAgent
  -> IOEnv
  -> Maybe (SessionInfo, [Message])
  -> AntigravityTurnResult
  -> IO [Message]
saveExternalTurnSession RuntimeContext{..} agent ioEnv' loadedExternal turnRes = do
  let SessionBootstrap{..} = rcBootstrap
      priorHistory = maybe [] (cleanHistoryForSession . snd) loadedExternal
      fullHistory = priorHistory ++ map markAcpMessage (atrMessages turnRes)
  saved <- saveRunSession sbDestination sbSessionId (envConnection rcEnvConfig) (ioModel ioEnv')
    (fst <$> sbLoadedSession) 0 (sbLoadedSession >>= siDisplayedUsage . fst) fullHistory
  when (agent == AntigravityAgent && saved) $
    saveSessionAcpId sbDestination sbSessionId (atrSessionId turnRes)
      `catchIOError` \err -> hPutStrLn stderr ("ACP session sidecar save error: " <> show err)
  pure fullHistory

renderHeadlessResult :: CliOptions -> String -> [Message] -> AgentResult -> IO ()
renderHeadlessResult opts successBanner history result =
  if optPrint opts
    then TIO.putStrLn (formatPrintResult (optOutputFormat opts) result)
    else reportHeadlessOutcome successBanner history (runOutcome result Nothing)

runExternalHeadlessTurn
  :: RuntimeContext
  -> ExternalAgent
  -> AntigravityLaunch
  -> IOEnv
  -> Maybe (SessionInfo, [Message])
  -> HeadlessTurn
  -> IO ()
runExternalHeadlessTurn rc@RuntimeContext{..} agent launch ioEnv' loadedExternal turn =
  flip finally (stopAntigravityRuntime (alRuntime launch)) $ do
    let runnerLabel = runnerDisplayLabel rcCapabilities
    currentWorkspace <- currentIOWorkspace ioEnv'
    when (headlessEmitsBanners rcOptions) $
      printHeadlessBanner currentWorkspace
        [ "Provider:    " <> T.unpack (interfaceLabel (icInterface (envConnection rcEnvConfig)))
        , "Tool runner: " <> runnerLabel
        ]
        (ioModel ioEnv') (iopInitialMode rcPermissions)
    rawPrompt <- case turn of
      NewGoal _ -> failConfigurationFor rcOptions (goalUnsupportedMessage rcCapabilities)
      UserTurn input _ ->
        expandSlashInvokedPrompt (ioSkillCommandPolicy ioEnv') currentWorkspace input
    unless (optPrint rcOptions) $
      putStrLn ("\nStarting " <> runnerLabel <> " turn for task: " <> T.unpack rawPrompt)
    turnRes <- runAntigravityTurn (alRuntime launch) ioEnv' (emitExternalTurnEvent rcOptions) rawPrompt
    fullHistory <- saveExternalTurnSession rc agent ioEnv' loadedExternal turnRes
    renderHeadlessResult rcOptions "Task successfully completed!" fullHistory (atrResult turnRes)
    exitOnHeadlessFailure (atrResult turnRes)

runHachOwnedMode :: RuntimeContext -> IO ()
runHachOwnedMode rc@RuntimeContext{..} = case sbHeadlessTurn rcBootstrap of
  Nothing -> launchTui Nothing rc rcIOEnv (sbLoadedSession rcBootstrap)
  Just turn -> runHachHeadlessTurn rc turn

resolveHachTurnPrompt :: IOEnv -> HeadlessTurn -> IO T.Text
resolveHachTurnPrompt _ (NewGoal condition) = pure (goalKickoff condition)
resolveHachTurnPrompt env (UserTurn input _) = do
  workspace <- currentIOWorkspace env
  expandSlashInvokedPrompt (ioSkillCommandPolicy env) workspace input

selectHeadlessGoalRun
  :: AgentConfig
  -> [ToolDef]
  -> HeadlessTurn
  -> Maybe (Int -> [Message] -> AgentProgram (AgentResult, [Message], GoalState, Double))
selectHeadlessGoalRun agentConfig tools (NewGoal condition) =
  Just (goalLoop agentConfig tools condition)
selectHeadlessGoalRun agentConfig tools (UserTurn _ condition) =
  goalLoopFrom agentConfig tools . initialGoalState <$> condition

newGoalCondition :: HeadlessTurn -> Maybe T.Text
newGoalCondition (NewGoal condition) = Just condition
newGoalCondition (UserTurn _ _)      = Nothing

runHachHeadlessTurn :: RuntimeContext -> HeadlessTurn -> IO ()
runHachHeadlessTurn rc@RuntimeContext{..} turn = do
  let EnvConfig{..} = rcEnvConfig
      toolProfile = fromMaybe Slimline (optToolProfile rcOptions)
  currentWorkspace <- currentIOWorkspace rcIOEnv
  when (headlessEmitsBanners rcOptions) $
    printHeadlessBanner currentWorkspace
      [ "Provider:  " <> T.unpack (interfaceName (icInterface envConnection))
          <> " (" <> T.unpack (icEndpoint envConnection) <> ")"
      ]
      envModel (iopInitialMode rcPermissions)
  rejectEmptyUserTurn rcOptions (Just turn)
  prompt <- resolveHachTurnPrompt rcIOEnv turn
  (sysPrompt, _) <- loadProfilePrompt toolProfile currentWorkspace (optAppendSystemPrompt rcOptions)
  let tools = toolsForProfile toolProfile
      agentConfig = AgentConfig envModel (Just sysPrompt) (optMaxTurns rcOptions) rcMaxBudgetUsd rcAutoCompactLimit
      initialHistory = buildSessionHistory sysPrompt (snd <$> sbLoadedSession rcBootstrap) prompt
  case selectHeadlessGoalRun agentConfig tools turn of
    Just run -> runHeadlessGoalTurn rc (newGoalCondition turn) initialHistory run
    Nothing -> runHeadlessStandardTurn rc agentConfig tools prompt initialHistory

runGoalCheckpointIO :: CliOptions -> IO a -> IO a
runGoalCheckpointIO opts action =
  action `catchIOError` \err ->
    failConfigurationFor opts ("Goal checkpoint failed: " <> show err)

saveHeadlessGoalCheckpoint :: RuntimeContext -> SessionTokenUsage -> Double -> [Message] -> IO ()
saveHeadlessGoalCheckpoint RuntimeContext{..} usage spent history =
  let SessionBootstrap{..} = rcBootstrap
      EnvConfig{..} = rcEnvConfig
  in runGoalCheckpointIO rcOptions $ void $
       checkpointRunSession sbDestination sbSessionId envConnection envModel
         (fst <$> sbLoadedSession) spent (Just usage) history

saveHeadlessGoalCondition :: RuntimeContext -> Maybe T.Text -> IO ()
saveHeadlessGoalCondition RuntimeContext{..} condition =
  runGoalCheckpointIO rcOptions $
    saveSessionGoal (sbDestination rcBootstrap) (sbSessionId rcBootstrap) condition

headlessUsageAlgebra :: IOEnv -> IORef SessionTokenUsage -> AgentAlgebra IO
headlessUsageAlgebra env usageRef =
  let algebra = ioAlgebra env
  in algebra { interpLog = \event -> do
       modifyIORef' usageRef (fst . recordSessionUsage event)
       interpLog algebra event }

goalCheckpointLogger :: RuntimeContext -> Maybe T.Text -> IORef Bool -> IORef SessionTokenUsage -> AgentAlgebra IO -> AgentEvent -> IO ()
goalCheckpointLogger rc mNewGoal checkpointed usageRef algebra = \case
  ev@(EvPromptAdmitted _) -> do
    forM_ mNewGoal (saveHeadlessGoalCondition rc . Just)
    interpLog algebra ev
  EvGoalCheckpoint goal history spent -> do
    writeIORef checkpointed True
    usage <- readIORef usageRef
    saveHeadlessGoalCheckpoint rc usage spent history
    saveHeadlessGoalCondition rc (if gsStatus goal == GoalActive then Just (gsCondition goal) else Nothing)
  ev -> interpLog algebra ev

renderHeadlessGoalResult :: CliOptions -> GoalState -> [Message] -> AgentResult -> IO ()
renderHeadlessGoalResult opts goalState finalHistory result =
  if optPrint opts
    then TIO.putStrLn (formatPrintGoalResult (optOutputFormat opts) goalState result)
    else do
      reportHeadlessOutcome "Task completed." finalHistory (runOutcome result (Just goalState))
      printGoalSummary goalState

runHeadlessGoalTurn
  :: RuntimeContext
  -> Maybe T.Text
  -> [Message]
  -> (Int -> [Message] -> AgentProgram (AgentResult, [Message], GoalState, Double))
  -> IO ()
runHeadlessGoalTurn rc@RuntimeContext{..} mNewGoal initialHistory run = do
  cap <- goalBlockCap
  checkpointed <- newIORef False
  usageRef <- newIORef (restoredSessionUsage (fst <$> sbLoadedSession rcBootstrap))
  let algebra = headlessUsageAlgebra rcIOEnv usageRef
  (result, finalHistory, goalState, spentUsd) <-
    foldAgentProgram algebra { interpLog = goalCheckpointLogger rc mNewGoal checkpointed usageRef algebra } (run cap initialHistory)
  wasCheckpointed <- readIORef checkpointed
  usage <- readIORef usageRef
  when (wasCheckpointed && gsStatus goalState == GoalActive) (saveHeadlessGoalCheckpoint rc usage spentUsd finalHistory)
  renderHeadlessGoalResult rcOptions goalState finalHistory result
  exitOnHeadlessFailureWith (Just goalState) result

runHeadlessStandardTurn :: RuntimeContext -> AgentConfig -> [ToolDef] -> T.Text -> [Message] -> IO ()
runHeadlessStandardTurn RuntimeContext{..} agentConfig tools prompt initialHistory = do
  let SessionBootstrap{..} = rcBootstrap
      EnvConfig{..} = rcEnvConfig
  unless (optPrint rcOptions) $
    putStrLn ("\nStarting agent loop for task: " <> T.unpack prompt)
  usageRef <- newIORef (restoredSessionUsage (fst <$> sbLoadedSession))
  (result, finalHistory, spentUsd) <-
    foldAgentProgram (headlessUsageAlgebra rcIOEnv usageRef) (agentLoop agentConfig tools initialHistory)
  usage <- readIORef usageRef
  _ <- saveRunSession sbDestination sbSessionId envConnection envModel
    (fst <$> sbLoadedSession) spentUsd (Just usage) finalHistory
  renderHeadlessResult rcOptions "Task successfully completed!" finalHistory result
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

acquireHeadlessInput :: CliOptions -> IO T.Text
acquireHeadlessInput CliOptions{..} = case optPrompt of
  Just p -> pure p
  Nothing -> do
    unless optPrint (putStrLn "Enter your task/request:")
    result <- tryJust (\err -> if isEOFError err then Just () else Nothing) TIO.getLine
    pure (fromRight T.empty result)

reportHeadlessSessionCommand :: CliOptions -> AgentResult -> IO a
reportHeadlessSessionCommand CliOptions{..} result = do
  TIO.putStrLn (formatPrintResult (if optPrint then optOutputFormat else OutputText) result)
  case result of
    AgentFailed _ -> exitFailure
    _ -> exitSuccess

enforceGoalGates :: CliOptions -> FilePath -> FilePath -> IO ()
enforceGoalGates opts startup workspace = do
  checkGate workspace
  when (startup /= workspace) (checkGate startup)
  where
    checkGate root = goalUnavailable root >>= mapM_ (reportHeadlessSessionCommand opts . AgentFailed)

-- Status and clear are session commands, not inference requests. They also
-- work without a configured model or credential.
prepareHeadlessTurn :: Bool -> CliOptions -> FilePath -> FilePath -> SessionDestination -> T.Text -> Maybe T.Text -> IO HeadlessTurn
prepareHeadlessTurn goalsAllowed opts startup workspace destination sid restored = do
  input <- acquireHeadlessInput opts
  case parseGoalCommand input of
    Just cmd -> handleHeadlessGoalCommand goalsAllowed opts startup workspace destination sid restored cmd
    Nothing -> do
      when (isJust restored && goalsAllowed) (enforceGoalGates opts startup workspace)
      pure (UserTurn (T.strip input) restored)

handleHeadlessGoalCommand :: Bool -> CliOptions -> FilePath -> FilePath -> SessionDestination -> T.Text -> Maybe T.Text -> GoalCommand -> IO HeadlessTurn
handleHeadlessGoalCommand goalsAllowed opts startup workspace destination sid restored = \case
  GoalStatusQuery ->
    reportHeadlessSessionCommand opts (AgentCompleted (goalStatusText (initialGoalState <$> restored)))
  ClearGoal -> do
    saveSessionGoal destination sid Nothing
    reportHeadlessSessionCommand opts (AgentCompleted (maybe "No goal set" ("Goal cleared: " <>) restored))
  InvalidGoal err ->
    reportHeadlessSessionCommand opts (AgentFailed err)
  SetGoal condition -> do
    when goalsAllowed (enforceGoalGates opts startup workspace)
    pure (NewGoal condition)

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
