{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.TUI.App
  ( runTui
  , buildTuiSystemPrompt
  , vtyToUserKey
  , brickToUserKey
  , dialogueToMessages
  , transcriptToMessages
  , transcriptItemsToMessages
  , messagesToTranscriptItems
  , cancelledToolCallPlaceholder
  , runAgentWorker
  , tuiAlgebra
  , emitRunEnd
  , shouldAutoScroll
  , isTranscriptAppendingEvent
  , runGoalWorker
  , runGoalWorkerWithHistory
  , runLiveGoal
  , goalAgentConfig
  , runEnvForModel
  , initialTuiLaunch
  , reloadSkills
  , PermissionGate
  , newPermissionGate
  , resolveAskWithGate
  , respondPermission
  , cancelPermissionAsk
  , awaitPermissionAsk
  ) where

import Hach.Antigravity.Runner
  ( AntigravityLaunch(..)
  , AntigravityRuntime
  , AntigravityTurnResult(..)
  , currentExternalModelCatalog
  , externalAgentModels
  , externalRuntimeHealthy
  , currentAntigravitySessionId
  , rotateAntigravitySession
  , runAntigravityTurnWithContext
  , startExternalRuntime
  , stopAntigravityRuntime
  , setAntigravityModel
  )
import Hach.Clipboard (copyToClipboard)
import Hach.Core
import Hach.CLI (renderRunOutcome)
import Hach.ChatGPT.Auth (chatGPTModelOptions)
import Hach.Env (EnvConfig(..), loadProfilePrompt, resolveTuiModelConfig)
import Hach.Git (getGitDiff)
import Hach.Inference
  ( InferenceConnection(icInterface)
  , InferenceInterface(..)
  , ModelInfo(..)
  , ProviderCapabilities(..)
  , connectionCostPolicy
  , fetchHttpModels
  , fetchOpenRouterModels
  , interfaceName
  , providerCapabilities
  )
import Hach.Interpreter.IO
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import Hach.Logout
import Hach.Skills (discoverSkills, expandSlashInvokedPrompt)
import Hach.Sessions
  ( SessionDestination
  , buildSessionHistory
  , checkpointRunSession
  , cleanHistoryForSession
  , generateSessionId
  , saveRunSession
  , saveSessionAcpId
  , clearSessionAcpId
  , saveSessionGoal
  )
import Hach.Settings (goalUnavailable)
import Hach.TUI.Conversation
  ( acpHistoryContext
  , cancelledToolCallPlaceholder
  , messagesToTranscriptItems
  , transcriptItemsToMessages
  )
import Hach.Tools
import Hach.TUI.Models
import Hach.TUI.Prompt (resizePrompt)
import Hach.TUI.State
import Hach.TUI.Terminal (buildTuiVty, buildTuiVtyWithTheme)
import Hach.TUI.Theme (themeAttrMap)
import Hach.TUI.Types
import Hach.TUI.UI
import Hach.Types
import Hach.UsageTelemetry (currentTelemetryEpoch, recordManualCompaction, resetPendingCompaction)
import Hach.WireTurn (markAcpCall, markAcpMessage)
import Brick
import Brick.BChan (BChan, newBChan, writeBChan)
import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (Async, async, cancel, mapConcurrently_, race, withAsync)
import Control.Concurrent.STM
  ( STM
  , TMVar
  , TVar
  , atomically
  , check
  , newEmptyTMVarIO
  , newTVarIO
  , putTMVar
  , readTVar
  , readTVarIO
  , retry
  , takeTMVar
  , tryTakeTMVar
  , writeTVar
  )
import Control.Exception (SomeException, bracket, finally)
import Hach.Exception (trySync)
import Control.Monad (forM_, forever, unless, void, when)
import System.Directory (getTemporaryDirectory, removePathForcibly)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Temp (mkdtemp)
import System.IO.Error (catchIOError, tryIOError)
import System.Timeout (timeout)
import Control.Monad.IO.Class (liftIO)
import Data.Char (isControl)
import Data.Either (fromRight)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (findIndex)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import GHC.Clock (getMonotonicTime)
import qualified Graphics.Vty as Vty
import Lens.Micro ((^.))

anyModKeyMap :: Map.Map Vty.Key UserKey
anyModKeyMap = Map.fromList
  [ (Vty.KBackTab, KeyBackTab)
  , (Vty.KPageUp, KeyPageUp)
  , (Vty.KPageDown, KeyPageDown)
  ]

plainKeyMap :: Map.Map Vty.Key UserKey
plainKeyMap = Map.fromList
  [ (Vty.KChar '\t', KeyTab)
  , (Vty.KEnter, KeyEnter)
  , (Vty.KBS, KeyBackspace)
  , (Vty.KDel, KeyDelete)
  , (Vty.KEsc, KeyEsc)
  , (Vty.KUp, KeyUp)
  , (Vty.KDown, KeyDown)
  , (Vty.KLeft, KeyLeft)
  , (Vty.KRight, KeyRight)
  , (Vty.KHome, KeyHome)
  , (Vty.KEnd, KeyEnd)
  , (Vty.KFun 1, KeyF1)
  ]

ctrlCharMap :: Map.Map Char UserKey
ctrlCharMap = Map.fromList
  [ ('j', KeyChar '\n')
  , ('q', KeyCtrl 'q')
  , ('c', KeyCtrl 'c')
  , ('p', KeyCtrl 'p')
  , ('u', KeyCtrl 'u')
  ]

metaKeyMap :: Map.Map Vty.Key UserKey
metaKeyMap = Map.fromList
  [ (Vty.KBS, KeyWordBackspace)
  , (Vty.KLeft, KeyWordLeft)
  , (Vty.KChar 'b', KeyWordLeft)
  , (Vty.KRight, KeyWordRight)
  , (Vty.KChar 'f', KeyWordRight)
  ]

lookupPlainKey :: Vty.Key -> Maybe UserKey
lookupPlainKey key = Map.lookup key plainKeyMap <|> case key of
  Vty.KChar c -> Just (KeyChar c)
  _ -> Nothing

lookupSingleModifierKey :: Vty.Modifier -> Vty.Key -> Maybe UserKey
lookupSingleModifierKey modifier key = case modifier of
  Vty.MCtrl -> case key of
    Vty.KChar c -> Map.lookup c ctrlCharMap
    _ -> Nothing
  Vty.MShift -> if key == Vty.KChar '\t' then Just KeyBackTab else Nothing
  Vty.MMeta -> Map.lookup key metaKeyMap
  Vty.MAlt -> Map.lookup key metaKeyMap

lookupModifiedKey :: Vty.Key -> [Vty.Modifier] -> Maybe UserKey
lookupModifiedKey key = \case
  [] -> lookupPlainKey key
  [modifier] -> lookupSingleModifierKey modifier key
  _ -> Nothing

vtyKeyToUserKey :: Vty.Key -> [Vty.Modifier] -> Maybe UserKey
vtyKeyToUserKey key mods = Map.lookup key anyModKeyMap <|> lookupModifiedKey key mods

-- | Convert Vty events to abstracted 'UserKey's.
vtyToUserKey :: Vty.Event -> Maybe UserKey
vtyToUserKey = \case
  Vty.EvPaste bytes -> Just . KeyPaste . cleanPaste $ decodeUtf8With lenientDecode bytes
  Vty.EvKey key mods -> vtyKeyToUserKey key mods
  Vty.EvMouseDown _ _ button _ -> wheelKey button
  Vty.EvMouseUp{} -> Nothing
  Vty.EvResize{} -> Nothing
  Vty.EvLostFocus -> Nothing
  Vty.EvGainedFocus -> Nothing

-- The tty swaps CR and LF (see buildTuiVty), so pasted CRLF arrives as LFCR.
cleanPaste :: Text -> Text
cleanPaste = T.filter (\c -> c == '\n' || c == '\t' || not (isControl c))
           . T.replace "\r" "\n"
           . T.replace "\n\r" "\n"

-- Brick hit-tests viewports. Raw reports outside them have no transcript
-- target, but a modal owns wheel input across the screen.
brickToUserKey :: TuiState -> BrickEvent Name e -> Maybe UserKey
brickToUserKey state event = case event of
  VtyEvent (Vty.EvMouseDown _ _ button _) -> wheel False button
  VtyEvent other -> vtyToUserKey other
  MouseDown name button _ _ -> wheel (name == VpTranscript) button
  MouseUp{} -> Nothing
  AppEvent{} -> Nothing
  where
    wheel overTranscript button
      | tsMouseReporting state && (overTranscript || hasOverlay state) = wheelKey button
      | otherwise = Nothing

wheelKey :: Vty.Button -> Maybe UserKey
wheelKey Vty.BScrollUp = Just KeyScrollUp
wheelKey Vty.BScrollDown = Just KeyScrollDown
wheelKey Vty.BLeft = Nothing
wheelKey Vty.BMiddle = Nothing
wheelKey Vty.BRight = Nothing
wheelKey Vty.BScrollLeft = Nothing
wheelKey Vty.BScrollRight = Nothing

data PendingAsk = PendingAsk
  { paId     :: !Int
  , paTool   :: !Text
  , paArgs   :: !Text
  , paReason :: !Text
  }

data PermissionGate = PermissionGate
  { pgNextId  :: !(TVar Int)
  , pgPending :: !(TVar (Maybe PendingAsk))
  , pgReply   :: !(TMVar (Int, Bool))
  }

newPermissionGate :: IO PermissionGate
newPermissionGate = do
  nextId <- newTVarIO 1
  pending <- newTVarIO Nothing
  PermissionGate nextId pending <$> newEmptyTMVarIO

resolveAskWithGate :: PermissionGate -> (AgentEvent -> IO ()) -> Text -> Text -> Text -> IO (Maybe PermissionDenial)
resolveAskWithGate gate emit tool args reason = do
  askId <- atomically $ do
    i <- readTVar (pgNextId gate)
    writeTVar (pgNextId gate) (i + 1)
    writeTVar (pgPending gate) (Just (PendingAsk i tool args reason))
    void (tryTakeTMVar (pgReply gate))
    pure i
  emit (EvPermissionAsk askId tool args reason)
  (replyId, approved) <- atomically (takeTMVar (pgReply gate))
  atomically $ writeTVar (pgPending gate) Nothing
  pure $ if replyId == askId && approved
    then Nothing
    else Just (ApprovalDenied interactiveAskDeniedReason)

respondPermission :: PermissionGate -> Int -> Bool -> IO Bool
respondPermission gate expectedId approved = atomically $ do
  mAsk <- readTVar (pgPending gate)
  case mAsk of
    Just ask | paId ask == expectedId -> do
      writeTVar (pgPending gate) Nothing
      void (tryTakeTMVar (pgReply gate))
      putTMVar (pgReply gate) (paId ask, approved)
      pure True
    _ -> pure False

cancelPermissionAsk :: PermissionGate -> IO ()
cancelPermissionAsk gate = atomically $ do
  mAsk <- readTVar (pgPending gate)
  writeTVar (pgPending gate) Nothing
  case mAsk of
    Just ask -> do
      void (tryTakeTMVar (pgReply gate))
      putTMVar (pgReply gate) (paId ask, False)
    Nothing -> pure ()

interruptWorker :: Maybe (Async ()) -> IO ()
interruptWorker = mapM_ $ \w -> void (async (cancel w))

cancelActiveAgent :: TuiRuntime -> IO ()
cancelActiveAgent runtime = do
  mWorker <- takeWorker runtime
  forM_ mWorker $ \w -> do
    cancelPermissionAsk (workerPermission w)
    interruptWorker (Just (workerThread w))

awaitPermissionAsk :: PermissionGate -> Int -> IO (Maybe (Int, Text, Text, Text))
awaitPermissionAsk gate usec = do
  timeout usec $ atomically $ do
    mAsk <- readTVar (pgPending gate)
    case mAsk of
      Nothing  -> retry
      Just ask -> pure (paId ask, paTool ask, paArgs ask, paReason ask)

-- | Pipe live events to Brick. The worker sends terminal events after the
-- final canonical conversation has reached the reducer.
tuiAlgebra :: BChan TuiEvent -> IOEnv -> AgentAlgebra IO
tuiAlgebra chan = liveAlgebra (pure True) emit (emit (EvWarning preToolHookFailureMessage))
  where emit = writeBChan chan . EvHarness

liveAlgebra :: IO Bool -> (AgentEvent -> IO ()) -> IO () -> IOEnv -> AgentAlgebra IO
liveAlgebra goalAttached emit asyncHookFailure env = (ioAlgebraWithAsyncHookFailure forward asyncHookFailure env)
  { interpPrompt = \msgs tools -> sessionInference (retryActions msgs) env
      (chatRequestFor env msgs tools (Just "auto")) }
  where
    retryActions msgs = zipWith backoff [1 :: Int ..] delays
      where
        delays = [1, 2, 4]
        backoff index seconds = do
          emit (EvInferenceRetry ("Connection interrupted; retrying in "
            <> tshow seconds <> "s (" <> tshow index <> "/" <> tshow (length delays) <> ")…"))
          threadDelay (seconds * 1000000)
          case reverse msgs of
            GoalGuidanceMsg{} : _ -> goalAttached
            _ -> pure True
        tshow n = T.pack (show n)
    forward = \case
      EvDone{}  -> pure ()
      EvError{} -> pure ()
      event     -> emit event

-- | Compute starting state and initial actions from an optional CLI prompt.
initialTuiLaunch :: Maybe Text -> TuiState -> (TuiState, [TuiAction])
initialTuiLaunch Nothing st = (st, [])
initialTuiLaunch (Just p) st
  | T.null (T.strip p) = (st, [])
  | otherwise          = updateTui (EvSubmit p) st

-- | Re-read the skill catalog from the current workspace, which follows
-- worktree entry and exit, for @/reload-skills@.
reloadSkills :: IOEnv -> IO SlashCommandResult
reloadSkills ioEnv = SkillsReloaded <$> (currentIOWorkspace ioEnv >>= discoverSkills)

data TuiWorker = TuiWorker
  { workerGenerationId :: !Int
  , workerThread :: !(Async ())
  , workerEnv :: !IOEnv
  , workerPermission :: !PermissionGate
  , workerGoalDetached :: !(TVar Bool)
  , workerCheckpoint :: !Checkpoint
  }

data Checkpoint = Checkpoint
  { checkpointWrite :: !(TMVar (IO ()))
  , checkpointResult :: !(TMVar (Either SomeException ()))
  , checkpointApplied :: !(TMVar ())
  }

data PendingCheckpoint = PendingCheckpoint !Int ![Message] !Checkpoint

data TuiSessionSlot = TuiSessionSlot
  { ssId :: !Text
  , ssLoadedInfo :: !(Maybe SessionInfo)
  , ssSpendBaselineUsd :: !Double
  , ssRoute :: !(InferenceConnection, Text, Maybe Text)
  }

data TuiRoute
  = HachRoute !IOEnv !Text
  | ExternalRoute !IOEnv !AntigravityRuntime !(IORef (Maybe Text))

routeEnv :: TuiRoute -> IOEnv
routeEnv (HachRoute env _) = env
routeEnv (ExternalRoute env _ _) = env

routeExternal :: TuiRoute -> Maybe AntigravityRuntime
routeExternal HachRoute{} = Nothing
routeExternal (ExternalRoute _ agent _) = Just agent

data TuiRuntime = TuiRuntime
  { rtEvents :: !(BChan TuiEvent)
  , rtWorker :: !(TVar (Maybe TuiWorker))
  , rtCheckpoint :: !(IORef (Maybe PendingCheckpoint))
  , rtEnv :: !IOEnv
  , rtRoute :: !(IORef TuiRoute)
  , rtCatalogProbe :: !(IORef (Maybe (Async ())))
  , rtModelPolicy :: !(ProviderCapabilities -> Either String ())
  , rtAppendPrompt :: !(Maybe Text)
  , rtBudget :: !(Maybe Double)
  , rtSaveGoal :: !(Maybe Text -> IO ())
  , rtSaveSession :: !(TuiState -> IO ())
  , rtPersistSession :: !(TuiState -> IO ())
  , rtRotateSession :: !(TuiState -> IO (Maybe Text))
  , rtCommitSessionRoute :: !(IO ())
  , rtLogoutOnExit :: !(IORef (Maybe LogoutProvider))
  }

takeWorker :: TuiRuntime -> IO (Maybe TuiWorker)
takeWorker runtime = atomically $ do
  worker <- readTVar (rtWorker runtime)
  writeTVar (rtWorker runtime) Nothing
  pure worker

detachWorkerGoal :: TuiRuntime -> IO ()
detachWorkerGoal runtime = atomically $ do
  worker <- readTVar (rtWorker runtime)
  forM_ worker $ \w -> writeTVar (workerGoalDetached w) True

checkGoalAvailability :: IOEnv -> IO (Maybe Text)
checkGoalAvailability env = do
  workspace <- currentIOWorkspace env
  blocked <- goalUnavailable workspace
  case blocked of
    Nothing | ioWorkspace env /= workspace -> goalUnavailable (ioWorkspace env)
    _ -> pure blocked

-- | Execute one side-effecting action requested by the pure reducer.
runTuiAction :: TuiRuntime -> TranscriptScrollMode -> TuiAction -> EventM Name TuiState ()
runTuiAction runtime prevMode = \case
  WorkspaceAct action   -> runWorkspaceAction (rtEnv runtime) action
  AgentAct action       -> runAgentAction runtime prevMode action
  ModelEffortAct action -> runModelEffortAction runtime action
  SessionAct action     -> runSessionAction runtime action
  ViewportAct action    -> runViewportAction prevMode action

runWorkspaceAction :: IOEnv -> WorkspaceAction -> EventM Name TuiState ()
runWorkspaceAction ioEnv = \case
  WsInitializeProject ->
    liftIO (initializeProjectWorkspace ioEnv) >>= modify . applyProjectInitializationResult
  WsShowDiff ->
    liftIO (currentIOWorkspace ioEnv >>= getGitDiff) >>= modify . applySlashCommandResult . DiffResult
  WsListTasks ->
    liftIO (currentIOWorkspace ioEnv >>= executeTaskList)
      >>= modify . applySlashCommandResult . TaskListResult . toolResultToText
  WsCopyToClipboard text ->
    liftIO (copyToClipboard text)
      >>= modify . applySlashCommandResult . ClipboardResult . (T.length text <$)
  WsReloadSkills ->
    liftIO (reloadSkills ioEnv) >>= modify . applySlashCommandResult

runAgentAction :: TuiRuntime -> TranscriptScrollMode -> AgentAction -> EventM Name TuiState ()
runAgentAction runtime prevMode = \case
  AgDetachGoal -> liftIO (detachWorkerGoal runtime)
  AgCancelAgent -> liftIO (cancelActiveAgent runtime)
  AgRunAgent prompt -> startAgentWorker runtime True prompt
  AgKickoffGoal prompt -> startAgentWorker runtime False prompt
  AgSetGoal condition -> runSetGoalAction runtime prevMode condition

startAgentWorker :: TuiRuntime -> Bool -> Text -> EventM Name TuiState ()
startAgentWorker runtime expand prompt = do
  currentState <- get
  liftIO (triggerAgentRun runtime currentState expand prompt)

runSetGoalAction :: TuiRuntime -> TranscriptScrollMode -> Text -> EventM Name TuiState ()
runSetGoalAction runtime prevMode condition = do
  blocked <- liftIO (checkGoalAvailability (rtEnv runtime))
  case blocked of
    Just reason -> modify (appendNotice reason)
    Nothing -> do
      now <- liftIO getMonotonicTime
      (newState, actions) <- activateGoal now condition <$> get
      liftIO $ do
        when (ActionDetachGoal `elem` actions) (detachWorkerGoal runtime)
        rtSaveGoal runtime (Just condition)
        rtSaveSession runtime newState
      put newState
      forM_ (filter (/= ActionDetachGoal) actions) (runTuiAction runtime prevMode)

runModelEffortAction :: TuiRuntime -> ModelEffortAction -> EventM Name TuiState ()
runModelEffortAction runtime = \case
  MeDiscoverModels -> runDiscoverModelsAction runtime
  MeSelectModel target ->
    get >>= liftIO . flip (switchModel runtime) target >>= put
  MeToggleFavorite target -> runToggleFavoriteAction target
  MeEffort requested ->
    get >>= liftIO . flip (changeEffort runtime) requested >>= put

runDiscoverModelsAction :: TuiRuntime -> EventM Name TuiState ()
runDiscoverModelsAction runtime = do
  state <- get
  unless (tsDiscoveringModels state) $ do
    let generation = tsCatalogGeneration state + 1
    put state { tsDiscoveringModels = True, tsCatalogGeneration = generation }
    liftIO (discoverModels runtime generation)

runToggleFavoriteAction :: ModelTarget -> EventM Name TuiState ()
runToggleFavoriteAction target = do
  result <- liftIO (trySync (toggleFavorite target))
  modify $ either (const (appendNotice "Could not save model favorites.")) (applyFavoriteToggle target) result

applyFavoriteToggle :: ModelTarget -> [ModelTarget] -> TuiState -> TuiState
applyFavoriteToggle target favorites state =
  case tsPicker state of
    Just (PickModel query index) ->
      updated
        { tsPicker = Just (PickModel query
            (fromMaybe index (findIndex isTarget (tuiModelChoices updated query))))
        }
    _ -> appendNotice (notice <> targetLabel target) updated
  where
    notice = if target `elem` favorites then "Favorite added: " else "Favorite removed: "
    updated = state { tsModelFavorites = favorites }
    isTarget (ListedModel candidate _) = candidate == target
    isTarget ManualModel{} = False

runSessionAction :: TuiRuntime -> SessionAction -> EventM Name TuiState ()
runSessionAction runtime = \case
  SessQuit -> halt
  SessSetPermissionMode mode -> liftIO (setIOPermissionMode (rtEnv runtime) mode)
  SessRespondPermission askId approved -> liftIO $ do
    worker <- readTVarIO (rtWorker runtime)
    forM_ worker $ \w -> void (respondPermission (workerPermission w) askId approved)
  SessListLogouts -> runListLogoutsAction
  SessLogout provider -> runLogoutAction runtime provider

runListLogoutsAction :: EventM Name TuiState ()
runListLogoutsAction = do
  (choices, errors) <- liftIO availableLogouts
  modify $ \state ->
    let reported = foldr appendNotice state errors
    in case choices of
      Nothing -> appendNotice "No saved provider sign-ins." reported
      Just providers -> reported { tsPicker = Just (PickLogout providers 0) }

runLogoutAction :: TuiRuntime -> LogoutProvider -> EventM Name TuiState ()
runLogoutAction runtime provider = do
  state <- get
  let iface = logoutInterface provider
      launch = icInterface (ioConnection (rtEnv runtime))
  if iface == tsProvider state || iface == launch || provider == LogoutAntigravity
    then liftIO (writeIORef (rtLogoutOnExit runtime) (Just provider)) >> halt
    else do
      outcome <- liftIO (cancelCatalogProbe runtime >> logoutProvider provider)
      modify (applyLogoutOutcome iface outcome)

applyLogoutOutcome :: InferenceInterface -> Either Text (Maybe Text) -> TuiState -> TuiState
applyLogoutOutcome iface outcome state =
  case outcome of
    Left err -> appendNotice err updated
    Right message -> maybe id appendNotice message updated
      { tsModelCatalogs = Map.delete iface (tsModelCatalogs updated) }
  where
    updated = state { tsCatalogGeneration = tsCatalogGeneration state + 1, tsDiscoveringModels = False }

runViewportAction :: TranscriptScrollMode -> ViewportAction -> EventM Name TuiState ()
runViewportAction prevMode = \case
  VpScrollTranscript delta -> runScrollTranscriptAction prevMode delta
  VpScrollPermission askId delta -> vScrollBy (viewportScroll (VpApproval askId)) delta
  VpScrollHelp delta -> vScrollBy (viewportScroll VpHelp) delta

runScrollTranscriptAction :: TranscriptScrollMode -> Int -> EventM Name TuiState ()
runScrollTranscriptAction prevMode delta = do
  mViewport <- lookupViewport VpTranscript
  current <- get
  let window@(TranscriptWindow start size) = tsHistoryWindow current
      total = transcriptLength (tsTranscript current)
      geometry vp = TranscriptViewport (vp ^. vpTop) (snd (vp ^. vpSize)) (snd (vp ^. vpContentSize))
        (start + size >= total)
      scrollGeometry = geometry <$> mViewport
      (state, effect) = resolveTranscriptScroll scrollGeometry delta prevMode current
      scroller = viewportScroll VpTranscript
  put state
  case effect of
    Just (ScrollByRows rows) -> case scrollGeometry >>= shiftHistoryWindow window rows of
      Just (newStart, target) ->
        put state
          { tsHistoryWindow = window { twStart = newStart }
          , tsHistoryWindowOrigin = Just (TranscriptWindowOrigin start target)
          }
      Nothing -> vScrollBy scroller rows
    Just ScrollToEnd -> vScrollToEnd scroller
    Nothing -> pure ()

shiftHistoryWindow :: TranscriptWindow -> Int -> TranscriptViewport -> Maybe (Int, Int)
shiftHistoryWindow (TranscriptWindow start size) rows vp
  | newStart /= start = Just (newStart, target)
  | otherwise = Nothing
  where
    target = tvTop vp + rows
    trailingDraftReserve = size `div` 2
    lastTop = tvContentHeight vp - trailingDraftReserve
    newStart
      | target < 0 = max 0 (start - transcriptWindowStep)
      | rows > 0 && target > lastTop && not (tvIncludesTail vp) = start + transcriptWindowStep
      | otherwise = start

simpleCatalog :: InferenceInterface -> [Text] -> ProviderModels
simpleCatalog iface models =
  ProviderModels [ModelInfo model Nothing Nothing Nothing | model <- models, validModelId model]
    (null models && iface /= InterfaceChatGPT)

planCatalog :: [(Text, Maybe [EffortLevel])] -> ProviderModels
planCatalog models = ProviderModels [ModelInfo model Nothing Nothing levels | (model, levels) <- models] False

httpCatalog :: IOEnv -> IO (Either Text ProviderModels)
httpCatalog env = do
  models <- fetchHttpModels (ioManager env) (ioConnection env)
  pure (fmap (\entries -> ProviderModels (filter (validModelId . miId) (fromMaybe [] entries)) True) models)

resolveRouteEnv :: TuiRuntime -> TuiRoute -> ModelTarget -> IO (Either Text IOEnv)
resolveRouteEnv runtime old (ModelTarget iface model)
  | iface == icInterface (ioConnection current) = pure (Right (runEnvForModel model current))
  | iface == icInterface (ioConnection launch) = pure (Right (runEnvForModel model launch))
  | otherwise = resolveTuiModelConfig iface model >>= \case
      Right config -> pure (Right launch { ioConnection = envConnection config, ioModel = model })
      Left _ -> pure (Left ("Configure " <> interfaceName iface <> " before selecting its models."))
  where
    current = routeEnv old
    launch = (rtEnv runtime) { ioSessionId = ioSessionId current }

discoverModels :: TuiRuntime -> Int -> IO ()
discoverModels runtime@TuiRuntime{..} generation = do
  route <- readIORef rtRoute
  temp <- getTemporaryDirectory
  let active = icInterface (ioConnection (routeEnv route))
      discover iface = do
        result <- trySync $ case pcToolOwner (providerCapabilities iface) of
          ExternalAgentTools agent
            | iface == active, Just runner <- routeExternal route ->
                Just . simpleCatalog iface . snd <$> currentExternalModelCatalog runner
            | otherwise -> bracket (mkdtemp (temp </> "hach-model-catalog-")) removePathForcibly $ \neutral ->
                either (const Nothing) (Just . simpleCatalog iface) <$> externalAgentModels agent neutral
          HachOwnedTools | iface == InterfaceChatGPT ->
            if iface == active then pure Nothing
            else either (const Nothing) (Just . planCatalog) <$> chatGPTModelOptions
          HachOwnedTools -> do
            configured <- resolveRouteEnv runtime route (ModelTarget iface "catalog")
            case configured of
              Left _ -> pure Nothing
              Right env -> either (const Nothing) Just <$> httpCatalog env
        forM_ (fromRight Nothing result) (writeBChan rtEvents . EvProviderModels generation iface)
  probe <- async (mapConcurrently_ discover [minBound ..] >> writeBChan rtEvents (EvModelDiscoveryDone generation))
  writeIORef rtCatalogProbe (Just probe)

cancelCatalogProbe :: TuiRuntime -> IO ()
cancelCatalogProbe runtime = do
  probe <- atomicModifyIORef' (rtCatalogProbe runtime) (\running -> (Nothing, running))
  -- A probe may be blocked publishing into the TUI event queue.
  interruptWorker probe

data PreparedRoute = PreparedRoute
  { prRoute        :: !TuiRoute
  , prCatalog      :: !ProviderModels
  , prInstructions :: !(Maybe FilePath)
  , prReplaced     :: !Bool
  }

validateModelSwitch :: (ProviderCapabilities -> Either String ()) -> TuiState -> ProviderCapabilities -> Maybe Text
validateModelSwitch modelPolicy state caps
  | RunActive _ <- tsRunState state =
      Just "Wait for the current turn to finish before switching models."
  | not (pcSupportsGoals caps), isJust (activeTuiGoal state) =
      Just "Clear the active /goal before switching to this provider."
  | Left err <- modelPolicy caps = Just (T.pack err)
  | otherwise = Nothing

switchModel :: TuiRuntime -> TuiState -> ModelTarget -> IO TuiState
switchModel runtime@TuiRuntime{..} state target@(ModelTarget iface _) =
  case validateModelSwitch rtModelPolicy state caps of
    Just notice -> pure (appendNotice notice state)
    Nothing -> do
      mode <- currentIOPermissionMode rtEnv
      if mode == ModePlan && not (pcSupportsHachPermissions caps)
        then pure (appendNotice "This provider cannot enforce Plan mode." state)
        else executeModelSwitch runtime state target caps
  where
    caps = providerCapabilities iface

executeModelSwitch :: TuiRuntime -> TuiState -> ModelTarget -> ProviderCapabilities -> IO TuiState
executeModelSwitch runtime state target@(ModelTarget iface _) caps = do
  old <- readIORef (rtRoute runtime)
  prepared <- trySync (prepareModelRoute runtime state old target caps)
  case prepared of
    Left _ -> pure (failed "Could not prepare the selected provider.")
    Right (Left err) -> pure (failed err)
    Right (Right routeInfo) -> commitModelSwitch runtime state old iface caps routeInfo
  where
    failed err = appendNotice ("Model switch failed: " <> err) state

commitModelSwitch
  :: TuiRuntime -> TuiState -> TuiRoute -> InferenceInterface -> ProviderCapabilities -> PreparedRoute -> IO TuiState
commitModelSwitch runtime state old iface caps PreparedRoute{..} = do
  cancelCatalogProbe runtime
  writeIORef (rtRoute runtime) prRoute
  when prReplaced (mapM_ (trySync . stopAntigravityRuntime) (routeExternal old))
  let announced = applySwitchedModelState state iface caps (routeEnv prRoute) prCatalog prInstructions
  handoff <- case prRoute of
    ExternalRoute _ _ pending | prReplaced -> isJust <$> readIORef pending
    _ -> pure False
  pure $ if handoff
    then appendNotice "The next turn will share prior dialogue and tool statuses with a fresh ACP session." announced
    else announced

applySwitchedModelState
  :: TuiState -> InferenceInterface -> ProviderCapabilities -> IOEnv -> ProviderModels -> Maybe FilePath -> TuiState
applySwitchedModelState state iface caps env catalog instructions =
  case pcStartupNotice caps of
    Just notice | not sameProvider -> appendNotice notice selected
    _ -> selected
  where
    sameProvider = iface == tsProvider state
    limits = Map.union
      (Map.fromList [(miId m, n) | m <- providerModels catalog, Just n <- [miContext m]])
      (if sameProvider then tsModelLimits state else Map.empty)
    switched = state
      { tsProvider = iface
      , tsModelName = ioModel env
      , tsModelEpoch = tsModelEpoch state + 1
      , tsEffort = ioEffortLevel env
      , tsEffortChoices = maybe [] pure (ioEffortLevel env)
      , tsProviderCaps = caps
      , tsProjectInstructions = instructions
      , tsCatalogGeneration = tsCatalogGeneration state + 1
      , tsDiscoveringModels = False
      , tsModelCatalogs = Map.insert iface catalog (tsModelCatalogs state)
      , tsModelLimits = limits
      , tsContextTokens = 0
      , tsTokenUsage = Nothing
      , tsCostPolicy = connectionCostPolicy (ioConnection env)
      }
    selected = appendNotice ("Model switched to: " <> ioModel env <> " (" <> interfaceName iface <> ")") switched

prepareModelRoute
  :: TuiRuntime -> TuiState -> TuiRoute -> ModelTarget -> ProviderCapabilities -> IO (Either Text PreparedRoute)
prepareModelRoute runtime state old target caps =
  resolveRouteEnv runtime old target >>= \case
    Left err -> pure (Left err)
    Right env -> case pcToolOwner caps of
      HachOwnedTools -> prepareHachRoute runtime state old target env
      ExternalAgentTools agent -> prepareExternalRoute state old target env agent

fetchHachCatalog :: TuiState -> InferenceInterface -> IOEnv -> IO (Either Text ProviderModels)
fetchHachCatalog state iface env
  | iface == tsProvider state =
      pure (Right (Map.findWithDefault (simpleCatalog iface []) iface (tsModelCatalogs state)))
  | iface == InterfaceChatGPT =
      either (const (Left "Cannot list ChatGPT plan models. Check your sign-in with hach auth models chatgpt."))
        (Right . planCatalog) <$> chatGPTModelOptions
  | otherwise = httpCatalog env

loadHachRoutePrompt :: TuiRuntime -> TuiState -> TuiRoute -> IOEnv -> IO (Text, Maybe FilePath)
loadHachRoutePrompt _ state (HachRoute _ prompt) _ = pure (prompt, tsProjectInstructions state)
loadHachRoutePrompt runtime _ ExternalRoute{} env = do
  workspace <- currentIOWorkspace env
  loadProfilePrompt (ioToolProfile env) workspace (rtAppendPrompt runtime)

prepareHachRoute :: TuiRuntime -> TuiState -> TuiRoute -> ModelTarget -> IOEnv -> IO (Either Text PreparedRoute)
prepareHachRoute runtime state old (ModelTarget iface model) env =
  fetchHachCatalog state iface env >>= \case
    Left err -> pure (Left err)
    Right catalog
      | iface == InterfaceChatGPT && not (any ((== model) . miId) (providerModels catalog)) ->
          pure (Left "Model not available for this ChatGPT plan.")
      | otherwise -> do
          (systemPrompt, instructions) <- loadHachRoutePrompt runtime state old env
          replay <- newIORef Nothing
          let effort
                | iface == tsProvider state && model == ioModel (routeEnv old) = ioEffortLevel (routeEnv old)
                | otherwise = Nothing
              route = HachRoute env { ioEffortLevel = effort, ioPlanReplay = replay } systemPrompt
          pure (Right (PreparedRoute route catalog instructions True))

externalModelUnavailable :: InferenceInterface -> ExternalAgent -> Text
externalModelUnavailable iface agent =
  "Cannot select this model with " <> externalAgentName (externalAgentConfig agent)
    <> ". Check the model ID and sign-in with hach auth models " <> interfaceName iface <> "."

startFreshExternalRoute :: TuiState -> ModelTarget -> IOEnv -> ExternalAgent -> IO (Either Text PreparedRoute)
startFreshExternalRoute state (ModelTarget iface model) env agent = do
  workspace <- currentIOWorkspace env
  pending <- newIORef (acpHistoryContext (cleanHistoryForSession (tsConversation state)))
  startExternalRuntime agent workspace Nothing (Just model) >>= \case
    Left _ -> pure (Left (externalModelUnavailable iface agent))
    Right launch ->
      let route = ExternalRoute env { ioModel = alModel launch, ioEffortLevel = Nothing } (alRuntime launch) pending
      in pure (Right (PreparedRoute route (simpleCatalog iface (alAvailableModels launch)) Nothing True))

prepareExternalRoute :: TuiState -> TuiRoute -> ModelTarget -> IOEnv -> ExternalAgent -> IO (Either Text PreparedRoute)
prepareExternalRoute state old target@(ModelTarget iface model) env agent =
  case old of
    ExternalRoute _ runner pending | iface == tsProvider state -> do
      healthy <- externalRuntimeHealthy runner
      if not healthy
        then startFreshExternalRoute state target env agent
        else setAntigravityModel runner model >>= \case
          Left _ -> pure (Left (externalModelUnavailable iface agent))
          Right selected -> do
            (_, models) <- currentExternalModelCatalog runner
            pure (Right (PreparedRoute (ExternalRoute env { ioModel = selected } runner pending)
              (simpleCatalog iface models) Nothing False))
    _ -> startFreshExternalRoute state target env agent

changeEffort :: TuiRuntime -> TuiState -> Maybe Text -> IO TuiState
changeEffort runtime state requested
  | not (pcSupportsEffortLevel (tsProviderCaps state)) =
      pure (appendNotice "Reasoning effort is managed by this provider." state)
  | otherwise = do
      route <- readIORef (rtRoute runtime)
      available <- refreshEffortCatalog state route
      let levels = tuiEffortChoices available
      if length levels <= 1
        then pure (appendNotice "This model did not advertise reasoning effort controls." available)
        else applyEffortRequest runtime available route levels requested

refreshEffortCatalog :: TuiState -> TuiRoute -> IO TuiState
refreshEffortCatalog state route
  | iface == InterfaceChatGPT || modelInCatalog = pure state
  | otherwise = do
      fetched <- either (const Nothing) Just <$> httpCatalog env
      pure (maybe state (\c -> state { tsModelCatalogs = Map.insert iface c (tsModelCatalogs state) }) fetched)
  where
    iface = tsProvider state
    env = routeEnv route
    modelInCatalog =
      any ((== ioModel env) . miId) (maybe [] providerModels (Map.lookup iface (tsModelCatalogs state)))

parseRequestedEffort :: Text -> Either String (Maybe EffortLevel)
parseRequestedEffort "default" = Right Nothing
parseRequestedEffort level = Just <$> parseEffortLevel level

applyEffortRequest
  :: TuiRuntime -> TuiState -> TuiRoute -> [Maybe EffortLevel] -> Maybe Text -> IO TuiState
applyEffortRequest _ available _ _ Nothing =
  pure available { tsPicker = Just (PickEffort 0) }
applyEffortRequest runtime available route levels (Just level) =
  case parseRequestedEffort level of
    Right effort | effort `elem` levels, HachRoute env systemPrompt <- route -> do
      replay <- newIORef Nothing
      writeIORef (rtRoute runtime) (HachRoute env { ioEffortLevel = effort, ioPlanReplay = replay } systemPrompt)
      pure (appendNotice ("Reasoning effort: " <> maybe "provider default" effortLevelName effort)
        available { tsEffort = effort })
    _ -> pure (appendNotice ("Supported effort levels: " <>
      T.intercalate ", " (map (maybe "default" effortLevelName) levels)) available)

-- | Build the active system prompt for the TUI given workspace and optional custom appended prompt.
buildTuiSystemPrompt :: FilePath -> Maybe Text -> IO Text
buildTuiSystemPrompt workspace extra = fst <$> loadProfilePrompt StandardTools workspace extra

type SessionWriter
  = SessionDestination -> Text -> InferenceConnection -> Text
  -> Maybe SessionInfo -> Double -> [Message] -> IO Bool

initTuiRoute :: Maybe AntigravityLaunch -> IOEnv -> FilePath -> Maybe Text -> IO (TuiRoute, Maybe FilePath)
initTuiRoute Nothing ioEnv activeWorkspace mAppendPrompt = do
  (systemPrompt, instructions) <- loadProfilePrompt (ioToolProfile ioEnv) activeWorkspace mAppendPrompt
  pure (HachRoute ioEnv systemPrompt, instructions)
initTuiRoute (Just launch) ioEnv _ _ = do
  route <- ExternalRoute ioEnv (alRuntime launch) <$> newIORef Nothing
  pure (route, Nothing)

initialProviderCatalog :: Maybe AntigravityLaunch -> InferenceInterface -> Maybe [(Text, Maybe [EffortLevel])] -> ProviderModels
initialProviderCatalog (Just launch) iface _ = simpleCatalog iface (alAvailableModels launch)
initialProviderCatalog Nothing iface planModels = maybe (simpleCatalog iface []) planCatalog planModels

applyStartupNotices :: Double -> Maybe Text -> ProviderCapabilities -> TuiState -> (TuiState, TuiState)
applyStartupNotices now mRestoredCondition caps baseState = (restoredState, readyState)
  where
    restoredState = case mRestoredCondition of
      Nothing -> baseState
      Just condition -> (appendNotice ("Goal restored: " <> condition) baseState)
        { tsGoalState = Just (goalStateAt now (initialGoalState condition)) }
    readyState = maybe restoredState (`appendNotice` restoredState) (pcStartupNotice caps)

saveTuiSessionSlot :: SessionDestination -> IORef TuiSessionSlot -> SessionWriter -> TuiState -> IO ()
saveTuiSessionSlot destination sessionSlotRef writer state = do
  TuiSessionSlot{..} <- readIORef sessionSlotRef
  let (connection, model, savedAcpId) = ssRoute
      slotSpend = max 0 (tsIncurredSpendUsd state - ssSpendBaselineUsd)
  saved <- writer destination ssId connection model ssLoadedInfo slotSpend (tsConversation state)
  when saved $
    syncSessionAcpSidecar destination ssId connection savedAcpId

syncSessionAcpSidecar :: SessionDestination -> Text -> InferenceConnection -> Maybe Text -> IO ()
syncSessionAcpSidecar destination sid connection savedAcpId =
  updateSidecar `catchIOError` \_ -> hPutStrLn stderr "ACP session sidecar update error."
  where
    updateSidecar
      | icInterface connection == InterfaceAntigravity = forM_ savedAcpId (saveSessionAcpId destination sid)
      | otherwise = clearSessionAcpId destination sid

commitTuiSessionRoute :: IORef TuiRoute -> IORef TuiSessionSlot -> IO ()
commitTuiSessionRoute routeRef sessionSlotRef = do
  route <- readIORef routeRef
  let env = routeEnv route
      connection = ioConnection env
  acpId <- case route of
    ExternalRoute _ agent _ | icInterface connection == InterfaceAntigravity ->
      Just <$> currentAntigravitySessionId agent
    _ -> pure Nothing
  modifyIORef' sessionSlotRef (\slot -> slot { ssRoute = (connection, ioModel env, acpId) })

saveTuiGoalSlot :: SessionDestination -> IORef TuiSessionSlot -> Maybe Text -> IO ()
saveTuiGoalSlot destination sessionSlotRef active = do
  TuiSessionSlot{..} <- readIORef sessionSlotRef
  saveSessionGoal destination ssId active

nextUniqueSessionId :: Text -> IO Text
nextUniqueSessionId prevId = do
  candidate <- generateSessionId
  if candidate == prevId
    then threadDelay 1000 >> nextUniqueSessionId prevId
    else pure candidate

rotateTuiSession :: SessionDestination -> IORef TuiSessionSlot -> IORef TuiRoute -> TuiState -> IO (Maybe Text)
rotateTuiSession destination sessionSlotRef routeRef prevState = do
  saveTuiSessionSlot destination sessionSlotRef saveRunSession prevState
  TuiSessionSlot{..} <- readIORef sessionSlotRef
  newSid <- nextUniqueSessionId ssId
  route <- readIORef routeRef
  let env = routeEnv route
  writeIORef (ioPlanReplay env) Nothing
  writeIORef routeRef (routeForSession newSid route)
  result <- rotateRouteSession route
  writeIORef sessionSlotRef
    (TuiSessionSlot newSid Nothing (tsIncurredSpendUsd prevState)
      (ioConnection env, ioModel env, fromRight Nothing result))
  pure (either Just (const Nothing) result)

routeForSession :: Text -> TuiRoute -> TuiRoute
routeForSession sid (HachRoute env prompt) = HachRoute env { ioSessionId = sid } prompt
routeForSession sid (ExternalRoute env agent pending) = ExternalRoute env { ioSessionId = sid } agent pending

rotateRouteSession :: TuiRoute -> IO (Either Text (Maybe Text))
rotateRouteSession HachRoute{} = pure (Right Nothing)
rotateRouteSession (ExternalRoute _ agent pending) = do
  writeIORef pending Nothing
  fmap Just <$> rotateAntigravitySession agent

chooseTuiCursor :: TuiState -> [CursorLocation Name] -> Maybe (CursorLocation Name)
chooseTuiCursor state = case tsPicker state of
  Just PickModel{} -> showCursorNamed ModelSearch
  Just _ -> const Nothing
  Nothing -> showFirstCursor state

mkTuiApp :: TuiRuntime -> TuiState -> TuiState -> [TuiAction] -> App TuiState TuiEvent Name
mkTuiApp runtime restoredState startingState initialActions = App
  { appDraw         = drawUI
  , appChooseCursor = chooseTuiCursor
  , appHandleEvent  = handleBrickEvent runtime
  , appStartEvent   = do
      vty <- getVtyHandle
      let output = Vty.outputIface vty
      reporting <- liftIO $ Vty.getModeStatus output Vty.Mouse
      (cols, _) <- liftIO $ Vty.displayBounds output
      applyTransition runtime False restoredState
        (resizeInput cols startingState { tsMouseReporting = reporting }) initialActions
  , appAttrMap      = themeAttrMap . tsActiveTheme
  }

openTuiVty :: Bool -> IO Vty.Vty
openTuiVty mouseEnabled = trySync (buildTuiVty mouseEnabled) >>= \case
  Right vty -> pure vty
  Left _ -> do
    TIO.hPutStrLn stderr "The Hach TUI requires a usable terminal. Check TERM and retry or use --no-tui."
    exitFailure

openTuiSession :: Bool -> Maybe Text -> IO (Vty.Vty, ThemeResolution)
openTuiSession mouseEnabled mTheme = trySync (buildTuiVtyWithTheme mouseEnabled mTheme) >>= \case
  Right session -> pure session
  Left _ -> do
    TIO.hPutStrLn stderr "The Hach TUI requires a usable terminal. Check TERM and retry or use --no-tui."
    exitFailure

stopTuiRuntime :: TuiRuntime -> IO ()
stopTuiRuntime runtime = do
  route <- readIORef (rtRoute runtime)
  takeWorker runtime >>= mapM_ (\w -> cancelPermissionAsk (workerPermission w) >> cancel (workerThread w))
  readIORef (rtCatalogProbe runtime) >>= mapM_ cancel
  mapM_ stopAntigravityRuntime (routeExternal route)

runLogoutOnExit :: IORef (Maybe LogoutProvider) -> IO ()
runLogoutOnExit ref = readIORef ref >>= mapM_ executeExitLogout

executeExitLogout :: LogoutProvider -> IO ()
executeExitLogout provider =
  logoutProvider provider >>= \case
    Left err -> TIO.hPutStrLn stderr err >> exitFailure
    Right message -> mapM_ TIO.putStrLn message

-- | Run the full modern TUI application.
runTui
  :: Maybe AntigravityLaunch -> (ProviderCapabilities -> Either String ())
  -> Bool -> IOEnv -> Maybe [(Text, Maybe [EffortLevel])] -> Maybe Text -> Maybe Int
  -> Maybe Double -> Maybe Int -> Maybe Text -> Maybe Text -> SessionDestination -> Text
  -> Maybe (SessionInfo, [Message]) -> Maybe Text -> IO ()
runTui externalLaunch modelPolicy mouseEnabled ioEnv planModels initialPrompt mMaxTurns mMaxBudgetUsd mAutoCompactLimit mAppendPrompt mTheme destination activeSid mLoadedSession mRestoredCondition = do
  eventChan <- newBChan 100
  workerVar <- newTVarIO Nothing
  checkpointRef <- newIORef Nothing
  catalogProbe <- newIORef Nothing
  logoutOnExit <- newIORef Nothing
  activeWorkspace <- currentIOWorkspace ioEnv
  (initialRoute, instructions) <- initTuiRoute externalLaunch ioEnv activeWorkspace mAppendPrompt
  routeRef <- newIORef initialRoute
  let initialSaveRoute = (ioConnection ioEnv, ioModel ioEnv, alSessionId <$> externalLaunch)
  sessionSlotRef <- newIORef (TuiSessionSlot activeSid (fst <$> mLoadedSession) 0 initialSaveRoute)
  skills <- discoverSkills activeWorkspace
  initialMode <- currentIOPermissionMode ioEnv
  favorites <- fromRight [] <$> trySync loadFavorites
  modelLimits <- fromMaybe Map.empty <$> fetchOpenRouterModels (ioManager ioEnv) (ioConnection ioEnv)
  now <- getMonotonicTime
  let iface = icInterface (ioConnection ioEnv)
      caps = providerCapabilities iface
      loadedConversation = maybe [] snd mLoadedSession
      baseState = (initialTuiState (ioModel ioEnv) mMaxTurns)
        { tsSkills = skills
        , tsPermissionMode = initialMode
        , tsTranscript = transcriptFromList (messagesToTranscriptItems loadedConversation)
        , tsConversation = loadedConversation
        , tsCurrentTurn = maybe 0 (siTurns . fst) mLoadedSession
        , tsTheme = mTheme
        , tsProjectInstructions = instructions
        , tsCostPolicy = connectionCostPolicy (ioConnection ioEnv)
        , tsAutoCompactLimit = mAutoCompactLimit
        , tsModelLimits = modelLimits
        , tsProvider = iface
        , tsEffort = ioEffortLevel ioEnv
        , tsEffortChoices = maybe [] pure (ioEffortLevel ioEnv)
        , tsModelCatalogs = Map.singleton iface (initialProviderCatalog externalLaunch iface planModels)
        , tsModelFavorites = favorites
        , tsProviderCaps = caps
        }
      (restoredState, readyState) = applyStartupNotices now mRestoredCondition caps baseState
      runtime = TuiRuntime eventChan workerVar checkpointRef ioEnv routeRef catalogProbe modelPolicy mAppendPrompt
        mMaxBudgetUsd
        (saveTuiGoalSlot destination sessionSlotRef)
        (saveTuiSessionSlot destination sessionSlotRef checkpointRunSession)
        (saveTuiSessionSlot destination sessionSlotRef saveRunSession)
        (rotateTuiSession destination sessionSlotRef routeRef)
        (commitTuiSessionRoute routeRef sessionSlotRef)
        logoutOnExit
      buildVty = openTuiVty mouseEnabled
      runWithSession (initialVty, resolvedTheme) =
        let resolvedRestored = applyThemeResolution resolvedTheme restoredState
            resolvedReady = applyThemeResolution resolvedTheme readyState
            (resolvedStarting, initialActions) = initialTuiLaunch initialPrompt resolvedReady
            app = mkTuiApp runtime resolvedRestored resolvedStarting initialActions
        in customMain initialVty buildVty (Just eventChan) app resolvedStarting

  -- Vty's built-in width table under-measures the UI's double-width glyphs,
  -- which shifts everything drawn after them and breaks border alignment.
  installWideGlyphWidths

  flip finally (stopTuiRuntime runtime) $ do
    finalState <- withAsync (forever (threadDelay 1000000 >> writeBChan eventChan EvGoalTick)) $ \_ ->
      bracket (openTuiSession mouseEnabled mTheme) (Vty.shutdown . fst) runWithSession
    saveTuiSessionSlot destination sessionSlotRef saveRunSession finalState
  runLogoutOnExit logoutOnExit

-- | Collapse a run of same-role text items with one intercalate so the
-- copy is linear in the total text rather than quadratic in the run length.
collapseAdjacent
  :: (a -> Maybe Text)
  -> (Text -> a)
  -> [a]
  -> [a]
collapseAdjacent view wrap = go
  where
    go [] = []
    go (x : xs) = case view x of
      Just t ->
        let (more, rest) = spanView [] xs
        in wrap (T.intercalate "\n\n" (t : more)) : go rest
      Nothing ->
        x : go xs

    spanView acc [] = (reverse acc, [])
    spanView acc (y : ys) = case view y of
      Just t  -> spanView (t : acc) ys
      Nothing -> (reverse acc, y : ys)

-- | Convert display transcript items into messages for compatibility and
-- focused tests. Live TUI workers build requests from 'tsConversation', since
-- the transcript cannot represent all Core history.
dialogueToMessages :: Text -> Text -> [DialogueItem] -> [Message]
dialogueToMessages sysPrompt currentPrompt items =
  let priorItems = dropLastUser items
      priorMsgs  = transcriptItemsToMessages priorItems
      -- A prior user turn with no assistant reply plus the new prompt would
      -- otherwise emit two adjoining UserMsg values, which OpenRouter rejects.
      msgs = SystemMsg sysPrompt : priorMsgs ++ [UserMsg currentPrompt]
  in collapseAdjacent (\case UserMsg t -> Just t; _ -> Nothing) UserMsg msgs
  where
    dropLastUser [] = []
    dropLastUser xs =
      let rev = reverse xs
          (notices, rest) = span (\case DiNotice _ -> True; _ -> False) rev
      in case rest of
           (DiUser _ : prior) -> reverse (notices ++ prior)
           _                  -> xs

-- | Synonym for 'dialogueToMessages' using unified transcript terminology.
transcriptToMessages :: Text -> Text -> [TranscriptItem] -> [Message]
transcriptToMessages = dialogueToMessages

-- | Per-run interpreter environment: the TUI's live model selection (changed
-- via @/model@) overrides the model captured in the startup environment. The
-- update is a snapshot, so a run already in flight keeps the model it started
-- with and the next run picks up the selection.
runEnvForModel :: Text -> IOEnv -> IOEnv
runEnvForModel model ioEnv = ioEnv { ioModel = model }

postWorkerEvent :: BChan TuiEvent -> Int -> Checkpoint -> WorkerEvent -> IO ()
postWorkerEvent events runId checkpoint event = do
  writeBChan events (EvWorker runId event)
  case event of
    WorkerCheckpoint{} -> do
      save <- atomically (takeTMVar (checkpointWrite checkpoint))
      result <- trySync save
      atomically (putTMVar (checkpointResult checkpoint) result)
      writeBChan events (EvWorker runId WorkerCheckpointWritten)
      atomically (takeTMVar (checkpointApplied checkpoint))
      either (ioError . userError . ("Goal checkpoint failed: " <>) . show) pure result
    _ -> pure ()

prepareWorkerPrompt :: IOEnv -> Bool -> Text -> IO (Either Text Text)
prepareWorkerPrompt runEnv expand prompt =
  either (Left . T.pack . show) Right <$> trySync expandPrompt
  where
    expandPrompt
      | expand = currentIOWorkspace runEnv >>= flip expandSlashInvokedPrompt prompt
      | otherwise = pure prompt

emitExternalEvent :: IORef (Maybe Text) -> (AgentEvent -> IO ()) -> AgentEvent -> IO ()
emitExternalEvent pending emit = \case
  EvDone{} -> pure ()
  EvError{} -> pure ()
  EvLLMResponse answer calls usage ->
    writeIORef pending Nothing >> emit (EvLLMResponse answer (map markAcpCall calls) usage)
  ev -> writeIORef pending Nothing >> emit ev

runExternalAgentWorker
  :: TuiState -> IOEnv -> AntigravityRuntime -> IORef (Maybe Text)
  -> Bool -> Text -> (AgentEvent -> IO ()) -> (Maybe [Message] -> AgentEvent -> IO ()) -> IO ()
runExternalAgentWorker state runEnv agentRuntime pending expand prompt emit finish =
  case activeTuiGoal state of
    Just _ -> finish Nothing (EvError "This external tool runner does not support /goal.")
    Nothing -> prepareWorkerPrompt runEnv expand prompt >>= \case
      Left err -> finish Nothing (EvError err)
      Right finalPrompt -> do
        context <- readIORef pending
        res <- trySync (runAntigravityTurnWithContext agentRuntime runEnv (emitExternalEvent pending emit) context finalPrompt)
        case res of
          Left _ -> finish Nothing (EvError "The external agent turn failed.")
          Right turnRes -> do
            unless (atrStopReason turnRes == "error") $
              writeIORef pending Nothing
            finish (Just (tsConversation state ++ map markAcpMessage (atrMessages turnRes)))
              (runOutcomeEvent (runOutcome (atrResult turnRes) Nothing))

runHachAgentWorker
  :: TuiRuntime -> TuiState -> IOEnv -> Text -> Bool -> Text
  -> (WorkerEvent -> IO ()) -> TVar Bool -> AgentAlgebra IO -> (Maybe [Message] -> AgentEvent -> IO ()) -> IO ()
runHachAgentWorker TuiRuntime{..} state runEnv systemPrompt expand prompt post detached algebra finish = do
  let goal = activeTuiGoal state
  blocked <- maybe (pure Nothing) (const (checkGoalAvailability runEnv)) goal
  case blocked of
    Just reason -> finish Nothing (EvError reason)
    Nothing -> prepareWorkerPrompt runEnv expand prompt >>= \case
      Left err -> finish Nothing (EvError err)
      Right finalPrompt -> do
        let config = (goalAgentConfig runEnv systemPrompt (tsMaxTurns state) rtBudget)
              { cfgAutoCompactLimit = tsAutoCompactLimit state }
            priorHistory = tsConversation state
        case goal of
          Nothing -> runAgentWorker (ioToolProfile runEnv) algebra config finalPrompt priorHistory finish
          Just gs -> do
            cap <- goalBlockCap
            runLiveGoal (ioToolProfile runEnv) post detached algebra config cap gs finalPrompt priorHistory

triggerAgentRun :: TuiRuntime -> TuiState -> Bool -> Text -> IO ()
triggerAgentRun runtime@TuiRuntime{..} state expand prompt = case tsRunState state of
  RunIdle _ -> pure ()
  RunActive runId -> do
    takeWorker runtime >>= interruptWorker . fmap workerThread
    route <- readIORef rtRoute
    let env = routeEnv route
    replay <- readIORef (ioPlanReplay env) >>= newIORef
    gate <- newPermissionGate
    detached <- newTVarIO False
    checkpoint <- Checkpoint <$> newEmptyTMVarIO <*> newEmptyTMVarIO <*> newEmptyTMVarIO
    mTelemetryEpoch <- traverse currentTelemetryEpoch (ioUsageTelemetry env)
    let post = postWorkerEvent rtEvents runId checkpoint
        emit = post . WorkerAgent
        finish history event = post (WorkerFinished history event)
        runEnv = env
          { ioResolveAsk = resolveAskWithGate gate emit
          , ioPlanReplay = replay
          , ioTelemetryEpoch = mTelemetryEpoch
          }
        asyncHookFailure = writeBChan rtEvents (EvAsyncPreToolHookFailure (tsSessionEpoch state) (tsModelEpoch state))
        algebra = liveAlgebra (not <$> readTVarIO detached) emit asyncHookFailure runEnv
    worker <- async $ case route of
      ExternalRoute _ agentRuntime pending ->
        runExternalAgentWorker state runEnv agentRuntime pending expand prompt emit finish
      HachRoute _ systemPrompt ->
        runHachAgentWorker runtime state runEnv systemPrompt expand prompt post detached algebra finish
    atomically $ writeTVar rtWorker (Just (TuiWorker runId worker runEnv gate detached checkpoint))

runLiveGoal
  :: ToolProfile -> (WorkerEvent -> IO ()) -> TVar Bool -> AgentAlgebra IO -> AgentConfig
  -> Int -> GoalState -> Text -> [Message] -> IO ()
runLiveGoal profile post detached algebra config cap goal prompt priorHistory = do
  -- Release notices with the continuation, the resolved verdict, or the final idle state.
  notices <- newIORef []
  let defer event = modifyIORef' notices (event :)
      flush = atomicModifyIORef' notices (\events -> ([], reverse events))
      stopEvaluation = atomically (readTVar detached >>= check)
      sessionAlgebra = algebra
        { interpGoalAttached = not <$> readTVarIO detached
        , interpLog = \event -> case event of
            EvGoalMessage{} -> defer event
            EvGoalCheckpoint gs history _
              | gsStatus gs == GoalActive -> post (WorkerCheckpoint history)
              | otherwise -> flush >>= post . WorkerGoalResolved gs history
            EvGoalUpdated gs | gsStatus gs /= GoalActive -> pure ()
            EvGoalUpdated{} -> do
              pending <- readIORef notices
              if null pending then interpLog algebra event else defer event
            EvTurnStart{} -> do
              flush >>= mapM_ (interpLog algebra)
              interpLog algebra event
            _ -> interpLog algebra event
        , interpEvaluate = \condition history -> do
            stopped <- readTVarIO detached
            let interrupted = GoalEvaluatorError "Goal no longer active" Nothing
            if stopped then pure interrupted else do
              result <- race stopEvaluation (interpEvaluate algebra condition history)
              pure (fromRight interrupted result)
        }
  runGoalFrom profile sessionAlgebra config cap goal prompt priorHistory $ \history event -> do
    pending <- flush
    post (WorkerGoalFinished pending history event)

-- | Construct the 'AgentConfig' for a goal-directed run in the TUI. The model
-- comes from the run environment, so callers route it through 'runEnvForModel'
-- to honour the TUI's live @/model@ selection.
goalAgentConfig :: IOEnv -> Text -> Maybe Int -> Maybe Double -> AgentConfig
goalAgentConfig ioEnv sysPrompt mMaxTurns mMaxBudgetUsd = AgentConfig
  { cfgModel        = ioModel ioEnv
  , cfgSystemPrompt = Just sysPrompt
  , cfgMaxTurns     = mMaxTurns
  , cfgMaxBudgetUsd = mMaxBudgetUsd
  , cfgAutoCompactLimit = Nothing
  }

-- | Post a finished run to the TUI: its final history, then its terminal
-- event. The run's spend is not posted here: the TUI records each billed
-- request's cost from its usage event, so an interrupted run's spend is kept.
emitRunEnd :: BChan TuiEvent -> [Message] -> AgentEvent -> IO ()
emitRunEnd eventChan history event = do
  writeBChan eventChan (EvConversation history)
  writeBChan eventChan (EvHarness event)

-- | Only a completed fold can supply new canonical history. After an exception
-- the TUI keeps its previous checkpoint, not the worker's speculative display.
runAgentWorker
  :: ToolProfile
  -> AgentAlgebra IO
  -> AgentConfig
  -> Text
  -> [Message]
  -> (Maybe [Message] -> AgentEvent -> IO ())
  -> IO ()
runAgentWorker profile algebra agentConfig prompt priorHistory emit = do
  let sysPrompt = fromMaybe "" (cfgSystemPrompt agentConfig)
      initHistory = buildSessionHistory sysPrompt (Just priorHistory) prompt
  res <- trySync (foldAgentProgram algebra (agentLoop agentConfig (toolsForProfile profile) initHistory))
  case res of
    Left (ex :: SomeException) ->
      emit Nothing (EvError (T.pack (show ex)))
    Right (result, finalHistory, _spent) ->
      emit (Just finalHistory) (runOutcomeEvent (runOutcome result Nothing))

-- | Execute a goal-directed agent run using the given algebra and emit events.
runGoalWorker
  :: AgentAlgebra IO
  -> AgentConfig
  -> Text
  -> [Message]
  -> (AgentEvent -> IO ())
  -> IO ()
runGoalWorker algebra agentConfig condition priorHistory emitEvent =
  runGoalWorkerWithHistory StandardTools algebra agentConfig condition priorHistory (\_ event -> emitEvent event)

-- | Goal worker variant that returns the run's canonical history before its
-- terminal event so the TUI can save and resume the exact model conversation.
runGoalWorkerWithHistory
  :: ToolProfile
  -> AgentAlgebra IO
  -> AgentConfig
  -> Text
  -> [Message]
  -> ([Message] -> AgentEvent -> IO ())
  -> IO ()
runGoalWorkerWithHistory profile algebra agentConfig condition priorHistory emit = do
  cap <- goalBlockCap
  runGoalFrom profile algebra agentConfig cap (initialGoalState condition) (goalKickoff condition) priorHistory $ \history event ->
    emit (fromMaybe priorHistory history) event

runGoalFrom
  :: ToolProfile
  -> AgentAlgebra IO
  -> AgentConfig
  -> Int
  -> GoalState
  -> Text
  -> [Message]
  -> (Maybe [Message] -> AgentEvent -> IO ())
  -> IO ()
runGoalFrom profile algebra config cap goal prompt priorHistory emit = do
  let sysPrompt = fromMaybe "" (cfgSystemPrompt config)
      initHistory = buildSessionHistory sysPrompt (Just priorHistory) prompt
  res <- trySync $
    foldAgentProgram algebra (goalLoopFrom config (toolsForProfile profile) goal cap initHistory)
  case res of
    Left ex -> emit Nothing (EvError (T.pack (show ex)))
    Right (result, finalHistory, finalGoal, _) -> do
      attached <- interpGoalAttached algebra
      let outcome = runOutcome result (if attached then Just finalGoal else Nothing)
      emit (Just finalHistory) (runOutcomeEvent outcome)

-- | Map a run result to a terminal TUI event. Goal verdicts are separate notices.
runOutcomeEvent :: RunOutcome -> AgentEvent
runOutcomeEvent outcome = case outcome of
  RunSucceeded ans -> EvDone ans
  _                -> EvError (renderRunOutcome outcome)

data TransitionFacts = TransitionFacts
  { tfOldGoal       :: !(Maybe Text)
  , tfNewGoal       :: !(Maybe Text)
  , tfCleared       :: !Bool
  , tfInterrupted   :: !Bool
  , tfDetached      :: !Bool
  , tfGoalSaved     :: !Bool
  , tfShouldPersist :: !Bool
  }

runEndedWithSpend :: TuiState -> TuiState -> Bool
runEndedWithSpend prev next = case (tsRunState prev, tsRunState next) of
  (RunActive _, RunIdle _) -> tsIncurredSpendUsd next > 0
  _ -> False

shouldSaveGoalTransition :: Maybe Text -> Maybe Text -> Bool -> Bool -> Bool
shouldSaveGoalTransition oldGoal newGoal interrupted detached =
  resolved || (interrupted && isJust newGoal)
  where
    resolved = isJust oldGoal && isNothing newGoal && not interrupted && not detached

shouldPersistTransition :: Bool -> Bool -> TuiState -> TuiState -> Bool
shouldPersistTransition alreadySaved goalSaved prev next =
  not alreadySaved && not goalSaved
    && (tsConversation next /= tsConversation prev || runEndedWithSpend prev next)

analyzeTransition :: Bool -> TuiState -> TuiState -> [TuiAction] -> TransitionFacts
analyzeTransition alreadySaved prev next actions = TransitionFacts
  { tfOldGoal = oldGoal
  , tfNewGoal = newGoal
  , tfCleared = tsSessionEpoch next /= tsSessionEpoch prev
  , tfInterrupted = interrupted
  , tfDetached = detached
  , tfGoalSaved = goalSaved
  , tfShouldPersist = shouldPersistTransition alreadySaved goalSaved prev next
  }
  where
    oldGoal = gsCondition <$> activeTuiGoal prev
    newGoal = gsCondition <$> activeTuiGoal next
    interrupted = ActionCancelAgent `elem` actions && isJust oldGoal
    detached = ActionDetachGoal `elem` actions
    goalSaved = shouldSaveGoalTransition oldGoal newGoal interrupted detached

recordTransitionCompaction :: TuiRuntime -> TuiState -> TuiState -> EventM Name TuiState ()
recordTransitionCompaction runtime prev next =
  when (tsManualCompactions next /= tsManualCompactions prev) $
    forM_ (ioUsageTelemetry (rtEnv runtime)) $ \sink -> do
      curEnv <- liftIO (routeEnv <$> readIORef (rtRoute runtime))
      liftIO (recordManualCompaction sink (interfaceName (icInterface (ioConnection curEnv))) (tsModelName next))

syncTransitionSession
  :: TuiRuntime -> TransitionFacts -> TuiState -> TuiState -> [TuiAction] -> EventM Name TuiState (Maybe Text)
syncTransitionSession runtime facts prev next actions = do
  when (tfDetached facts) (liftIO (detachWorkerGoal runtime))
  when (tfCleared facts && ActionCancelAgent `elem` actions) (liftIO (cancelActiveAgent runtime))
  if tfCleared facts
    then do
      forM_ (ioUsageTelemetry (rtEnv runtime)) (liftIO . resetPendingCompaction)
      liftIO (cancelCatalogProbe runtime >> rtRotateSession runtime prev)
    else do
      persistUnrotatedSession runtime facts next
      pure Nothing

persistUnrotatedSession :: TuiRuntime -> TransitionFacts -> TuiState -> EventM Name TuiState ()
persistUnrotatedSession runtime facts next = liftIO $ do
  when (tfGoalSaved facts) (rtSaveSession runtime next)
  when (tfShouldPersist facts) (rtPersistSession runtime next)
  when (tfOldGoal facts /= tfNewGoal facts || tfInterrupted facts) (rtSaveGoal runtime (tfNewGoal facts))

syncClearedSession :: TuiRuntime -> Maybe Text -> EventM Name TuiState ()
syncClearedSession runtime mRotateErr = do
  modify (\st -> st { tsCatalogGeneration = tsCatalogGeneration st + 1, tsDiscoveringModels = False })
  route <- liftIO (readIORef (rtRoute runtime))
  case (route, mRotateErr) of
    (ExternalRoute env agent pending, Nothing) -> do
      (model, models) <- liftIO (currentExternalModelCatalog agent)
      let iface = icInterface (ioConnection env)
      liftIO (writeIORef (rtRoute runtime) (ExternalRoute env { ioModel = model } agent pending))
      modify (\st -> st
        { tsModelName = model
        , tsModelCatalogs = Map.insert iface (simpleCatalog iface models) (tsModelCatalogs st)
        })
    (_, Just _) -> liftIO (ioError (userError "Could not reset the external agent session."))
    _ -> pure ()

selectedToolExpanded :: TuiState -> Maybe Bool
selectedToolExpanded state = do
  let transcript = tsTranscript state
  index <- transcriptToolItemIndex (tsSelectedToolIndex state) transcript
  TiToolCard card <- Seq.lookup index (trItems transcript)
  pure (tcExpanded card)

isToolSelectionTransition :: TuiState -> TuiState -> Bool
isToolSelectionTransition prev next =
  tsTranscriptScrollMode next == FollowSelectedTool &&
    (tsTranscriptScrollMode prev /= FollowSelectedTool
      || tsSelectedToolIndex prev /= tsSelectedToolIndex next
      || toggled)
  where
    toggled = trVersion (tsTranscript prev) /= trVersion (tsTranscript next)
           && selectedToolExpanded prev /= selectedToolExpanded next

syncTranscriptWindow :: Bool -> Bool -> TuiState -> TuiState -> EventM Name TuiState ()
syncTranscriptWindow entering selecting prev next =
  when (entering || selecting) $ do
    vty <- getVtyHandle
    (_, height) <- liftIO (Vty.displayBounds (Vty.outputIface vty))
    let TranscriptWindow start previousSize = transcriptWindow height prev
        -- Reserve space for worker output beyond the tail we just left.
        size = if entering then 2 * previousSize else previousSize
        window = revealSelectedToolWindow height next (TranscriptWindow start size)
    modify (\state -> state { tsHistoryWindow = window })
    when (twStart window /= start) $
      vScrollToBeginning (viewportScroll VpTranscript)

resetOverlayViewports :: TuiState -> TuiState -> EventM Name TuiState ()
resetOverlayViewports prev next = do
  -- A new worker can reuse an ask ID while Brick still has its old offset.
  case (tsPendingAsk prev, tsPendingAsk next) of
    (Nothing, Just prompt) -> vScrollToBeginning (viewportScroll (VpApproval (ppId prompt)))
    _ -> pure ()
  when (tsShowHelp next && not (tsShowHelp prev)) $
    vScrollToBeginning (viewportScroll VpHelp)

runTransitionAction :: TuiRuntime -> Bool -> Bool -> TranscriptScrollMode -> TuiAction -> EventM Name TuiState ()
runTransitionAction runtime cleared selecting prevMode = \case
  ActionDetachGoal -> pure ()
  ActionCancelAgent | cleared -> pure ()
  ActionScrollTranscript _ | selecting -> pure () -- The selected card requests visibility.
  action -> runTuiAction runtime prevMode action

transcriptCacheInvalidated :: TuiState -> TuiState -> Bool
transcriptCacheInvalidated prev final =
  or
    [ trVersion (tsTranscript final) /= trVersion (tsTranscript prev)
    , tsStreamingReply final /= tsStreamingReply prev
    , tsFocus final /= tsFocus prev
    , tsSelectedToolIndex final /= tsSelectedToolIndex prev
    , tsTranscriptScrollMode final /= tsTranscriptScrollMode prev
    , tsHistoryWindow final /= tsHistoryWindow prev
    , tsStatus final /= tsStatus prev
    , tsActiveTheme final /= tsActiveTheme prev
    ]

applyTransition :: TuiRuntime -> Bool -> TuiState -> TuiState -> [TuiAction] -> EventM Name TuiState ()
applyTransition runtime alreadySaved prev next actions = do
  let facts = analyzeTransition alreadySaved prev next actions
      entering = tsTranscriptScrollMode prev == FollowTail && tsTranscriptScrollMode next /= FollowTail
      selecting = isToolSelectionTransition prev next
  recordTransitionCompaction runtime prev next
  mRotateErr <- syncTransitionSession runtime facts prev next actions
  put next { tsHistoryWindowOrigin = Nothing }
  when (tfCleared facts) (syncClearedSession runtime mRotateErr)
  syncTranscriptWindow entering selecting prev next
  resetOverlayViewports prev next
  mapM_ (runTransitionAction runtime (tfCleared facts) selecting (tsTranscriptScrollMode prev)) actions
  final <- get
  when (transcriptCacheInvalidated prev final) (invalidateCacheEntry VpTranscriptCache)

resizeInput :: Int -> TuiState -> TuiState
resizeInput cols state = state { tsInputBuffer = resizePrompt (promptWrapWidth cols) (tsInputBuffer state) }

-- | Handle Brick UI events.
handleBrickEvent :: TuiRuntime -> BrickEvent Name TuiEvent -> EventM Name TuiState ()
handleBrickEvent runtime = \case
  AppEvent event -> dispatchTuiEvent runtime event
  MouseDown LatestButton Vty.BLeft [] _ -> dispatchTuiEvent runtime (EvUserKey KeyLatest)
  VtyEvent (Vty.EvResize cols height) -> handleResizeEvent cols height
  event -> do
    state <- get
    mapM_ (dispatchTuiEvent runtime . EvUserKey) (brickToUserKey state event)

handleResizeEvent :: Int -> Int -> EventM Name TuiState ()
handleResizeEvent cols height = do
  invalidateCacheEntry VpTranscriptCache
  modify $ \state -> state
    { tsHistoryWindowOrigin = Nothing
    , tsHistoryWindow = transcriptWindow height state
    }
  state <- get
  put (resizeInput cols state)
  when (tsShowHelp state) (vScrollToBeginning (viewportScroll VpHelp))

dispatchTuiEvent :: TuiRuntime -> TuiEvent -> EventM Name TuiState ()
dispatchTuiEvent runtime (EvWorker runId WorkerCheckpointWritten) =
  flushWrittenCheckpoint runtime runId
dispatchTuiEvent runtime event = do
  prev <- get
  releaseFinishedWorker runtime prev event
  (next, actions) <- reduceTuiEvent prev event
  applyEventOutcome runtime prev next event actions

flushWrittenCheckpoint :: TuiRuntime -> Int -> EventM Name TuiState ()
flushWrittenCheckpoint runtime runId = do
  pending <- liftIO (readIORef (rtCheckpoint runtime))
  forM_ pending $ \checkpoint@(PendingCheckpoint generation _ _) ->
    when (generation == runId) (finishCheckpoint runtime checkpoint)

takeMatchingWorker :: TVar (Maybe TuiWorker) -> Int -> STM (Maybe TuiWorker)
takeMatchingWorker workerVar generation = do
  current <- readTVar workerVar
  case current of
    Just w | workerGenerationId w == generation ->
      writeTVar workerVar Nothing >> pure current
    _ -> pure Nothing

releaseFinishedWorker :: TuiRuntime -> TuiState -> TuiEvent -> EventM Name TuiState ()
releaseFinishedWorker runtime prev = \case
  EvWorker generation terminal
    | tsRunState prev == RunActive generation
    , Just committed <- terminalHistory terminal -> liftIO $ do
        worker <- atomically (takeMatchingWorker (rtWorker runtime) generation)
        when committed $ forM_ worker $ \w -> do
          route <- readIORef (rtRoute runtime)
          readIORef (ioPlanReplay (workerEnv w)) >>= writeIORef (ioPlanReplay (routeEnv route))
  _ -> pure ()

reduceTuiEvent :: TuiState -> TuiEvent -> EventM Name TuiState (TuiState, [TuiAction])
reduceTuiEvent prev event = case (event, activeTuiGoal prev) of
  (EvWorker _ WorkerGoalResolved{}, _) -> pure (updateTui event prev)
  (_, Nothing) -> pure (updateTui event prev)
  (_, Just goal) -> do
    now <- liftIO getMonotonicTime
    pure (updateTui event prev { tsGoalState = Just (goalStateAt now goal) })

applyEventOutcome :: TuiRuntime -> TuiState -> TuiState -> TuiEvent -> [TuiAction] -> EventM Name TuiState ()
applyEventOutcome runtime prev next event actions = do
  pending <- liftIO (readIORef (rtCheckpoint runtime))
  case (event, pending) of
    (_, Just checkpoint) | ordersSession prev next event actions ->
      finishCheckpoint runtime checkpoint >> dispatchTuiEvent runtime event
    (EvWorker runId (WorkerCheckpoint history), Nothing)
      | tsRunState next == RunActive runId ->
          liftIO (queueWorkerCheckpoint runtime runId history next)
    _ -> commitEventTransition runtime prev next event actions

queueWorkerCheckpoint :: TuiRuntime -> Int -> [Message] -> TuiState -> IO ()
queueWorkerCheckpoint runtime runId history next = do
  worker <- readTVarIO (rtWorker runtime)
  forM_ worker $ \w -> do
    let checkpoint = workerCheckpoint w
    rtCommitSessionRoute runtime
    writeIORef (rtCheckpoint runtime) (Just (PendingCheckpoint runId history checkpoint))
    atomically (putTMVar (checkpointWrite checkpoint) (rtSaveSession runtime next))

commitEventTransition :: TuiRuntime -> TuiState -> TuiState -> TuiEvent -> [TuiAction] -> EventM Name TuiState ()
commitEventTransition runtime prev next event actions
  | ActionDetachGoal `elem` actions, tsConversation prev /= tsConversation next = do
      saved <- liftIO (tryIOError (rtSaveSession runtime next))
      case saved of
        Right () -> applyTransition runtime True prev next actions
        Left err ->
          applyTransition runtime True prev
            (appendNotice ("Goal checkpoint failed: " <> T.pack (show err)) prev) []
  | otherwise = do
      when (shouldCommitSessionRoute prev next event actions) $
        liftIO (rtCommitSessionRoute runtime)
      applyTransition runtime False prev next actions

shouldCommitSessionRoute :: TuiState -> TuiState -> TuiEvent -> [TuiAction] -> Bool
shouldCommitSessionRoute prev next event actions =
  and
    [ commitsNewHistory event actions
    , tsSessionEpoch prev == tsSessionEpoch next
    , tsConversation prev /= tsConversation next
    , storedDialogue prev /= storedDialogue next
    ]

storedDialogue :: TuiState -> [Message]
storedDialogue = cleanHistoryForSession . filter isDialogue . tsConversation
  where
    isDialogue SystemMsg{} = False
    isDialogue _ = True

commitsNewHistory :: TuiEvent -> [TuiAction] -> Bool
commitsNewHistory (EvWorker _ _) _ = True
commitsNewHistory _ actions = ActionCancelAgent `elem` actions

terminalHistory :: WorkerEvent -> Maybe Bool
terminalHistory (WorkerFinished history _) = Just (isJust history)
terminalHistory (WorkerGoalFinished _ history _) = Just (isJust history)
terminalHistory _ = Nothing

finishCheckpoint :: TuiRuntime -> PendingCheckpoint -> EventM Name TuiState ()
finishCheckpoint runtime (PendingCheckpoint runId history Checkpoint{..}) = do
  result <- liftIO (atomically (takeTMVar checkpointResult))
  case result of
    Right () -> do
      prev <- get
      let (next, actions) = updateTui (EvWorker runId (WorkerCheckpoint history)) prev
      applyTransition runtime True prev next actions
    Left _ -> pure ()
  liftIO $ do
    writeIORef (rtCheckpoint runtime) Nothing
    atomically (putTMVar checkpointApplied ())

-- Submissions can replace history or switch goals. Apply the checkpoint
-- first so they see the same history as they would after a synchronous save.
ordersSession :: TuiState -> TuiState -> TuiEvent -> [TuiAction] -> Bool
ordersSession prev next _ _ | tsSessionEpoch next /= tsSessionEpoch prev = True
ordersSession state _ (EvUserKey KeyEnter) _ = tsFocus state == FocusInput
ordersSession _ _ EvSubmit{} _ = True
ordersSession _ _ _ actions = any (`elem` actions) [ActionCancelAgent, ActionQuit]
