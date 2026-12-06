{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.TUI.App
  ( runTui
  , runTuiWithExternalAgent
  , runTuiWithAntigravity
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
  , cancelAntigravityTurn
  , currentExternalModelCatalog
  , currentAntigravitySessionId
  , rotateAntigravitySession
  , runAntigravityTurn
  , setAntigravityModel
  )
import Hach.Clipboard (copyToClipboard)
import Hach.Core
import Hach.CLI (renderRunOutcome)
import Hach.Env (loadProfilePrompt)
import Hach.Git (getGitDiff)
import Hach.Inference
  ( InferenceConnection(icInterface)
  , ProviderCapabilities(..)
  , connectionCostPolicy
  , fetchOpenRouterModels
  , interfaceName
  , providerCapabilities
  )
import Hach.Interpreter.IO
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import Hach.Skills (discoverSkills, expandSlashInvokedPrompt)
import Hach.Sessions
  ( SessionDestination
  , buildSessionHistory
  , checkpointRunSession
  , cleanHistoryForSession
  , generateSessionId
  , saveRunSession
  , saveSessionAcpId
  , saveSessionGoal
  )
import Hach.Settings (goalUnavailable)
import Hach.TUI.Conversation
  ( cancelledToolCallPlaceholder
  , messagesToTranscriptItems
  , transcriptItemsToMessages
  )
import Hach.Tools
import Hach.TUI.Prompt (resizePrompt)
import Hach.TUI.State
import Hach.TUI.Terminal (buildTuiVty)
import Hach.TUI.Types
import Hach.TUI.UI
import Hach.Types
import Hach.UsageTelemetry (currentTelemetryEpoch, recordManualCompaction, resetPendingCompaction)
import Brick
import Brick.BChan (BChan, newBChan, writeBChan)
import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (Async, async, cancel, race, withAsync)
import Control.Concurrent.STM
  ( TMVar
  , TVar
  , atomically
  , check
  , newEmptyTMVarIO
  , newTVarIO
  , putTMVar
  , readTVar
  , retry
  , takeTMVar
  , tryTakeTMVar
  , writeTVar
  )
import Control.Exception (SomeException, bracket, finally)
import Hach.Exception (trySync)
import Control.Monad (forM_, forever, void, when)
import System.IO (hPutStrLn, stderr)
import System.IO.Error (catchIOError, tryIOError)
import System.Timeout (timeout)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Clock (getMonotonicTime)
import qualified Graphics.Vty as Vty
import Lens.Micro ((^.))

-- | Convert Vty events to abstracted 'UserKey's.
vtyToUserKey :: Vty.Event -> Maybe UserKey
vtyToUserKey = \case
  Vty.EvKey (Vty.KChar 'j') [Vty.MCtrl] -> Just (KeyChar '\n')
  Vty.EvKey (Vty.KChar 'q') [Vty.MCtrl] -> Just (KeyCtrl 'q')
  Vty.EvKey (Vty.KChar 'c') [Vty.MCtrl] -> Just (KeyCtrl 'c')
  Vty.EvKey (Vty.KChar 'u') [Vty.MCtrl] -> Just (KeyCtrl 'u')
  Vty.EvKey (Vty.KChar '\t') []        -> Just KeyTab
  Vty.EvKey (Vty.KChar '\t') [Vty.MShift] -> Just KeyBackTab
  Vty.EvKey Vty.KBackTab _             -> Just KeyBackTab
  Vty.EvKey Vty.KEnter []              -> Just KeyEnter
  Vty.EvKey Vty.KBS []                 -> Just KeyBackspace
  Vty.EvKey Vty.KBS [m] | m `elem` [Vty.MMeta, Vty.MAlt] -> Just KeyWordBackspace
  Vty.EvKey Vty.KDel []                -> Just KeyDelete
  Vty.EvKey Vty.KEsc []                -> Just KeyEsc
  Vty.EvKey Vty.KUp []                 -> Just KeyUp
  Vty.EvKey Vty.KDown []               -> Just KeyDown
  Vty.EvKey Vty.KLeft []               -> Just KeyLeft
  Vty.EvKey Vty.KRight []              -> Just KeyRight
  Vty.EvKey key [m] | m `elem` [Vty.MMeta, Vty.MAlt]
    , key `elem` [Vty.KLeft, Vty.KChar 'b'] -> Just KeyWordLeft
  Vty.EvKey key [m] | m `elem` [Vty.MMeta, Vty.MAlt]
    , key `elem` [Vty.KRight, Vty.KChar 'f'] -> Just KeyWordRight
  Vty.EvKey Vty.KHome []               -> Just KeyHome
  Vty.EvKey Vty.KEnd []                -> Just KeyEnd
  Vty.EvKey Vty.KPageUp _              -> Just KeyPageUp
  Vty.EvKey Vty.KPageDown _            -> Just KeyPageDown
  Vty.EvMouseDown _ _ Vty.BScrollUp _  -> Just KeyScrollUp
  Vty.EvMouseDown _ _ Vty.BScrollDown _-> Just KeyScrollDown
  Vty.EvKey (Vty.KFun 1) []            -> Just KeyF1
  Vty.EvKey (Vty.KChar c) []           -> Just (KeyChar c)
  _                                    -> Nothing

-- | Brick wraps wheel input over viewports in 'MouseDown', while input
-- outside those regions remains a raw 'VtyEvent'. Handle both forms.
brickToUserKey :: BrickEvent n e -> Maybe UserKey
brickToUserKey = \case
  VtyEvent event -> vtyToUserKey event
  MouseDown _ Vty.BScrollUp _ _ -> Just KeyScrollUp
  MouseDown _ Vty.BScrollDown _ _ -> Just KeyScrollDown
  _ -> Nothing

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
  reply <- newEmptyTMVarIO
  pure (PermissionGate nextId pending reply)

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
  mapM_ cancelAntigravityTurn (rtExternalAgent runtime)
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
tuiAlgebra chan = liveAlgebra (pure True) (writeBChan chan . EvHarness)

liveAlgebra :: IO Bool -> (AgentEvent -> IO ()) -> IOEnv -> AgentAlgebra IO
liveAlgebra goalAttached emit env = (ioAlgebraWithLog forward env)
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
  { workerThread :: !(Async ())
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
  }

data TuiRuntime = TuiRuntime
  { rtEvents :: !(BChan TuiEvent)
  , rtWorker :: !(TVar (Maybe TuiWorker))
  , rtCheckpoint :: !(IORef (Maybe PendingCheckpoint))
  , rtEnv :: !IOEnv
  , rtExternalAgent :: !(Maybe AntigravityRuntime)
  , rtSystemPrompt :: !Text
  , rtBudget :: !(Maybe Double)
  , rtAutoCompactLimit :: !(Maybe Int)
  , rtSaveGoal :: !(Maybe Text -> IO ())
  , rtSaveSession :: !(TuiState -> IO ())
  , rtPersistSession :: !(TuiState -> IO ())
  , rtRotateSession :: !(TuiState -> IO (Maybe Text))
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
runTuiAction runtime@TuiRuntime{rtEnv = ioEnv} prevMode = \case
  ActionInitializeProject -> do
    result <- liftIO (initializeProjectWorkspace ioEnv)
    modify (applyProjectInitializationResult result)
  ActionShowDiff -> do
    diff <- liftIO (currentIOWorkspace ioEnv >>= getGitDiff)
    modify (applySlashCommandResult (DiffResult diff))
  ActionListTasks -> do
    tasks <- liftIO (currentIOWorkspace ioEnv >>= executeTaskList)
    modify (applySlashCommandResult (TaskListResult (toolResultToText tasks)))
  ActionCopyToClipboard text -> do
    copied <- liftIO (copyToClipboard text)
    modify (applySlashCommandResult (ClipboardResult (T.length text <$ copied)))
  ActionReloadSkills -> do
    reloaded <- liftIO (reloadSkills ioEnv)
    modify (applySlashCommandResult reloaded)
  ActionQuit -> halt
  ActionSetPermissionMode mode ->
    liftIO (setIOPermissionMode ioEnv mode)
  ActionRespondPermission askId approved -> liftIO $ do
    worker <- atomically (readTVar (rtWorker runtime))
    forM_ worker $ \w -> void (respondPermission (workerPermission w) askId approved)
  ActionSetExternalModel modelId ->
    forM_ (rtExternalAgent runtime) $ \agentRuntime -> do
      mWorker <- liftIO (atomically (readTVar (rtWorker runtime)))
      state <- get
      let owner = pcToolOwner (tsProviderCaps state)
      case mWorker of
        Nothing -> do
          res <- liftIO (setAntigravityModel agentRuntime modelId)
          case res of
            Right model | owner == ExternalAgentTools GrokAgent ->
              modify (\st -> (appendNotice ("Model switched to: " <> model) st) { tsModelName = model })
            Right _ -> pure ()
            Left err -> modify (appendNotice ("Model switch failed: " <> err))
        Just _ | owner == ExternalAgentTools GrokAgent ->
          modify (appendNotice "Wait for the current turn to finish before switching models.")
        Just _ ->
          liftIO (void (async (void (setAntigravityModel agentRuntime modelId))))
  ActionDetachGoal -> liftIO (detachWorkerGoal runtime)
  ActionCancelAgent -> liftIO (cancelActiveAgent runtime)
  ActionRunAgent prompt -> startWorker True prompt
  ActionKickoffGoal prompt -> startWorker False prompt
  ActionSetGoal condition -> do
    blocked <- liftIO (checkGoalAvailability ioEnv)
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
  ActionScrollTranscript delta -> do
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
      Just (ScrollByRows rows)
        | Just vp <- scrollGeometry
        , let target = tvTop vp + rows
              -- Leave a full terminal of rows below the anchor for a shrinking draft.
              lastTop = tvContentHeight vp - size `div` 2
              newStart
                | target < 0 = max 0 (start - transcriptWindowStep)
                | rows > 0 && target > lastTop && not (tvIncludesTail vp) =
                    start + transcriptWindowStep
                | otherwise = start
        , newStart /= start ->
            put state { tsHistoryWindow = window { twStart = newStart }
                      , tsHistoryWindowOrigin = Just (TranscriptWindowOrigin start target) }
        | otherwise -> vScrollBy scroller rows
      Just ScrollToEnd -> vScrollToEnd scroller
      Nothing -> pure ()
  ActionScrollPermission askId delta ->
    vScrollBy (viewportScroll (VpApproval askId)) delta

  ActionScrollHelp delta ->
    vScrollBy (viewportScroll VpHelp) delta
  where
    startWorker expand prompt = do
      currentState <- get
      liftIO (triggerAgentRun runtime currentState expand prompt)

-- | Build the active system prompt for the TUI given workspace and optional custom appended prompt.
buildTuiSystemPrompt :: FilePath -> Maybe Text -> IO Text
buildTuiSystemPrompt workspace extra = fst <$> loadProfilePrompt StandardTools workspace extra

-- | Run the full modern TUI application.
runTui :: Bool -> IOEnv -> Maybe [Text] -> Maybe Text -> Maybe Int -> Maybe Double -> Maybe Int -> Maybe Text -> Maybe Text -> SessionDestination -> Text -> Maybe (SessionInfo, [Message]) -> Maybe Text -> IO ()
runTui = runTuiWithExternalAgent Nothing

runTuiWithAntigravity, runTuiWithExternalAgent :: Maybe AntigravityLaunch -> Bool -> IOEnv -> Maybe [Text] -> Maybe Text -> Maybe Int -> Maybe Double -> Maybe Int -> Maybe Text -> Maybe Text -> SessionDestination -> Text -> Maybe (SessionInfo, [Message]) -> Maybe Text -> IO ()
runTuiWithAntigravity = runTuiWithExternalAgent
runTuiWithExternalAgent externalLaunch mouseEnabled ioEnv planModels initialPrompt mMaxTurns mMaxBudgetUsd mAutoCompactLimit mAppendPrompt mTheme destination activeSid mLoadedSession mRestoredCondition = do
  eventChan <- newBChan 100
  workerVar <- newTVarIO Nothing
  checkpointRef <- newIORef Nothing
  sessionSlotRef <- newIORef (TuiSessionSlot activeSid (fmap fst mLoadedSession) 0)
  activeWorkspace <- currentIOWorkspace ioEnv
  skills <- discoverSkills activeWorkspace
  let caps = providerCapabilities (icInterface (ioConnection ioEnv))
      externalRuntime = fmap alRuntime externalLaunch
  (sysPrompt, instructions) <- case pcToolOwner caps of
    HachOwnedTools -> loadProfilePrompt (ioToolProfile ioEnv) activeWorkspace mAppendPrompt
    ExternalAgentTools _ -> pure ("", Nothing)
  initialMode <- currentIOPermissionMode ioEnv

  let loadedConversation = maybe [] snd mLoadedSession
      loadedTranscript = messagesToTranscriptItems loadedConversation
      loadedTurns = case mLoadedSession of
        Just (info, _) -> siTurns info
        Nothing        -> 0
  mModelLimits <- fetchOpenRouterModels (ioManager ioEnv) (ioConnection ioEnv)
  now <- getMonotonicTime
  let modelLimits = fromMaybe Map.empty mModelLimits
      baseState = (initialTuiState (ioModel ioEnv) mMaxTurns)
        { tsSkills = skills
        , tsPermissionMode = initialMode
        , tsTranscript = transcriptFromList loadedTranscript
        , tsConversation = loadedConversation
        , tsCurrentTurn = loadedTurns
        , tsTheme = mTheme
        , tsProjectInstructions = instructions
        , tsCostPolicy = connectionCostPolicy (ioConnection ioEnv)
        , tsModelLimits = modelLimits
        , tsPlanModels = planModels <|> fmap alAvailableModels externalLaunch
        , tsProviderCaps = caps
        }
      restoredState = case mRestoredCondition of
        Nothing -> baseState
        Just condition -> (appendNotice ("Goal restored: " <> condition) baseState)
          { tsGoalState = Just (goalStateAt now (initialGoalState condition)) }
      readyState = maybe restoredState (`appendNotice` restoredState) (pcStartupNotice caps)
      (startingState, initialActions) = initialTuiLaunch initialPrompt readyState
      saveWith writer state = do
        TuiSessionSlot{..} <- readIORef sessionSlotRef
        let slotSpend = max 0 (tsIncurredSpendUsd state - ssSpendBaselineUsd)
        writer destination ssId (ioConnection ioEnv) (tsModelName state) ssLoadedInfo slotSpend (tsConversation state)
        forM_ externalRuntime $ \agentRuntime ->
          when (pcToolOwner caps == ExternalAgentTools AntigravityAgent &&
                not (null (cleanHistoryForSession (tsConversation state)))) $ do
            acpSid <- currentAntigravitySessionId agentRuntime
            saveSessionAcpId destination ssId acpSid `catchIOError` \err ->
              hPutStrLn stderr ("ACP session sidecar save error: " <> show err)
      saveGoalForSlot active = do
        TuiSessionSlot{..} <- readIORef sessionSlotRef
        saveSessionGoal destination ssId active
      nextUniqueSessionId prevId = do
        candidate <- generateSessionId
        if candidate == prevId
          then threadDelay 1000 >> nextUniqueSessionId prevId
          else pure candidate
      rotateSession prevState = do
        saveWith saveRunSession prevState
        TuiSessionSlot{..} <- readIORef sessionSlotRef
        newSid <- nextUniqueSessionId ssId
        writeIORef sessionSlotRef (TuiSessionSlot newSid Nothing (tsIncurredSpendUsd prevState))
        case externalRuntime of
          Nothing -> pure Nothing
          Just agentRuntime -> either Just (const Nothing) <$> rotateAntigravitySession agentRuntime
      runtime = TuiRuntime eventChan workerVar checkpointRef ioEnv externalRuntime sysPrompt mMaxBudgetUsd mAutoCompactLimit
        saveGoalForSlot (saveWith checkpointRunSession) (saveWith saveRunSession) rotateSession

      app :: App TuiState TuiEvent Name
      app = App
        { appDraw         = drawUI
        , appChooseCursor = showFirstCursor
        , appHandleEvent  = handleBrickEvent runtime
        , appStartEvent   = do
            vty <- getVtyHandle
            let output = Vty.outputIface vty
            reporting <- liftIO $ Vty.getModeStatus output Vty.Mouse
            (cols, _) <- liftIO $ Vty.displayBounds output
            applyTransition runtime False restoredState
              (resizeInput cols startingState { tsMouseReporting = reporting }) initialActions
        , appAttrMap      = const tuiAttrMap
        }

  -- Vty's built-in width table under-measures the UI's double-width glyphs,
  -- which shifts everything drawn after them and breaks border alignment.
  installWideGlyphWidths

  let buildVty = buildTuiVty mouseEnabled
  finalState <- withAsync (forever (threadDelay 1000000 >> writeBChan eventChan EvGoalTick)) $ \_ ->
    bracket buildVty Vty.shutdown (\initialVty -> customMain initialVty buildVty (Just eventChan) app startingState)
      `finally` do
        mapM_ cancelAntigravityTurn externalRuntime
        takeWorker runtime >>= mapM_ (\w -> cancelPermissionAsk (workerPermission w) >> cancel (workerThread w))
  saveWith saveRunSession finalState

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

triggerAgentRun :: TuiRuntime -> TuiState -> Bool -> Text -> IO ()
triggerAgentRun runtime@TuiRuntime{..} state expand prompt = case tsRunState state of
  RunIdle _ -> pure ()
  RunActive runId -> do
    takeWorker runtime >>= interruptWorker . fmap workerThread
    gate <- newPermissionGate
    detached <- newTVarIO False
    checkpoint <- Checkpoint <$> newEmptyTMVarIO <*> newEmptyTMVarIO <*> newEmptyTMVarIO
    mTelemetryEpoch <- traverse currentTelemetryEpoch (ioUsageTelemetry rtEnv)
    let post event = do
          writeBChan rtEvents (EvWorker runId event)
          case event of
            WorkerCheckpoint{} -> do
              save <- atomically (takeTMVar (checkpointWrite checkpoint))
              result <- trySync save
              atomically (putTMVar (checkpointResult checkpoint) result)
              writeBChan rtEvents (EvWorker runId WorkerCheckpointWritten)
              atomically (takeTMVar (checkpointApplied checkpoint))
              either (ioError . userError . ("Goal checkpoint failed: " <>) . show) pure result
            _ -> pure ()
        emit = post . WorkerAgent
        runEnv = (runEnvForModel (tsModelName state) rtEnv)
          { ioResolveAsk = resolveAskWithGate gate emit
          , ioTelemetryEpoch = mTelemetryEpoch
          }
        algebra = liveAlgebra (not <$> atomically (readTVar detached)) emit runEnv
        config = (goalAgentConfig runEnv rtSystemPrompt (tsMaxTurns state) rtBudget)
          { cfgAutoCompactLimit = rtAutoCompactLimit }
        priorHistory = tsConversation state
        finish history event = post (WorkerFinished history event)
    worker <- async $ case rtExternalAgent of
      Just agentRuntime -> case activeTuiGoal state of
        Just _ -> finish Nothing (EvError "This external tool runner does not support /goal.")
        Nothing -> do
          prepared <- trySync $ if expand
            then currentIOWorkspace runEnv >>= flip expandSlashInvokedPrompt prompt
            else pure prompt
          case prepared of
            Left err -> finish Nothing (EvError (T.pack (show err)))
            Right finalPrompt -> do
              let emitNonTerminal = \case
                    EvDone{}  -> pure ()
                    EvError{} -> pure ()
                    ev        -> emit ev
              res <- trySync (runAntigravityTurn agentRuntime runEnv emitNonTerminal finalPrompt)
              case res of
                Left err -> finish Nothing (EvError (case pcToolOwner (tsProviderCaps state) of
                  ExternalAgentTools GrokAgent -> "The Grok CLI turn failed."
                  _ -> T.pack (show err)))
                Right turnRes ->
                  finish (Just (priorHistory ++ atrMessages turnRes))
                    (runOutcomeEvent (runOutcome (atrResult turnRes) Nothing))
      Nothing -> do
        let goal = activeTuiGoal state
        blocked <- maybe (pure Nothing) (const (checkGoalAvailability runEnv)) goal
        case blocked of
          Just reason -> finish Nothing (EvError reason)
          Nothing -> do
            prepared <- trySync $ if expand
              then currentIOWorkspace runEnv >>= flip expandSlashInvokedPrompt prompt
              else pure prompt
            case prepared of
              Left err -> finish Nothing (EvError (T.pack (show err)))
              Right finalPrompt -> case goal of
                Nothing -> runAgentWorker (ioToolProfile runEnv) algebra config finalPrompt priorHistory finish
                Just gs -> do
                  cap <- goalBlockCap
                  runLiveGoal (ioToolProfile runEnv) post detached algebra config cap gs finalPrompt priorHistory
    atomically $ writeTVar rtWorker (Just (TuiWorker worker gate detached checkpoint))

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
        { interpGoalAttached = not <$> atomically (readTVar detached)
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
            stopped <- atomically (readTVar detached)
            let interrupted = GoalEvaluatorError "Goal no longer active" Nothing
            if stopped then pure interrupted else do
              result <- race stopEvaluation (interpEvaluate algebra condition history)
              pure (either (const interrupted) id result)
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

applyTransition :: TuiRuntime -> Bool -> TuiState -> TuiState -> [TuiAction] -> EventM Name TuiState ()
applyTransition runtime alreadySaved prev next actions = do
  let oldGoal = gsCondition <$> activeTuiGoal prev
      newGoal = gsCondition <$> activeTuiGoal next
      cleared = tsSessionEpoch next /= tsSessionEpoch prev
      interrupted = ActionCancelAgent `elem` actions && oldGoal /= Nothing
      detached = ActionDetachGoal `elem` actions
      resolved = oldGoal /= Nothing && newGoal == Nothing && not interrupted && not detached
      goalSaved = resolved || (interrupted && newGoal /= Nothing)
      runEndedWithSpend =
        case (tsRunState prev, tsRunState next) of
          (RunActive _, RunIdle _) -> tsIncurredSpendUsd next > 0
          _                        -> False
      shouldPersist =
        not alreadySaved && not goalSaved && (tsConversation next /= tsConversation prev || runEndedWithSpend)
  when (tsManualCompactions next /= tsManualCompactions prev) $
    forM_ (ioUsageTelemetry (rtEnv runtime)) $ \sink ->
      liftIO (recordManualCompaction sink (interfaceName (icInterface (ioConnection (rtEnv runtime)))) (tsModelName next))
  when detached (liftIO (detachWorkerGoal runtime))
  when (cleared && ActionCancelAgent `elem` actions) $
    liftIO (cancelActiveAgent runtime)
  when cleared $
    forM_ (ioUsageTelemetry (rtEnv runtime)) (liftIO . resetPendingCompaction)
  mRotateErr <- if cleared
    then liftIO (rtRotateSession runtime prev)
    else do
      when goalSaved $
        liftIO (rtSaveSession runtime next)
      when shouldPersist $
        liftIO (rtPersistSession runtime next)
      when (oldGoal /= newGoal || interrupted) $
        liftIO (rtSaveGoal runtime newGoal)
      pure Nothing
  put next { tsHistoryWindowOrigin = Nothing }
  case (cleared, pcToolOwner (tsProviderCaps next), rtExternalAgent runtime, mRotateErr) of
    (True, ExternalAgentTools GrokAgent, Just agentRuntime, Nothing) -> do
      (model, catalog) <- liftIO (currentExternalModelCatalog agentRuntime)
      modify (\st -> st { tsModelName = model, tsPlanModels = Just catalog })
    (True, ExternalAgentTools GrokAgent, _, Just err) ->
      liftIO (ioError (userError (T.unpack ("Grok session rotation failed: " <> err))))
    (_, _, _, Just err) -> modify (appendNotice ("Antigravity session rotation failed: " <> err))
    _ -> pure ()
  let entering = tsTranscriptScrollMode prev == FollowTail && tsTranscriptScrollMode next /= FollowTail
      selectedExpanded state = do
        let transcript = tsTranscript state
        index <- transcriptToolItemIndex (tsSelectedToolIndex state) transcript
        TiToolCard card <- Seq.lookup index (trItems transcript)
        pure (tcExpanded card)
      toggled = trVersion (tsTranscript prev) /= trVersion (tsTranscript next)
             && selectedExpanded prev /= selectedExpanded next
      selecting = tsTranscriptScrollMode next == FollowSelectedTool &&
        (tsTranscriptScrollMode prev /= FollowSelectedTool || tsSelectedToolIndex prev /= tsSelectedToolIndex next || toggled)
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
  -- A new worker can reuse an ask ID while Brick still has its old offset.
  case (tsPendingAsk prev, tsPendingAsk next) of
    (Nothing, Just prompt) -> vScrollToBeginning (viewportScroll (VpApproval (ppId prompt)))
    _ -> pure ()
  when (tsShowHelp next && not (tsShowHelp prev)) $
    vScrollToBeginning (viewportScroll VpHelp)
  let runAction action = case action of
        ActionDetachGoal -> pure ()
        ActionCancelAgent | cleared -> pure ()
        ActionScrollTranscript _ | selecting -> pure () -- The selected card requests visibility.
        _ -> runTuiAction runtime (tsTranscriptScrollMode prev) action
  mapM_ runAction actions
  final <- get
  let transcriptChanged = trVersion (tsTranscript final) /= trVersion (tsTranscript prev)
      changed = transcriptChanged
             || tsStreamingReply final /= tsStreamingReply prev
             || tsFocus final /= tsFocus prev
             || tsSelectedToolIndex final /= tsSelectedToolIndex prev
             || tsTranscriptScrollMode final /= tsTranscriptScrollMode prev
             || tsHistoryWindow final /= tsHistoryWindow prev
             || tsStatus final /= tsStatus prev
  when changed (invalidateCacheEntry VpTranscriptCache)

resizeInput :: Int -> TuiState -> TuiState
resizeInput cols state = state { tsInputBuffer = resizePrompt (promptWrapWidth cols) (tsInputBuffer state) }

-- | Handle Brick UI events.
handleBrickEvent :: TuiRuntime -> BrickEvent Name TuiEvent -> EventM Name TuiState ()
handleBrickEvent runtime = \case
  AppEvent event -> dispatch event
  MouseDown LatestButton Vty.BLeft [] _ -> dispatch (EvUserKey KeyLatest)
  VtyEvent (Vty.EvResize cols height) -> do
    invalidateCacheEntry VpTranscriptCache
    modify $ \state -> state
      { tsHistoryWindowOrigin = Nothing, tsHistoryWindow = transcriptWindow height state }
    state <- get
    put (resizeInput cols state)
    when (tsShowHelp state) (vScrollToBeginning (viewportScroll VpHelp))
  event -> mapM_ (dispatch . EvUserKey) (brickToUserKey event)
  where
    dispatch (EvWorker runId WorkerCheckpointWritten) = do
      pending <- liftIO (readIORef (rtCheckpoint runtime))
      forM_ pending $ \checkpoint@(PendingCheckpoint generation _ _) ->
        when (generation == runId) (finishCheckpoint checkpoint)
    dispatch event = do
      prev <- get
      (next, actions) <- case (event, activeTuiGoal prev) of
        (EvWorker _ WorkerGoalResolved{}, _) -> pure (updateTui event prev)
        (_, Nothing) -> pure (updateTui event prev)
        (_, Just goal) -> do
          now <- liftIO getMonotonicTime
          pure (updateTui event prev { tsGoalState = Just (goalStateAt now goal) })
      pending <- liftIO (readIORef (rtCheckpoint runtime))
      case (event, pending) of
        (_, Just checkpoint) | ordersSession prev next event actions ->
          finishCheckpoint checkpoint >> dispatch event
        (EvWorker runId (WorkerCheckpoint history), Nothing)
          | tsRunState next == RunActive runId -> liftIO $ do
              worker <- atomically (readTVar (rtWorker runtime))
              forM_ worker $ \w -> do
                let checkpoint = workerCheckpoint w
                writeIORef (rtCheckpoint runtime) (Just (PendingCheckpoint runId history checkpoint))
                atomically (putTMVar (checkpointWrite checkpoint) (rtSaveSession runtime next))
        _ | ActionDetachGoal `elem` actions, tsConversation prev /= tsConversation next -> do
              saved <- liftIO (tryIOError (rtSaveSession runtime next))
              case saved of
                Right () -> applyTransition runtime True prev next actions
                Left err -> applyTransition runtime True prev (appendNotice ("Goal checkpoint failed: " <> T.pack (show err)) prev) []
          | otherwise -> applyTransition runtime False prev next actions

    finishCheckpoint (PendingCheckpoint runId history Checkpoint{..}) = do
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
    ordersSession prev next _ _ | tsSessionEpoch next /= tsSessionEpoch prev = True
    ordersSession state _ (EvUserKey KeyEnter) _ = tsFocus state == FocusInput
    ordersSession _ _ EvSubmit{} _ = True
    ordersSession _ _ _ actions = any (`elem` actions) [ActionCancelAgent, ActionQuit]
