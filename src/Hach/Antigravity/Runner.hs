{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.Antigravity.Runner
  ( AntigravityRuntime
  , AntigravityLaunch(..)
  , AntigravityTurnResult(..)
  , externalAgentLogin
  , externalAgentModels
  , startExternalRuntime
  , currentExternalModelCatalog
  , antigravityLogin
  , antigravityModels
  , startAntigravityRuntime
  , startAntigravityRuntimeWithClient
  , stopAntigravityRuntime
  , rotateAntigravitySession
  , setAntigravityModel
  , cancelAntigravityTurn
  , currentAntigravitySessionId
  , runAntigravityTurn
  , runAntigravityTurnWithContext
  , externalRuntimeHealthy
  , markAcpMessage
  ) where

import Hach.Antigravity.ACP
import Hach.Antigravity.Protocol
import Hach.WireTurn (markAcpMessage)
import Hach.Interpreter.IO (IOEnv(..), currentIOPermissionMode)
import Hach.Types
  ( AgentEvent(..)
  , AgentResult(..)
  , ExternalAgent(..)
  , externalAgentName
  , externalAgentConfig
  , externalAgentRunnerLabel
  , Message(..)
  , PermissionDenial(..)
  , PermissionMode(..)
  , TokenUsage(..)
  , ToolCall(..)
  , ToolOutcome(..)
  , ToolResult(..)
  , permissionDenialReason
  )
import Control.Concurrent (MVar, modifyMVar, newMVar, withMVar)
import Control.Concurrent.Async (Async, race, wait, withAsync)
import Control.Concurrent.STM
  ( TVar
  , atomically
  , check
  , newTVarIO
  , readTVar
  , readTVarIO
  , writeTVar
  )
import Control.Applicative ((<|>))
import Control.Exception (bracket_, finally, onException)
import Control.Monad (void, when)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Sequence (Seq, ViewL(..), (|>))
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as T
import System.Timeout (timeout)

data AntigravityRuntime = AntigravityRuntime
  { arClient          :: !AcpClient
  , arWorkspace       :: !FilePath
  , arSessionId       :: !(TVar Text)
  , arModel           :: !(TVar Text)
  , arAvailableModels :: !(TVar [Text])
  , arTurnLock        :: !(MVar ())
  , arActiveCancel    :: !(TVar (Maybe (TVar Bool)))
  }

data AntigravityLaunch = AntigravityLaunch
  { alRuntime         :: !AntigravityRuntime
  , alSessionId       :: !Text
  , alModel           :: !Text
  , alAvailableModels :: ![Text]
  }

data AntigravityTurnResult = AntigravityTurnResult
  { atrResult     :: !AgentResult
  , atrMessages   :: ![Message]
  , atrUsage      :: !(Maybe TokenUsage)
  , atrStopReason :: !Text
  , atrSessionId  :: !Text
  } deriving (Show, Eq)

externalAgentLogin :: ExternalAgent -> IO (Either Text ())
externalAgentLogin = runAcpLoginFor

antigravityLogin :: IO (Either Text ())
antigravityLogin = externalAgentLogin AntigravityAgent

antigravityModels :: FilePath -> IO (Either Text [Text])
antigravityModels = externalAgentModels AntigravityAgent

externalAgentModels :: ExternalAgent -> FilePath -> IO (Either Text [Text])
externalAgentModels agent workspace = do
  launchRes <- launchExternalRuntime agent workspace Nothing (const Nothing)
  case launchRes of
    Left err -> pure (Left err)
    Right launch -> pure (Right (alAvailableModels launch))
      `finally` stopAntigravityRuntime (alRuntime launch)

startAntigravityRuntime :: FilePath -> Maybe Text -> Maybe Text -> IO (Either Text AntigravityLaunch)
startAntigravityRuntime = startExternalRuntime AntigravityAgent

startExternalRuntime :: ExternalAgent -> FilePath -> Maybe Text -> Maybe Text -> IO (Either Text AntigravityLaunch)
startExternalRuntime agent workspace sid model = launchExternalRuntime agent workspace sid (chooseModel sid model)

chooseModel :: Maybe Text -> Maybe Text -> [Text] -> Maybe Text
chooseModel sid model available = nonBlankText model <|> if isJust sid then Nothing else listToMaybe available

launchExternalRuntime :: ExternalAgent -> FilePath -> Maybe Text -> ([Text] -> Maybe Text) -> IO (Either Text AntigravityLaunch)
launchExternalRuntime agent workspace mExistingSid selectModel = do
  clientRes <- startAcpClientFor agent workspace
  case clientRes of
    Left err -> pure (Left (renderAcpErrorFor agent err))
    Right client -> do
      res <- launchWithClient client workspace mExistingSid selectModel
        `onException` stopAcpClient client
      case res of
        Left err -> stopAcpClient client >> pure (Left err)
        Right launch -> pure (Right launch)

startAntigravityRuntimeWithClient
  :: AcpClient
  -> FilePath
  -> Maybe Text
  -> Maybe Text
  -> IO (Either Text AntigravityLaunch)
startAntigravityRuntimeWithClient client workspace sid model = launchWithClient client workspace sid (chooseModel sid model)

launchWithClient :: AcpClient -> FilePath -> Maybe Text -> ([Text] -> Maybe Text) -> IO (Either Text AntigravityLaunch)
launchWithClient client workspace mExistingSid selectModel = do
  -- Keep update notifications suppressed across handshake and session/load replay.
  atomically $ do
    writeTVar (acOnUpdate client) (\_ _ -> pure ())
    writeTVar (acOnPermission client) (const (pure AcpOutcomeCancelled))
  initRes <- acpInitialize client
  case initRes of
    Left err -> pure (Left (renderAcpErrorFor (acAgent client) err))
    Right initInfo -> do
      sessEither <- case nonBlankText mExistingSid of
        Nothing -> acpNewSession client workspace
        Just existingSid
          | not (airLoadSession initInfo) ->
              pure (Left (AcpProtocolError "Antigravity ACP server does not support loading saved sessions."))
          | otherwise ->
              acpLoadSession client existingSid workspace
      case sessEither of
        Left err -> pure (Left (renderAcpErrorFor (acAgent client) err))
        Right sess -> do
          let avail = map amiModelId (asrAvailableModels sess)
              sid = asrSessionId sess
          modelRes <- resolveAndSetModel client sid avail (asrCurrentModelId sess) (selectModel avail)
          case modelRes of
            Left err -> pure (Left err)
            Right resolvedModel -> do
              sidVar <- newTVarIO sid
              modelVar <- newTVarIO resolvedModel
              availVar <- newTVarIO avail
              turnLock <- newMVar ()
              cancelVar <- newTVarIO Nothing
              let rt = AntigravityRuntime
                    { arClient          = client
                    , arWorkspace       = workspace
                    , arSessionId       = sidVar
                    , arModel           = modelVar
                    , arAvailableModels = availVar
                    , arTurnLock        = turnLock
                    , arActiveCancel    = cancelVar
                    }
              pure (Right (AntigravityLaunch rt sid resolvedModel avail))

resolveAndSetModel
  :: AcpClient
  -> Text
  -> [Text]
  -> Maybe Text
  -> Maybe Text
  -> IO (Either Text Text)
resolveAndSetModel client sid avail mCurrent mRequested =
  case nonBlankText mRequested of
    Nothing | acAgent client == GrokAgent -> pure (Right (fromMaybe "" mCurrent))
            | otherwise -> pure (Right (fromMaybe (fromMaybe "" (listToMaybe avail)) mCurrent))
    Just wanted
      | not (null avail) && wanted `notElem` avail ->
          pure (Left (renderAcpErrorFor (acAgent client) (AcpModelUnavailable ("Unknown model ID: " <> wanted))))
      | Just wanted == mCurrent && not (null avail) ->
          pure (Right wanted)
      | otherwise -> do
          res <- acpSetModel client sid wanted
          pure $ case res of
            Left err -> Left (renderAcpErrorFor (acAgent client) err)
            Right () -> Right wanted

stopAntigravityRuntime :: AntigravityRuntime -> IO ()
stopAntigravityRuntime rt = do
  sid <- currentAntigravitySessionId rt
  void (timeout 300000 (acpCloseSession (arClient rt) sid))
  stopAcpClient (arClient rt)

currentAntigravitySessionId :: AntigravityRuntime -> IO Text
currentAntigravitySessionId = readTVarIO . arSessionId

setAntigravityModel :: AntigravityRuntime -> Text -> IO (Either Text Text)
setAntigravityModel rt rawModel = case nonBlankText (Just rawModel) of
  Nothing -> pure (Left "Model name cannot be empty.")
  Just wanted -> withMVar (arTurnLock rt) $ \_ -> do
    sid <- readTVarIO (arSessionId rt)
    avail <- readTVarIO (arAvailableModels rt)
    curModel <- readTVarIO (arModel rt)
    result <- resolveAndSetModel (arClient rt) sid avail (Just curModel) (Just wanted)
    case result of
      Left err -> pure (Left err)
      Right model -> do
        atomically (writeTVar (arModel rt) model)
        pure (Right model)

currentExternalModelCatalog :: AntigravityRuntime -> IO (Text, [Text])
currentExternalModelCatalog rt = atomically $
  (,) <$> readTVar (arModel rt) <*> readTVar (arAvailableModels rt)

rotateAntigravitySession :: AntigravityRuntime -> IO (Either Text Text)
rotateAntigravitySession rt = withMVar (arTurnLock rt) $ \_ -> do
  let client = arClient rt
  oldSid <- readTVarIO (arSessionId rt)
  curModel <- readTVarIO (arModel rt)
  sessRes <- acpNewSession client (arWorkspace rt)
  case sessRes of
    Left err -> pure (Left (renderAcpErrorFor (acAgent client) err))
    Right sess -> do
      let newSid = asrSessionId sess
          avail = map amiModelId (asrAvailableModels sess)
          wanted
            | T.null curModel = Nothing
            | acAgent client == GrokAgent && curModel `notElem` avail = Nothing
            | otherwise = Just curModel
      modelRes <- resolveAndSetModel (arClient rt) newSid avail (asrCurrentModelId sess) wanted
      case modelRes of
        Left err -> do
          void (timeout 300000 (acpCloseSession client newSid))
          pure (Left err)
        Right resolved -> do
          atomically $ do
            when (acAgent client == GrokAgent || not (null avail)) $
              writeTVar (arAvailableModels rt) avail
            writeTVar (arSessionId rt) newSid
            writeTVar (arModel rt) resolved
          when (oldSid /= newSid) $ void (timeout 300000 (acpCloseSession client oldSid))
          pure (Right newSid)

cancelAntigravityTurn :: AntigravityRuntime -> IO ()
cancelAntigravityTurn rt = atomically $ do
  active <- readTVar (arActiveCancel rt)
  case active of
    Just cancelVar -> writeTVar cancelVar True
    Nothing        -> pure ()

runAntigravityTurn
  :: AntigravityRuntime
  -> IOEnv
  -> (AgentEvent -> IO ())
  -> Text
  -> IO AntigravityTurnResult
runAntigravityTurn rt ioEnv emit = runAntigravityTurnWithContext rt ioEnv emit Nothing

externalRuntimeHealthy :: AntigravityRuntime -> IO Bool
externalRuntimeHealthy = fmap isNothing . readTVarIO . acClosed . arClient

runAntigravityTurnWithContext
  :: AntigravityRuntime -> IOEnv -> (AgentEvent -> IO ()) -> Maybe Text -> Text
  -> IO AntigravityTurnResult
runAntigravityTurnWithContext rt ioEnv emit context prompt = withMVar (arTurnLock rt) $ \_ -> do
  sid <- readTVarIO (arSessionId rt)
  cancelVar <- newTVarIO False
  stateVar <- newMVar emptyTurnState
  let client = arClient rt
      wirePrompt = buildWirePrompt context prompt
  withTurnCallbacks rt sid stateVar cancelVar ioEnv emit $ do
    promptRes <- runCancellablePrompt client sid wirePrompt cancelVar
    wasCancelled <- readTVarIO cancelVar
    st <- flushTurnState wasCancelled stateVar emit
    finalizeTurnResult (acAgent client) sid prompt st wasCancelled emit promptRes

buildWirePrompt :: Maybe Text -> Text -> Text
buildWirePrompt Nothing prompt = prompt
buildWirePrompt (Just history) prompt = history <> "\n\nCurrent user request:\n" <> prompt

withTurnCallbacks
  :: AntigravityRuntime
  -> Text
  -> MVar TurnState
  -> TVar Bool
  -> IOEnv
  -> (AgentEvent -> IO ())
  -> IO a
  -> IO a
withTurnCallbacks rt sid stateVar cancelVar ioEnv emit = bracket_ install uninstall
  where
    client = arClient rt
    onUpdate updateSid upd = when (updateSid == sid) $ modifyMVar stateVar $ \st -> do
      let (st', evs) = applySessionUpdate upd st
      mapM_ emit evs
      pure (st', ())
    onPermission req
      | aprSessionId req /= sid = pure AcpOutcomeCancelled
      | otherwise = handlePermissionRequest (acAgent client) stateVar cancelVar ioEnv emit req
    install = atomically $ do
      writeTVar (arActiveCancel rt) (Just cancelVar)
      writeTVar (acOnUpdate client) onUpdate
      writeTVar (acOnPermission client) onPermission
    uninstall = atomically $ do
      writeTVar (arActiveCancel rt) Nothing
      writeTVar (acOnUpdate client) (\_ _ -> pure ())
      writeTVar (acOnPermission client) (const (pure AcpOutcomeCancelled))

runCancellablePrompt
  :: AcpClient -> Text -> Text -> TVar Bool -> IO (Either AcpError AcpPromptResult)
runCancellablePrompt client sid wirePrompt cancelVar = do
  cancelSentVar <- newTVarIO False
  withAsync (acpPrompt client sid wirePrompt) $ \promptAsync ->
    let awaitCancel = atomically (readTVar cancelVar >>= check)
        stopPrompt = gracefulStopPrompt client sid cancelVar cancelSentVar promptAsync
    in (`onException` void stopPrompt) $ do
      raced <- race awaitCancel (wait promptAsync)
      case raced of
        Right res -> pure res
        Left () -> stopPrompt

gracefulStopPrompt
  :: AcpClient
  -> Text
  -> TVar Bool
  -> TVar Bool
  -> Async (Either AcpError AcpPromptResult)
  -> IO (Either AcpError AcpPromptResult)
gracefulStopPrompt client sid cancelVar cancelSentVar promptAsync = do
  sendCancelOnce client sid cancelVar cancelSentVar
  mRes <- timeout cancelGraceMicros (wait promptAsync)
  case mRes of
    Just res -> pure res
    Nothing -> do
      acpKillGroup client
      void (timeout 500000 (wait promptAsync))
      pure (Left (AcpProcessExited Nothing "Turn cancelled."))

sendCancelOnce :: AcpClient -> Text -> TVar Bool -> TVar Bool -> IO ()
sendCancelOnce client sid cancelVar cancelSentVar = do
  shouldSend <- atomically $ do
    writeTVar cancelVar True
    sent <- readTVar cancelSentVar
    if sent
      then pure False
      else writeTVar cancelSentVar True >> pure True
  when shouldSend $ void (acpCancel client sid)

flushTurnState :: Bool -> MVar TurnState -> (AgentEvent -> IO ()) -> IO TurnState
flushTurnState wasCancelled stateVar emit = modifyMVar stateVar $ \st0 -> do
  let (st1, remainingEvs) = flushPendingTools wasCancelled st0
  mapM_ emit remainingEvs
  pure (st1, st1)

finalizeTurnResult
  :: ExternalAgent
  -> Text
  -> Text
  -> TurnState
  -> Bool
  -> (AgentEvent -> IO ())
  -> Either AcpError AcpPromptResult
  -> IO AntigravityTurnResult
finalizeTurnResult agent sid prompt st wasCancelled emit = \case
  Right promptResult -> finalizePromptSuccess agent sid prompt st emit promptResult
  Left acpErr -> finalizePromptFailure agent sid prompt st wasCancelled emit acpErr

finalizePromptSuccess
  :: ExternalAgent
  -> Text
  -> Text
  -> TurnState
  -> (AgentEvent -> IO ())
  -> AcpPromptResult
  -> IO AntigravityTurnResult
finalizePromptSuccess agent sid prompt st emit AcpPromptResult{..} = case aprStopReason of
  "cancelled" -> do
    let msg = "Turn cancelled by user."
    emit (EvError msg)
    pure (AntigravityTurnResult (AgentFailed msg) (buildTurnMessages prompt st True) mUsage aprStopReason sid)
  "refusal" -> do
    let errText = refusalMessage agent finalText
    emit (EvError errText)
    pure (AntigravityTurnResult (AgentFailed errText) (buildTurnMessages prompt st False) mUsage aprStopReason sid)
  _ -> do
    let mAssistant = nonBlankText (Just finalText)
    when (isJust mAssistant || isJust mUsage) $
      emit (EvLLMResponse mAssistant [] mUsage)
    emit (EvDone finalText)
    pure (AntigravityTurnResult (AgentCompleted finalText) (buildTurnMessages prompt st False) mUsage aprStopReason sid)
  where
    mUsage = fmap promptUsageToTokenUsage aprUsage
    finalText = tsPendingText st

refusalMessage :: ExternalAgent -> Text -> Text
refusalMessage agent finalText
  | T.null (T.strip finalText) = externalAgentName (externalAgentConfig agent) <> " refused the request."
  | otherwise = finalText

finalizePromptFailure
  :: ExternalAgent
  -> Text
  -> Text
  -> TurnState
  -> Bool
  -> (AgentEvent -> IO ())
  -> AcpError
  -> IO AntigravityTurnResult
finalizePromptFailure agent sid prompt st wasCancelled emit acpErr
  | wasCancelled = do
      let msg = "Turn cancelled by user."
      emit (EvError msg)
      pure (AntigravityTurnResult (AgentFailed msg) (buildTurnMessages prompt st True) Nothing "cancelled" sid)
  | otherwise = do
      let errText = renderAcpErrorFor agent acpErr
      emit (EvError errText)
      pure (AntigravityTurnResult (AgentFailed errText) (buildTurnMessages prompt st False) Nothing "error" sid)

cancelGraceMicros :: Int
cancelGraceMicros = 1500000

data AcpPermissionDecision
  = AcpPermissionAllow
  | AcpPermissionDeny !PermissionDenial
  | AcpPermissionAsk
  deriving (Show, Eq)

handlePermissionRequest
  :: ExternalAgent
  -> MVar TurnState
  -> TVar Bool
  -> IOEnv
  -> (AgentEvent -> IO ())
  -> AcpPermissionRequest
  -> IO AcpPermissionOutcome
handlePermissionRequest agent stateVar cancelVar ioEnv emit AcpPermissionRequest{..} = do
  let tc = aprToolCall
      cid = atcToolCallId tc
      toolName = acpToolDisplayName tc
      argsTxt = acpToolArgsText tc
      reasonTxt = buildPermissionReason agent toolName tc
  recordToolStarted tc stateVar emit
  mode <- currentIOPermissionMode ioEnv
  decision <- resolvePermissionDecision (evaluateAcpPermissionPolicy mode tc) cancelVar ioEnv toolName argsTxt reasonTxt
  applyPermissionOutcome cid toolName aprOptions stateVar decision

recordToolStarted :: AcpToolCallData -> MVar TurnState -> (AgentEvent -> IO ()) -> IO ()
recordToolStarted tc stateVar emit = modifyMVar stateVar $ \st -> do
  let (st', startEvs) = ensureToolStarted tc st
  mapM_ emit startEvs
  pure (st', ())

evaluateAcpPermissionPolicy :: PermissionMode -> AcpToolCallData -> AcpPermissionDecision
evaluateAcpPermissionPolicy ModeBypassPermissions _ = AcpPermissionAllow
evaluateAcpPermissionPolicy ModeDontAsk _ = AcpPermissionAllow
evaluateAcpPermissionPolicy ModeAcceptEdits tc = allowOrAsk (isAcpEditOrRead tc)
evaluateAcpPermissionPolicy ModeAuto tc = allowOrAsk (isAcpEditOrRead tc)
evaluateAcpPermissionPolicy ModePlan tc
  | isAcpReadOnly tc = AcpPermissionAllow
  | otherwise = AcpPermissionDeny (PolicyDenied "Plan mode is read-only. Tool execution denied.")
evaluateAcpPermissionPolicy ModeDefault _ = AcpPermissionAsk

allowOrAsk :: Bool -> AcpPermissionDecision
allowOrAsk True = AcpPermissionAllow
allowOrAsk False = AcpPermissionAsk

resolvePermissionDecision
  :: AcpPermissionDecision
  -> TVar Bool
  -> IOEnv
  -> Text
  -> Text
  -> Text
  -> IO (Either () (Maybe PermissionDenial))
resolvePermissionDecision AcpPermissionAllow _ _ _ _ _ = pure (Right Nothing)
resolvePermissionDecision (AcpPermissionDeny denial) _ _ _ _ _ = pure (Right (Just denial))
resolvePermissionDecision AcpPermissionAsk cancelVar ioEnv toolName argsTxt reasonTxt =
  race
    (atomically (readTVar cancelVar >>= check))
    (ioResolveAsk ioEnv toolName argsTxt reasonTxt)

applyPermissionOutcome
  :: Text
  -> Text
  -> [AcpPermissionOption]
  -> MVar TurnState
  -> Either () (Maybe PermissionDenial)
  -> IO AcpPermissionOutcome
applyPermissionOutcome _ _ _ _ (Left ()) = pure AcpOutcomeCancelled
applyPermissionOutcome _ _ options _ (Right Nothing) =
  pure (maybe AcpOutcomeCancelled AcpOutcomeSelected (selectPermissionOption True options))
applyPermissionOutcome cid toolName options stateVar (Right (Just denial)) = do
  let reason = permissionDenialReason denial
  modifyMVar stateVar $ \st ->
    pure (st { tsDenied = Map.insert cid (toolName, reason) (tsDenied st) }, ())
  pure (maybe AcpOutcomeCancelled AcpOutcomeSelected (selectPermissionOption False options))

buildPermissionReason :: ExternalAgent -> Text -> AcpToolCallData -> Text
buildPermissionReason agent toolName AcpToolCallData{..} =
  case nonBlankText atcTitle of
    Just title | title /= toolName ->
      externalAgentRunnerLabel agent <> " requests permission to run " <> toolName <> ": " <> title
    _ ->
      externalAgentRunnerLabel agent <> " requests permission to run " <> toolName

isAcpReadOnly :: AcpToolCallData -> Bool
isAcpReadOnly AcpToolCallData{..} =
  case T.toLower <$> atcKind of
    Just k  -> k `elem` ["read", "search", "think"]
    Nothing -> maybe False isReadToolName atcName

isAcpEditOrRead :: AcpToolCallData -> Bool
isAcpEditOrRead tc@AcpToolCallData{..} =
  isAcpReadOnly tc || case T.toLower <$> atcKind of
    Just k  -> k `elem` ["edit", "delete", "move"]
    Nothing -> maybe False isEditToolName atcName

isReadToolName :: Text -> Bool
isReadToolName name =
  T.toLower name `elem`
    [ "read", "read_file", "view_file", "view_file_outline", "view_code_item"
    , "list_dir", "find_by_name", "grep_search", "glob", "grep", "ls"
    ]

isEditToolName :: Text -> Bool
isEditToolName name =
  T.toLower name `elem`
    [ "edit", "edit_file", "write", "write_file", "write_to_file"
    , "replace_file_content", "multi_replace_file_content", "delete_file"
    ]

data CompletedTool
  = CompletedToolResult !Text !ToolResult
  | CompletedToolDenied !Text !Text
  | CompletedToolCancelled !Text
  deriving (Show, Eq)

data TurnSegment = SegToolCalls !(Maybe Text) ![Text]
  deriving (Show, Eq)

data TurnToolInfo = TurnToolInfo
  { ttiName     :: !Text
  , ttiArgs     :: !Text
  , ttiFinished :: !(Maybe CompletedTool)
  } deriving (Show, Eq)

data TurnState = TurnState
  { tsPendingText :: !Text
  , tsSegments    :: ![TurnSegment]
  , tsToolInfo    :: !(Map Text TurnToolInfo)
  , tsActiveQueue :: !(Seq Text)
  , tsCompleted   :: !(Map Text CompletedTool)
  , tsDenied      :: !(Map Text (Text, Text))
  } deriving (Show, Eq)

emptyTurnState :: TurnState
emptyTurnState = TurnState "" [] Map.empty Seq.empty Map.empty Map.empty

applySessionUpdate :: AcpSessionUpdate -> TurnState -> (TurnState, [AgentEvent])
applySessionUpdate upd st = case upd of
  AcpAgentMessageChunk chunk
    | T.null chunk -> (st, [])
    | otherwise ->
        (st { tsPendingText = tsPendingText st <> chunk }, [EvPartialResponse chunk])
  AcpAgentThoughtChunk _ -> (st, [])
  AcpToolCall tc -> applyToolData tc st
  AcpToolCallUpdate tc -> applyToolData tc st
  AcpUsageUpdate _ _ -> (st, [])
  AcpOtherUpdate _ _ -> (st, [])

data TerminalToolStatus
  = TerminalCompleted
  | TerminalFailed
  | TerminalCancelled

terminalToolStatus :: AcpToolStatus -> Maybe TerminalToolStatus
terminalToolStatus = \case
  AcpToolPending         -> Nothing
  AcpToolInProgress      -> Nothing
  AcpToolCompleted       -> Just TerminalCompleted
  AcpToolFailed          -> Just TerminalFailed
  AcpToolCancelled       -> Just TerminalCancelled
  AcpToolUnknownStatus _ -> Nothing

resolveCompletedTool
  :: AcpToolCallData
  -> TerminalToolStatus
  -> Text
  -> Maybe (Text, Text)
  -> CompletedTool
resolveCompletedTool _ _ _ (Just (dName, dReason)) = CompletedToolDenied dName dReason
resolveCompletedTool tc status infoName Nothing = case status of
  TerminalCompleted -> CompletedToolResult infoName (ToolSuccess (acpToolOutputText tc))
  TerminalFailed ->
    let out = acpToolOutputText tc
        msg = if T.null (T.strip out) then "Tool execution failed." else out
    in CompletedToolResult infoName (ToolError msg)
  TerminalCancelled -> CompletedToolCancelled infoName

applyToolData :: AcpToolCallData -> TurnState -> (TurnState, [AgentEvent])
applyToolData tc st0 =
  let (st1, startEvs) = ensureToolStarted tc st0
      cid = atcToolCallId tc
      mInfo = Map.lookup cid (tsToolInfo st1)
      alreadyDone = maybe False (isJust . ttiFinished) mInfo
  in case atcStatus tc >>= terminalToolStatus of
    Just status | not alreadyDone ->
      let infoName = maybe (acpToolDisplayName tc) ttiName mInfo
          completed = resolveCompletedTool tc status infoName (Map.lookup cid (tsDenied st1))
          st2 = st1
            { tsToolInfo  = Map.adjust (\info -> info { ttiFinished = Just completed }) cid (tsToolInfo st1)
            , tsCompleted = Map.insert cid completed (tsCompleted st1)
            }
          (st3, drainEvs) = drainCompletedFIFO st2
      in (st3, startEvs ++ drainEvs)
    _ -> (st1, startEvs)

ensureToolStarted :: AcpToolCallData -> TurnState -> (TurnState, [AgentEvent])
ensureToolStarted tc st =
  let cid = atcToolCallId tc
  in case Map.lookup cid (tsToolInfo st) of
    Just info ->
      let betterName = fromMaybe (ttiName info) (nonBlankText (atcName tc))
          betterArgs = if ttiArgs info == "{}" && isJust (atcRawInput tc) then acpToolArgsText tc else ttiArgs info
          updated = info { ttiName = betterName, ttiArgs = betterArgs }
      in (st { tsToolInfo = Map.insert cid updated (tsToolInfo st) }, [])
    Nothing ->
      let name = acpToolDisplayName tc
          args = acpToolArgsText tc
          mText = nonBlankText (Just (tsPendingText st))
          info = TurnToolInfo name args Nothing
          call = ToolCall cid name args
          st' = st
            { tsPendingText = ""
            , tsSegments    = SegToolCalls mText [cid] : tsSegments st
            , tsToolInfo    = Map.insert cid info (tsToolInfo st)
            , tsActiveQueue = tsActiveQueue st |> cid
            }
      in (st', [EvLLMResponse mText [call] Nothing, EvToolCall name args])

-- | Emit tool completions strictly in the FIFO order cards entered Transcript.
drainCompletedFIFO :: TurnState -> (TurnState, [AgentEvent])
drainCompletedFIFO st = case Seq.viewl (tsActiveQueue st) of
  EmptyL -> (st, [])
  headCid :< rest -> case Map.lookup headCid (tsCompleted st) of
    Nothing -> (st, [])
    Just completed ->
      let ev = completedToEvent completed
          st' = st
            { tsActiveQueue = rest
            , tsCompleted   = Map.delete headCid (tsCompleted st)
            }
          (stFinal, more) = drainCompletedFIFO st'
      in (stFinal, ev : more)

completedToEvent :: CompletedTool -> AgentEvent
completedToEvent = \case
  CompletedToolResult tName res    -> EvToolResult tName res
  CompletedToolDenied tName reason -> EvPermissionDenied tName reason
  CompletedToolCancelled tName     -> EvToolResult tName (ToolError "Tool call was cancelled.")

flushPendingTools :: Bool -> TurnState -> (TurnState, [AgentEvent])
flushPendingTools wasCancelled st0 = go st0 []
  where
    go st acc = case Seq.viewl (tsActiveQueue st) of
      EmptyL -> (st, reverse acc)
      cid :< rest ->
        let completed = case Map.lookup cid (tsCompleted st) of
              Just c -> c
              Nothing -> case Map.lookup cid (tsDenied st) of
                Just (dName, dReason) -> CompletedToolDenied dName dReason
                Nothing ->
                  let tName = maybe "tool" ttiName (Map.lookup cid (tsToolInfo st))
                  in if wasCancelled
                       then CompletedToolCancelled tName
                       else CompletedToolResult tName (ToolError "Tool call did not complete before turn ended.")
            st' = st
              { tsActiveQueue = rest
              , tsCompleted   = Map.delete cid (tsCompleted st)
              , tsToolInfo    = Map.adjust (\info -> info { ttiFinished = Just completed }) cid (tsToolInfo st)
              }
            acc' = case completed of
              CompletedToolCancelled _ | wasCancelled -> acc
              _ -> completedToEvent completed : acc
        in go st' acc'

buildTurnMessages :: Text -> TurnState -> Bool -> [Message]
buildTurnMessages prompt TurnState{..} wasCancelled =
  let toolMessages = concatMap segmentToMessages (reverse tsSegments)
      tailAssistant = case nonBlankText (Just tsPendingText) of
        Just txt -> [AssistantMsg (Just txt) []]
        Nothing  -> []
      body = toolMessages ++ tailAssistant
  in if wasCancelled && null body
       then [UserMsg prompt, AssistantMsg (Just "[Turn cancelled by user.]") []]
       else UserMsg prompt : body
  where
    segmentToMessages (SegToolCalls mText cids) =
      let pairs = [ (cid, info) | cid <- cids, Just info <- [Map.lookup cid tsToolInfo] ]
          calls = [ ToolCall cid (ttiName info) (ttiArgs info) | (cid, info) <- pairs ]
          results = [ toToolMsg cid info | (cid, info) <- pairs ]
      in if null calls
           then []
           else AssistantMsg mText calls : results

    cancelledPlaceholder = "Tool call was cancelled before completion."

    completedToToolMsg cid name = \case
      CompletedToolResult _ res -> case res of
        ToolSuccess out -> ToolMsg cid name out
        ToolError err -> ToolOutcomeMsg ToolOutcomeError cid name ("Error: " <> err)
      CompletedToolDenied _ reason ->
        ToolOutcomeMsg ToolOutcomeDenied cid name reason
      CompletedToolCancelled _ ->
        ToolOutcomeMsg ToolOutcomeCancelled cid name cancelledPlaceholder

    unfinishedToToolMsg cid name = case Map.lookup cid tsDenied of
      Just (_, reason) -> ToolOutcomeMsg ToolOutcomeDenied cid name reason
      Nothing -> ToolOutcomeMsg ToolOutcomeCancelled cid name cancelledPlaceholder

    toToolMsg cid info =
      maybe (unfinishedToToolMsg cid (ttiName info))
            (completedToToolMsg cid (ttiName info))
            (ttiFinished info)

nonBlankText :: Maybe Text -> Maybe Text
nonBlankText Nothing = Nothing
nonBlankText (Just t)
  | T.null (T.strip t) = Nothing
  | otherwise = Just t
