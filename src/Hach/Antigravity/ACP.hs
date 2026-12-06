{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.Antigravity.ACP
  ( resolveAcpExecutable
  , runAcpLogin
  , AcpClient(..)
  , startAcpClient
  , startAcpClientWithHandles
  , stopAcpClient
  , acpKillGroup
  , acpInitialize
  , acpNewSession
  , acpLoadSession
  , acpCloseSession
  , acpSetModel
  , acpPrompt
  , acpCancel
  ) where

import Hach.Antigravity.Protocol
import Hach.Exception (trySync)
import Control.Applicative ((<|>))
import Control.Concurrent (MVar, newEmptyMVar, newMVar, putMVar, takeMVar, threadDelay, withMVar)
import Control.Concurrent.Async (Async, async, cancel, wait)
import Control.Concurrent.STM
  ( TMVar
  , TVar
  , atomically
  , modifyTVar'
  , newEmptyTMVarIO
  , newTVarIO
  , orElse
  , readTVar
  , readTVarIO
  , retry
  , takeTMVar
  , tryPutTMVar
  , writeTVar
  )
import Control.Exception (IOException, SomeException, displayException, finally, onException, try)
import Control.Monad (forM_, void, when)
import Data.Aeson (Value)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as LBS
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode(..))
import System.IO (BufferMode(LineBuffering), Handle, hClose, hFlush, hSetBinaryMode, hSetBuffering)
import System.IO.Error (isDoesNotExistError, isEOFError)
import System.Posix.Signals (Signal, nullSignal, sigKILL, sigTERM, signalProcessGroup)
import System.Posix.Types (ProcessGroupID)
import System.Process
  ( CreateProcess(..)
  , ProcessHandle
  , StdStream(..)
  , createProcess
  , getPid
  , proc
  , waitForProcess
  )
import System.Timeout (timeout)

maxStderrBufferBytes :: Int
maxStderrBufferBytes = 16384

resolveAcpExecutable :: IO FilePath
resolveAcpExecutable = do
  mBin <- lookupEnv "HACH_AGY_BIN"
  pure $ case mBin of
    Just raw ->
      let trimmed = T.strip (T.pack raw)
      in if T.null trimmed then "agy" else T.unpack trimmed
    Nothing -> "agy"

runAcpLogin :: IO (Either Text ())
runAcpLogin = do
  exe <- resolveAcpExecutable
  res <- try $ do
    (_, _, _, ph) <- createProcess (proc exe ["acp", "--login"])
      { std_in = Inherit
      , std_out = Inherit
      , std_err = Inherit
      }
    waitForProcess ph
  pure $ case res of
    Left (ex :: IOException)
      | isDoesNotExistError ex -> Left (renderAcpError (AcpBinaryMissing exe))
      | otherwise -> Left ("Failed to start Antigravity login (" <> T.pack exe <> "): " <> T.pack (displayException ex))
    Right ExitSuccess -> Right ()
    Right (ExitFailure code) ->
      Left ("Antigravity login exited with code " <> T.pack (show code) <> ". Run `agy acp --login` to retry.")

data AcpClient = AcpClient
  { acWriteLock    :: !(MVar ())
  , acPending      :: !(TVar (Map JsonRpcId (TMVar (Either (Int, Text, Maybe Value) Value))))
  , acOnUpdate     :: !(TVar (AcpSessionUpdate -> IO ()))
  , acOnPermission :: !(TVar (AcpPermissionRequest -> IO AcpPermissionOutcome))
  , acStdin        :: !Handle
  , acStdout       :: !Handle
  , acStderr       :: !(Maybe Handle)
  , acProcess      :: !(Maybe ProcessHandle)
  , acGroupVar     :: !(TVar (Maybe ProcessGroupID))
  , acClosed       :: !(TVar (Maybe AcpError))
  , acNextId       :: !(TVar Int64)
  , acStderrBuf    :: !(TVar BS.ByteString)
  , acReaderAsync  :: !(Async ())
  , acStderrAsync  :: !(Maybe (Async ()))
  , acPermAsyncs   :: !(TVar (Map JsonRpcId (Async ())))
  }

startAcpClient :: FilePath -> IO (Either AcpError AcpClient)
startAcpClient workspaceDir = do
  exe <- resolveAcpExecutable
  parentEnv <- getEnvironment
  let childEnv = filter (\(k, _) -> k `notElem` scrubbedBilledEnvVars) parentEnv
  res <- try $ createProcess (proc exe ["acp", "--stdio"])
    { cwd = Just workspaceDir
    , env = Just childEnv
    , std_in = CreatePipe
    , std_out = CreatePipe
    , std_err = CreatePipe
    , create_group = True
    }
  case res of
    Left (ex :: IOException)
      | isDoesNotExistError ex -> pure (Left (AcpBinaryMissing exe))
      | otherwise -> pure (Left (AcpProtocolError ("Failed to start `" <> T.pack exe <> " acp --stdio`: " <> T.pack (displayException ex))))
    Right (Just inH, Just outH, Just errH, ph) -> do
      mPid <- getPid ph
      Right <$> initAcpClient inH outH (Just errH) (Just ph) mPid
    Right _ ->
      pure (Left (AcpProtocolError "Failed to create stdio pipes for Antigravity ACP subprocess."))

startAcpClientWithHandles :: Handle -> Handle -> IO AcpClient
startAcpClientWithHandles inH outH = initAcpClient inH outH Nothing Nothing Nothing

initAcpClient
  :: Handle
  -> Handle
  -> Maybe Handle
  -> Maybe ProcessHandle
  -> Maybe ProcessGroupID
  -> IO AcpClient
initAcpClient inH outH mErrH mPh mPgid = do
  hSetBinaryMode inH True
  hSetBinaryMode outH True
  hSetBuffering inH LineBuffering
  forM_ mErrH (\h -> hSetBinaryMode h True)
  writeLock <- newMVar ()
  pendingVar <- newTVarIO Map.empty
  onUpdateVar <- newTVarIO (const (pure ()))
  onPermVar <- newTVarIO (const (pure AcpOutcomeCancelled))
  groupVar <- newTVarIO mPgid
  closedVar <- newTVarIO Nothing
  nextIdVar <- newTVarIO 1
  stderrBufVar <- newTVarIO BS.empty
  permAsyncsVar <- newTVarIO Map.empty
  stderrAsync <- mapM (async . drainStderr stderrBufVar) mErrH
  clientReady <- newEmptyMVar
  readerAsync <- async $ do
    client <- takeMVar clientReady
    readerLoop client stderrAsync
  let client = AcpClient
        { acWriteLock    = writeLock
        , acPending      = pendingVar
        , acOnUpdate     = onUpdateVar
        , acOnPermission = onPermVar
        , acStdin        = inH
        , acStdout       = outH
        , acStderr       = mErrH
        , acProcess      = mPh
        , acGroupVar     = groupVar
        , acClosed       = closedVar
        , acNextId       = nextIdVar
        , acStderrBuf    = stderrBufVar
        , acReaderAsync  = readerAsync
        , acStderrAsync  = stderrAsync
        , acPermAsyncs   = permAsyncsVar
        }
  putMVar clientReady client
  pure client

drainStderr :: TVar BS.ByteString -> Handle -> IO ()
drainStderr bufVar h = go
  where
    go = do
      res <- try (BS.hGetSome h 4096) :: IO (Either IOException BS.ByteString)
      case res of
        Right chunk | not (BS.null chunk) -> do
          atomically $ modifyTVar' bufVar (appendBounded chunk)
          go
        _ -> pure ()
    appendBounded chunk existing =
      let combined = existing <> chunk
          excess = BS.length combined - maxStderrBufferBytes
      in if excess > 0 then BS.drop excess combined else combined

readerLoop :: AcpClient -> Maybe (Async ()) -> IO ()
readerLoop client@AcpClient{..} mStderrAsync = go
  where
    go = do
      lineRes <- try (BC.hGetLine acStdout) :: IO (Either IOException BS.ByteString)
      case lineRes of
        Left ex
          | isEOFError ex -> finish Nothing
          | otherwise -> finish (Just (AcpProtocolError ("ACP stdout read failed: " <> T.pack (displayException ex))))
        Right rawLine -> do
          let line = stripCR rawLine
          if BS.null line
            then go
            else case parseAcpMessage line of
              Left err -> finish (Just (AcpProtocolError err))
              Right incoming -> do
                dispatchIncoming client incoming
                go

    stripCR bs = if not (BS.null bs) && BS.last bs == 13 then BS.init bs else bs

    finish mReadErr = do
      forM_ mStderrAsync (void . timeout 500000 . wait)
      mCode <- case acProcess of
        Nothing -> pure Nothing
        Just ph -> do
          code <- fmap (either (const Nothing) id) (try (timeout 500000 (waitForProcess ph)) :: IO (Either SomeException (Maybe ExitCode)))
          when (isJust code) $ atomically (writeTVar acGroupVar Nothing)
          pure code
      stderrBytes <- readTVarIO acStderrBuf
      let stderrTxt = TE.decodeUtf8With TEE.lenientDecode stderrBytes
          err = case classifyStderrError stderrTxt of
            Just classified -> classified
            Nothing -> case mReadErr of
              Just readErr | T.null (T.strip stderrTxt) && mCode == Nothing -> readErr
              _ -> AcpProcessExited mCode stderrTxt
      atomically $ modifyTVar' acClosed (<|> Just err)

dispatchIncoming :: AcpClient -> AcpIncoming -> IO ()
dispatchIncoming client@AcpClient{..} = \case
  AcpIncomingResponse rid res -> do
    mVar <- atomically $ do
      m <- readTVar acPending
      case Map.lookup rid m of
        Nothing -> pure Nothing
        Just var -> do
          writeTVar acPending (Map.delete rid m)
          pure (Just var)
    forM_ mVar (\v -> atomically (void (tryPutTMVar v res)))

  AcpIncomingUpdate _ upd -> do
    handler <- readTVarIO acOnUpdate
    void (trySync (handler upd))

  AcpIncomingPermission reqId req -> do
    -- Fork permission resolution so readerLoop keeps draining session/update
    -- and session/prompt responses while waiting on user approval.
    ready <- newEmptyMVar
    permTask <- async $ do
      takeMVar ready
      (`finally` atomically (modifyTVar' acPermAsyncs (Map.delete reqId))) $ do
        handler <- readTVarIO acOnPermission
        outcomeRes <- trySync (handler req)
        let payload = case outcomeRes of
              Right (AcpOutcomeSelected optId) -> encodePermissionSelected reqId optId
              _ -> encodePermissionCancelled reqId
        void (writeJsonLine client payload)
    atomically $ modifyTVar' acPermAsyncs (Map.insert reqId permTask)
    putMVar ready ()

  AcpIncomingOtherNotification _ _ -> pure ()

writeJsonLine :: AcpClient -> Value -> IO (Either AcpError ())
writeJsonLine AcpClient{..} val = withMVar acWriteLock $ \_ -> do
  closed <- readTVarIO acClosed
  case closed of
    Just err -> pure (Left err)
    Nothing -> do
      let bytes = LBS.toStrict (Aeson.encode val) <> "\n"
      res <- try (BS.hPut acStdin bytes >> hFlush acStdin) :: IO (Either IOException ())
      case res of
        Right () -> pure (Right ())
        Left ex -> do
          -- Let readerLoop finish capturing stderr/exit code if process just died.
          mClosed <- timeout 200000 $ atomically $ do
            c <- readTVar acClosed
            maybe retry pure c
          pure (Left (maybe (AcpProcessExited Nothing (T.pack (displayException ex))) id mClosed))

sendRpcRequest
  :: AcpClient
  -> (JsonRpcId -> Value)
  -> (Value -> Either Text a)
  -> IO (Either AcpError a)
sendRpcRequest client@AcpClient{..} buildReq parseRes = do
  replyVar <- newEmptyTMVarIO
  reg <- atomically $ do
    closed <- readTVar acClosed
    case closed of
      Just err -> pure (Left err)
      Nothing -> do
        nid <- readTVar acNextId
        writeTVar acNextId (nid + 1)
        let rid = RpcInt nid
        modifyTVar' acPending (Map.insert rid replyVar)
        pure (Right rid)
  case reg of
    Left err -> pure (Left err)
    Right rid ->
      let cleanup = atomically (modifyTVar' acPending (Map.delete rid))
      in (`onException` cleanup) $ do
        writeRes <- writeJsonLine client (buildReq rid)
        case writeRes of
          Left err -> do
            cleanup
            pure (Left err)
          Right () -> do
            outcome <- atomically $
              (Right <$> takeTMVar replyVar)
              `orElse`
              (readTVar acClosed >>= maybe retry (pure . Left))
            cleanup
            pure $ case outcome of
              Left err -> Left err
              Right (Left (code, msg, mData)) -> Left (classifyRpcError code msg mData)
              Right (Right val) -> either (Left . AcpProtocolError) Right (parseRes val)

acpInitialize :: AcpClient -> IO (Either AcpError AcpInitResult)
acpInitialize client = sendRpcRequest client encodeInitialize parseInitializeResult

acpNewSession :: AcpClient -> FilePath -> IO (Either AcpError AcpSessionResult)
acpNewSession client cwd = sendRpcRequest client (`encodeSessionNew` cwd) parseSessionResult

acpLoadSession :: AcpClient -> Text -> FilePath -> IO (Either AcpError AcpSessionResult)
acpLoadSession client sid cwd = sendRpcRequest client (\rid -> encodeSessionLoad rid sid cwd) (parseSessionLoadResult sid)

acpCloseSession :: AcpClient -> Text -> IO (Either AcpError ())
acpCloseSession client sid = sendRpcRequest client (`encodeSessionClose` sid) (const (Right ()))

acpSetModel :: AcpClient -> Text -> Text -> IO (Either AcpError ())
acpSetModel client sid modelId = sendRpcRequest client (\rid -> encodeSessionSetModel rid sid modelId) (const (Right ()))

acpPrompt :: AcpClient -> Text -> Text -> IO (Either AcpError AcpPromptResult)
acpPrompt client sid promptText = sendRpcRequest client (\rid -> encodeSessionPrompt rid sid promptText) parsePromptResult

acpCancel :: AcpClient -> Text -> IO (Either AcpError ())
acpCancel client sid = writeJsonLine client (encodeSessionCancel sid)

scrubbedBilledEnvVars :: [String]
scrubbedBilledEnvVars =
  [ "GEMINI_API_KEY"
  , "GOOGLE_API_KEY"
  , "GOOGLE_APPLICATION_CREDENTIALS"
  , "GOOGLE_CLOUD_PROJECT"
  , "OPENROUTER_API_KEY"
  , "OPENAI_API_KEY"
  ]

acpKillGroup :: AcpClient -> IO ()
acpKillGroup AcpClient{..} = do
  atomically $ modifyTVar' acClosed (<|> Just (AcpProcessExited Nothing "Antigravity turn cancelled."))
  mPgid <- readTVarIO acGroupVar
  forM_ mPgid $ \pgid -> do
    signalGroup sigTERM pgid
    termed <- waitUntil 300000 (not <$> groupAlive pgid)
    when (not termed) $ signalGroup sigKILL pgid
  void $ timeout 200000 (withMVar acWriteLock $ \_ -> void (try (hClose acStdin) :: IO (Either IOException ())))
  forM_ acProcess $ \ph -> do
    code <- timeout 500000 (waitForProcess ph)
    when (code /= Nothing) $ atomically (writeTVar acGroupVar Nothing)
  perms <- Map.elems <$> readTVarIO acPermAsyncs
  mapM_ cancel perms

stopAcpClient :: AcpClient -> IO ()
stopAcpClient client@AcpClient{..} = do
  atomically $ modifyTVar' acClosed (<|> Just (AcpProcessExited Nothing "Antigravity ACP client stopped."))
  void $ timeout 200000 (withMVar acWriteLock $ \_ -> void (try (hClose acStdin) :: IO (Either IOException ())))
  forM_ acProcess $ \ph -> do
    exited <- timeout 500000 (waitForProcess ph)
    case exited of
      Just _ -> atomically (writeTVar acGroupVar Nothing)
      Nothing -> acpKillGroup client
  perms <- Map.elems <$> readTVarIO acPermAsyncs
  mapM_ cancel perms
  cancel acReaderAsync
  forM_ acStderrAsync cancel
  void (try (hClose acStdout) :: IO (Either IOException ()))
  forM_ acStderr (\h -> void (try (hClose h) :: IO (Either IOException ())))

signalGroup :: Signal -> ProcessGroupID -> IO ()
signalGroup sig pgid = void (try (signalProcessGroup sig pgid) :: IO (Either SomeException ()))

groupAlive :: ProcessGroupID -> IO Bool
groupAlive pgid = either (const False) (const True)
  <$> (try (signalProcessGroup nullSignal pgid) :: IO (Either SomeException ()))

waitUntil :: Int -> IO Bool -> IO Bool
waitUntil budgetMicros checkDone = go budgetMicros
  where
    stepMicros = 25000
    go remaining = do
      done <- checkDone
      if done || remaining <= 0
        then pure done
        else do
          threadDelay (min stepMicros remaining)
          go (remaining - stepMicros)
