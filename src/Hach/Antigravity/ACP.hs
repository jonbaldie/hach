{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.Antigravity.ACP
  ( resolveAcpExecutable
  , runAcpLogin
  , runAcpLoginFor
  , grokSignedIn
  , grokLogout
  , antigravityAvailable
  , antigravityLogout
  , AcpClient(..)
  , startAcpClient
  , startAcpClientFor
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
import Hach.Types (ExternalAgent(..), ExternalAgentConfig(..), externalAgentConfig)
import Hach.UserData (privateChild, privateHachDirectory)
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
import Control.Exception (IOException, displayException, finally, onException, try)
import Control.Monad (filterM, forM_, unless, void, when)
import Data.Aeson (Value)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as LBS
import Data.Either (fromRight)
import Data.List (intercalate, isPrefixOf)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import System.Directory (canonicalizePath, findExecutable, findExecutablesInDirectories, getCurrentDirectory, getHomeDirectory)
import System.FilePath ((</>), getSearchPath, isAbsolute, searchPathSeparator, splitDirectories, takeDirectory)
import System.Posix.Files
  ( FileStatus, fileMode, fileOwner, getSymbolicLinkStatus, intersectFileModes, isDirectory, isRegularFile )
import System.Posix.User (getEffectiveUserID)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode(..))
import System.IO (BufferMode(LineBuffering), Handle, hClose, hFlush, hIsTerminalDevice, hSetBinaryMode, hSetBuffering, stdin, stdout)
import System.IO.Error (catchIOError, isDoesNotExistError, isEOFError)
import System.Posix.Signals (Signal, nullSignal, sigKILL, sigTERM, signalProcessGroup)
import System.Posix.Types (ProcessGroupID, UserID)
import System.Process
  ( CmdSpec(..)
  , CreateProcess(..)
  , ProcessHandle
  , StdStream(..)
  , createProcess
  , getPid
  , proc
  , waitForProcess
  , withCreateProcess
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

data AcpCommand = Login | Logout | AgentStdio FilePath

acpArguments :: ExternalAgent -> AcpCommand -> [String]
acpArguments _ Logout = ["logout"]
acpArguments agent Login = externalAgentLoginArgs (externalAgentConfig agent)
acpArguments agent (AgentStdio _) = externalAgentStdioArgs (externalAgentConfig agent)

prepareAcpProcess :: ExternalAgent -> AcpCommand -> IO (Either AcpError CreateProcess)
prepareAcpProcess AntigravityAgent = prepareAntigravityProcess
prepareAcpProcess GrokAgent = prepareGrokProcess

prepareAntigravityProcess :: AcpCommand -> IO (Either AcpError CreateProcess)
prepareAntigravityProcess command = do
  exe <- resolveAcpExecutable
  let launch = proc exe (acpArguments AntigravityAgent command)
  case command of
    Login -> pure (Right launch)
    Logout -> pure (Left (AcpSetupError "Use the Antigravity CLI to sign out."))
    AgentStdio workspace -> do
      parentEnv <- getEnvironment
      pure (Right launch
        { cwd = Just workspace
        , env = Just (filter (\(k, _) -> k `notElem` scrubbedBilledEnvVars) parentEnv)
        })

prepareGrokProcess :: AcpCommand -> IO (Either AcpError CreateProcess)
prepareGrokProcess command = prepareGrokProcessUnsafe command `catchIOError` \_ ->
  pure (Left (AcpSetupError "Cannot verify the Grok executable, private HOME, or configuration."))

prepareGrokProcessUnsafe :: AcpCommand -> IO (Either AcpError CreateProcess)
prepareGrokProcessUnsafe command = do
  (uid, realHome, grokHome) <- resolveGrokHomes
  workspace <- resolveGrokWorkspace grokHome command
  (projectRoot, projectDirs) <- grokProjectDirectories workspace
  hasPolicy <- hasGrokPolicyConflict grokHome command projectDirs
  if hasPolicy
    then pure (Left grokPolicyError)
    else resolveTrustedGrokExecutable uid realHome projectRoot >>= \case
      Left err -> pure (Left err)
      Right (trustedPath, exe) -> do
        childEnv <- buildGrokChildEnv trustedPath realHome grokHome
        pure (Right (proc exe (acpArguments GrokAgent command)) { cwd = Just grokHome, env = Just childEnv })

resolveGrokHomes :: IO (UserID, FilePath, FilePath)
resolveGrokHomes = do
  home <- lookupEnv "HOME" >>= maybe (fail "Missing HOME.") pure
  uid <- getEffectiveUserID
  realHome <- canonicalizePath home
  safeHome <- trustedPathEntry uid isDirectory realHome
  unless safeHome (fail "Unsafe HOME.")
  grokHome <- privateHachDirectory home >>= (`privateChild` "xai")
  pure (uid, realHome, grokHome)

resolveGrokWorkspace :: FilePath -> AcpCommand -> IO FilePath
resolveGrokWorkspace _ Login = getCurrentDirectory >>= canonicalizePath
resolveGrokWorkspace grokHome Logout = pure grokHome
resolveGrokWorkspace _ (AgentStdio dir) = canonicalizePath dir

hasGrokPolicyConflict :: FilePath -> AcpCommand -> [FilePath] -> IO Bool
hasGrokPolicyConflict grokHome command projectDirs =
  or <$> traverse entryExists (projectFiles ++ policyFiles)
  where
    policyFiles =
      map (grokHome </>) ["config.toml", ".env", ".envrc", ".mcp.json", ".grok"]
        ++ [dir </> name | dir <- [grokHome, "/etc/grok"], name <- ["managed_config.toml", "requirements.toml"]]
    projectFiles = case command of
      Login -> []
      Logout -> []
      AgentStdio _ -> grokProjectFiles projectDirs

resolveTrustedGrokExecutable
  :: UserID -> FilePath -> FilePath -> IO (Either AcpError ([FilePath], FilePath))
resolveTrustedGrokExecutable uid realHome projectRoot = do
  let outsideProject path =
        projectRoot == realHome
          || takeDirectory projectRoot == projectRoot
          || not (splitDirectories projectRoot `isPrefixOf` splitDirectories path)
      runner = T.unpack (externalAgentRunner (externalAgentConfig GrokAgent))
  paths <- getSearchPath >>= traverse canonicalizePath . filter isAbsolute
  trustedPath <- filterM (trustedPathEntry uid isDirectory) (filter outsideProject paths)
  candidates <- findExecutablesInDirectories trustedPath runner >>= traverse canonicalizePath
  trusted <- filterM (trustedPathEntry uid isRegularFile) (filter outsideProject candidates)
  pure $ case trusted of
    [] -> Left (AcpBinaryMissing runner)
    exe : _ -> Right (trustedPath, exe)

buildGrokChildEnv :: [FilePath] -> FilePath -> FilePath -> IO [(String, String)]
buildGrokChildEnv trustedPath realHome grokHome = do
  inherited <- catMaybes <$> traverse (\k -> fmap (k,) <$> lookupEnv k) grokEnvironment
  pure $
    [ ("PATH", intercalate [searchPathSeparator] trustedPath)
    , ("HOME", realHome)
    , ("GROK_HOME", grokHome)
    , ("GROK_DISABLE_AUTOUPDATER", "1")
    ] ++ disabledScanners ++ inherited

grokProjectDirectories :: FilePath -> IO (FilePath, [FilePath])
grokProjectDirectories workspace = do
  let parents = pathAncestors workspace
  gitMarkers <- traverse (entryExists . (</> ".git")) parents
  pure $ case break snd (zip parents gitMarkers) of
    (children, (root, _) : _) -> (root, map fst children ++ [root])
    _ -> (workspace, [workspace])

grokProjectFiles :: [FilePath] -> [FilePath]
grokProjectFiles dirs = [dir </> name | dir <- dirs, name <- [".grok", ".envrc", ".mcp.json"]]

grokPolicyError :: AcpError
grokPolicyError = AcpSetupError "Grok project configuration or managed policy could override OAuth or tool permissions."

pathAncestors :: FilePath -> [FilePath]
pathAncestors path =
  let parent = takeDirectory path
  in path : if parent == path then [] else pathAncestors parent

-- A sticky system directory can contain a user-owned bin directory (e.g. in
-- a private temporary HOME), but is unsafe as a PATH entry itself.
trustedPathEntry :: UserID -> (FileStatus -> Bool) -> FilePath -> IO Bool
trustedPathEntry uid expected path = check `catchIOError` const (pure False)
  where
    owned status = fileOwner status `elem` [uid, 0]
    writable status = fileMode status `intersectFileModes` 0o022 /= 0
    safeAncestor status = isDirectory status && owned status
      && (not (writable status) || fileMode status `intersectFileModes` 0o1000 /= 0)
    check = do
      entry <- getSymbolicLinkStatus path
      parents <- traverse getSymbolicLinkStatus (pathAncestors (takeDirectory path))
      pure (expected entry && owned entry && not (writable entry) && all safeAncestor parents)

-- An allowlist keeps vendor keys, custom endpoints, proxy settings and loader
-- overrides out of both the interactive login and the inference process.
grokEnvironment :: [String]
grokEnvironment =
  [ "LANG", "LC_ALL", "LC_CTYPE", "TERM", "TMPDIR", "USER", "LOGNAME"
  , "DISPLAY", "WAYLAND_DISPLAY", "XDG_RUNTIME_DIR", "DBUS_SESSION_BUS_ADDRESS"
  ]

disabledScanners :: [(String, String)]
disabledScanners =
  [ ("GROK_" ++ source ++ "_" ++ feature ++ "_ENABLED", "0")
  | source <- ["CLAUDE", "CURSOR"], feature <- ["AGENTS", "HOOKS", "MCPS", "RULES", "SKILLS"]
  ]

entryExists :: FilePath -> IO Bool
entryExists path = (True <$ getSymbolicLinkStatus path) `catchIOError` \err ->
  if isDoesNotExistError err then pure False else ioError err

runAcpLogin :: IO (Either Text ())
runAcpLogin = runAcpLoginFor AntigravityAgent

classifyAcpLoginResult :: ExternalAgent -> CmdSpec -> Either IOException ExitCode -> Either Text ()
classifyAcpLoginResult agent spec = \case
  Right ExitSuccess -> Right ()
  Left ex -> Left (renderAcpLoginStartError agent spec ex)
  Right (ExitFailure code) -> Left (renderAcpLoginExitError agent code)

renderAcpLoginStartError :: ExternalAgent -> CmdSpec -> IOException -> Text
renderAcpLoginStartError GrokAgent _ _ =
  "Grok OAuth login failed. Run `hach auth login xai` to retry."
renderAcpLoginStartError AntigravityAgent (RawCommand exe _) ex
  | isDoesNotExistError ex = renderAcpError (AcpBinaryMissing exe)
  | otherwise = "Failed to start Antigravity login (" <> T.pack exe <> "): " <> T.pack (displayException ex)
renderAcpLoginStartError AntigravityAgent (ShellCommand _) _ =
  "Failed to start Antigravity login."

renderAcpLoginExitError :: ExternalAgent -> Int -> Text
renderAcpLoginExitError GrokAgent _ =
  "Grok OAuth login failed. Run `hach auth login xai` to retry."
renderAcpLoginExitError AntigravityAgent code =
  "Antigravity login exited with code " <> T.pack (show code) <> ". Run `agy acp --login` to retry."

runAcpLoginFor :: ExternalAgent -> IO (Either Text ())
runAcpLoginFor agent = prepareAcpProcess agent Login >>= \case
  Left err -> pure (Left (renderAcpErrorFor agent err))
  Right command -> do
    res <- try $ do
      (_, _, _, ph) <- createProcess command
        { std_in = Inherit, std_out = Inherit, std_err = Inherit }
      waitForProcess ph
    pure (classifyAcpLoginResult agent (cmdspec command) res)

grokSignedIn :: IO (Either Text Bool)
grokSignedIn = do
  result <- try @IOException $ do
    home <- getHomeDirectory
    let auth = home </> ".hach" </> "xai" </> "auth.json"
    exists <- entryExists auth
    if not exists then pure False else do
      grokHome <- privateHachDirectory home >>= (`privateChild` "xai")
      isRegularFile <$> getSymbolicLinkStatus (grokHome </> "auth.json")
  pure (either (const (Left "Cannot inspect the private Grok credential store.")) Right result)

grokLogout :: IO (Either Text ())
grokLogout = prepareAcpProcess GrokAgent Logout >>= \case
  Left err -> pure (Left (renderAcpErrorFor GrokAgent err))
  Right command -> do
    result <- try @IOException $ withCreateProcess
      command { std_in = NoStream, std_out = NoStream, std_err = NoStream } $
      \_ _ _ ph -> timeout 15000000 (waitForProcess ph)
    pure $ case result of
      Right (Just ExitSuccess) -> Right ()
      _ -> Left "Grok Build could not sign out. Check your Grok CLI installation and try again."

antigravityAvailable :: IO Bool
antigravityAvailable = isJust <$> (resolveAcpExecutable >>= findExecutable)

antigravityLogout :: IO (Either Text ())
antigravityLogout = do
  tty <- hIsTerminalDevice stdin
  if not tty then pure (Left "Run agy in a terminal and enter /logout to sign out of Antigravity.")
  else do
    exe <- resolveAcpExecutable
    putStrLn "Enter /logout in the Antigravity CLI, then exit it to return to your shell."
    hFlush stdout
    result <- try @IOException $ withCreateProcess (proc exe []) (\_ _ _ -> waitForProcess)
    pure $ case result of
      Right ExitSuccess -> Right ()
      _ -> Left "Could not complete the Antigravity CLI handoff. Run agy and enter /logout."

data AcpClient = AcpClient
  { acAgent        :: !ExternalAgent
  , acWriteLock    :: !(MVar ())
  , acPending      :: !(TVar (Map JsonRpcId (TMVar (Either (Int, Text, Maybe Value) Value))))
  , acOnUpdate     :: !(TVar (Text -> AcpSessionUpdate -> IO ()))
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
startAcpClient = startAcpClientFor AntigravityAgent

classifyAcpSpawnError :: ExternalAgent -> CmdSpec -> IOException -> AcpError
classifyAcpSpawnError agent (RawCommand exe _) ex
  | isDoesNotExistError ex = AcpBinaryMissing exe
  | agent == AntigravityAgent =
      AcpProtocolError ("Failed to start `" <> T.pack exe <> " acp --stdio`: " <> T.pack (displayException ex))
classifyAcpSpawnError _ _ _ = AcpSetupError "Failed to start the ACP subprocess."

initSpawnedAcpClient
  :: ExternalAgent
  -> (Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle)
  -> IO (Either AcpError AcpClient)
initSpawnedAcpClient agent (Just inH, Just outH, Just errH, ph) = do
  mPid <- getPid ph
  Right <$> initAcpClient agent inH outH (Just errH) (Just ph) mPid
initSpawnedAcpClient _ _ =
  pure (Left (AcpSetupError "Failed to create stdio pipes for the ACP subprocess."))

startAcpClientFor :: ExternalAgent -> FilePath -> IO (Either AcpError AcpClient)
startAcpClientFor agent workspaceDir = prepareAcpProcess agent (AgentStdio workspaceDir) >>= \case
  Left err -> pure (Left err)
  Right command -> do
    res <- try @IOException $ createProcess command
      { std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe, create_group = True }
    either (pure . Left . classifyAcpSpawnError agent (cmdspec command)) (initSpawnedAcpClient agent) res

startAcpClientWithHandles :: Handle -> Handle -> IO AcpClient
startAcpClientWithHandles inH outH = initAcpClient AntigravityAgent inH outH Nothing Nothing Nothing

initAcpClient
  :: ExternalAgent
  -> Handle
  -> Handle
  -> Maybe Handle
  -> Maybe ProcessHandle
  -> Maybe ProcessGroupID
  -> IO AcpClient
initAcpClient agent inH outH mErrH mPh mPgid = do
  hSetBinaryMode inH True
  hSetBinaryMode outH True
  hSetBuffering inH LineBuffering
  forM_ mErrH (\h -> hSetBinaryMode h True)
  writeLock <- newMVar ()
  pendingVar <- newTVarIO Map.empty
  onUpdateVar <- newTVarIO (\_ _ -> pure ())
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
        { acAgent        = agent
        , acWriteLock    = writeLock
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
          | isEOFError ex -> finalizeAcpReader client mStderrAsync Nothing
          | otherwise ->
              finalizeAcpReader client mStderrAsync
                (Just (AcpProtocolError ("ACP stdout read failed: " <> T.pack (displayException ex))))
        Right rawLine -> handleReaderLine client mStderrAsync (stripTrailingCR rawLine) go

handleReaderLine :: AcpClient -> Maybe (Async ()) -> BS.ByteString -> IO () -> IO ()
handleReaderLine client mStderrAsync line continue
  | BS.null line = continue
  | otherwise = case parseAcpMessageFor (acAgent client) line of
      Left err -> finalizeAcpReader client mStderrAsync (Just (AcpProtocolError err))
      Right incoming -> do
        dispatchIncoming client incoming
        continue

stripTrailingCR :: BS.ByteString -> BS.ByteString
stripTrailingCR bs = if not (BS.null bs) && BS.last bs == 13 then BS.init bs else bs

finalizeAcpReader :: AcpClient -> Maybe (Async ()) -> Maybe AcpError -> IO ()
finalizeAcpReader AcpClient{..} mStderrAsync mReadErr = do
  forM_ mStderrAsync (timeout 500000 . wait)
  mCode <- waitAcpProcessExit acProcess acGroupVar
  stderrBytes <- readTVarIO acStderrBuf
  let stderrTxt = TE.decodeUtf8With TEE.lenientDecode stderrBytes
      err = classifyReaderFailure mCode stderrTxt mReadErr
  atomically $ modifyTVar' acClosed (<|> Just err)

waitAcpProcessExit :: Maybe ProcessHandle -> TVar (Maybe ProcessGroupID) -> IO (Maybe ExitCode)
waitAcpProcessExit Nothing _ = pure Nothing
waitAcpProcessExit (Just ph) groupVar = do
  code <- fromRight Nothing <$> trySync (timeout 500000 (waitForProcess ph))
  when (isJust code) $ atomically (writeTVar groupVar Nothing)
  pure code

classifyReaderFailure :: Maybe ExitCode -> Text -> Maybe AcpError -> AcpError
classifyReaderFailure mCode stderrTxt mReadErr = case classifyStderrError stderrTxt of
  Just classified -> classified
  Nothing -> case mReadErr of
    Just readErr | T.null (T.strip stderrTxt) && isNothing mCode -> readErr
    _ -> AcpProcessExited mCode stderrTxt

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

  AcpIncomingUpdate sid upd -> do
    handler <- readTVarIO acOnUpdate
    void (trySync (handler sid upd))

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
acpInitialize client = withSetupDeadline client $ do
  initialized <- sendRpcRequest client encodeInitialize (parseInitializeResultFor (acAgent client))
  case (acAgent client, initialized) of
    (GrokAgent, Right info)
      | airProtocolVersion info /= 1 ->
          pure (Left (AcpSetupError "Grok must support ACP protocol version 1."))
      | "cached_token" `notElem` airAuthMethods info ->
          pure (Left (AcpAuthError ""))
      | otherwise -> do
          authenticated <- sendRpcRequest client encodeCachedTokenAuth parseCachedTokenAuthResult
          pure (info <$ authenticated)
    _ -> pure initialized

withSetupDeadline :: AcpClient -> IO (Either AcpError a) -> IO (Either AcpError a)
withSetupDeadline client action = do
  outcome <- timeout 10000000 action
  case outcome of
    Just result -> pure result
    Nothing -> do
      let agent = externalAgentName (externalAgentConfig (acAgent client))
          err = AcpSetupError (agent <> " ACP session setup timed out.")
      atomically $ modifyTVar' (acClosed client) (<|> Just err)
      acpKillGroup client
      pure (Left err)

withSessionWorkspace
  :: AcpClient
  -> FilePath
  -> (FilePath -> IO (Either AcpError a))
  -> IO (Either AcpError a)
withSessionWorkspace client workspace action = withSetupDeadline client $ case acAgent client of
  AntigravityAgent -> action workspace
  GrokAgent -> do
    allowed <- try $ do
      path <- canonicalizePath workspace
      (_, dirs) <- grokProjectDirectories path
      configured <- or <$> traverse entryExists (grokProjectFiles dirs)
      pure (if configured then Nothing else Just path)
    case allowed of
      Right (Just path) -> action path
      Right Nothing -> pure (Left grokPolicyError)
      Left (_ :: IOException) -> pure (Left grokPolicyError)

acpNewSession :: AcpClient -> FilePath -> IO (Either AcpError AcpSessionResult)
acpNewSession client workspace = withSessionWorkspace client workspace $ \path ->
  sendRpcRequest client (`encodeSessionNew` path) parseSessionResult

acpLoadSession :: AcpClient -> Text -> FilePath -> IO (Either AcpError AcpSessionResult)
acpLoadSession client sid workspace = withSessionWorkspace client workspace $ \path ->
  sendRpcRequest client (\rid -> encodeSessionLoad rid sid path) (parseSessionLoadResult sid)

acpCloseSession :: AcpClient -> Text -> IO (Either AcpError ())
acpCloseSession client sid = sendRpcRequest client (`encodeSessionClose` sid) (const (Right ()))

acpSetModel :: AcpClient -> Text -> Text -> IO (Either AcpError ())
acpSetModel client sid modelId = withSetupDeadline client $
  sendRpcRequest client (\rid -> encodeSessionSetModel rid sid modelId) (const (Right ()))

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
  , "OPENCODE_API_KEY"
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
signalGroup sig pgid = void (trySync (signalProcessGroup sig pgid))

groupAlive :: ProcessGroupID -> IO Bool
groupAlive pgid = either (const False) (const True)
  <$> trySync (signalProcessGroup nullSignal pgid)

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
