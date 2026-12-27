{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A scripted loopback Chat Completions server that records requests.
--
-- The fixture answers one request per connection, in script order, unless
-- a 'ReplyKeepAlive' leaves the connection open for the next one. Once the
-- script is exhausted every further request is recorded and answered with an
-- error at once, so an unexpected request fails a test promptly instead of
-- hanging it. Everything is torn down when the scope exits.
module Hach.InferenceFixture
  ( -- * Fixture
    Fixture
  , FixtureReply(..)
  , CapturedRequest(..)
  , withInferenceFixture
  , fixturePort
  , fixtureRoot
  , fixtureBaseUrl
  , fixtureRequests
  , awaitRequestCount
  , requestHeader
  , requestJson
  , jsonAt
    -- * Canned replies
  , reply
  , replyJson
  , completion
  , completionWith
  , toolCallCompletion
  , toolCall
  , usage
  , keepAlive
    -- * Sandbox
  , withSandbox
  , sandboxEnvironment
  , sandboxSessionsDir
  , writeWorkspaceFile
  , launcherDecision
  , trustWorkspace
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (Async, async, asyncWithUnmask, cancel, mapConcurrently)
import Control.Concurrent.MVar
import Control.Exception (bracket, bracketOnError, finally, mask_)
import Control.Monad (forM_, forever, unless, when)
import Crypto.Hash (Digest, SHA256, hash)
import Data.Aeson (Value, object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as LBS
import Data.Char (toLower)
import Data.IORef
import Data.List (isPrefixOf)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.Socket
import qualified Network.Socket.ByteString as NSB
import System.Directory
  ( canonicalizePath, createDirectory, createDirectoryIfMissing, getTemporaryDirectory
  , removeDirectoryRecursive
  )
import System.Environment (getEnvironment)
import System.FilePath ((</>), takeDirectory)
import qualified System.Posix.Files as Posix
import System.Posix.Temp (mkdtemp)
import System.Timeout (timeout)

--------------------------------------------------------------------------------
-- Fixture
--------------------------------------------------------------------------------

-- | One HTTP request as received.
data CapturedRequest = CapturedRequest
  { crMethod  :: !BS.ByteString
  , crPath    :: !BS.ByteString
  , crHeaders :: ![(BS.ByteString, BS.ByteString)]  -- ^ Names lowercased.
  , crBody    :: !BS.ByteString
  } deriving (Show, Eq)

-- | What the fixture does with the next request.
data FixtureReply
  = Reply !Int ![(BS.ByteString, BS.ByteString)] !LBS.ByteString
    -- ^ Status, extra headers, body.
  | Stall
    -- ^ Hold the connection open, never answering, until the fixture closes.
  | ReplyKeepAlive !Int ![(BS.ByteString, BS.ByteString)] !LBS.ByteString
    -- ^ As 'Reply', but keep the connection open for the next request.
  | After !(MVar ()) !FixtureReply
  | Hangup
    -- ^ Read the request, then close the connection without answering.

data Fixture = Fixture
  { fxPort     :: !PortNumber
  , fxRequests :: !(IORef [CapturedRequest])  -- ^ Newest first.
  }

fixturePort :: Fixture -> Int
fixturePort = fromIntegral . fxPort

-- | @http://127.0.0.1:PORT@, without a path.
fixtureRoot :: Fixture -> Text
fixtureRoot fx = "http://127.0.0.1:" <> T.pack (show (fixturePort fx))

-- | A conventional API root: @http://127.0.0.1:PORT/v1@.
fixtureBaseUrl :: Fixture -> Text
fixtureBaseUrl fx = fixtureRoot fx <> "/v1"

-- | Requests received so far, oldest first.
fixtureRequests :: Fixture -> IO [CapturedRequest]
fixtureRequests fx = reverse <$> readIORef (fxRequests fx)

-- | Wait (bounded) until at least @n@ requests have arrived.
awaitRequestCount :: Fixture -> Int -> IO Bool
awaitRequestCount fx n = fmap (maybe False (const True)) . timeout 30000000 $ loop
  where
    loop = do
      count <- length <$> readIORef (fxRequests fx)
      when (count < n) (threadDelay 20000 >> loop)

requestHeader :: BS.ByteString -> CapturedRequest -> Maybe BS.ByteString
requestHeader name = lookup (BC.map toLower name) . crHeaders

requestJson :: CapturedRequest -> Maybe Value
requestJson = Aeson.decodeStrict . crBody

-- | Follow object keys through a JSON value.
jsonAt :: [Text] -> Value -> Maybe Value
jsonAt [] v = Just v
jsonAt (k : ks) (Aeson.Object o) = KM.lookup (Key.fromText k) o >>= jsonAt ks
jsonAt _ _ = Nothing

-- | Serve the script on an ephemeral loopback port for the duration of the
-- action.
withInferenceFixture :: [FixtureReply] -> (Fixture -> IO a) -> IO a
withInferenceFixture script action =
  bracket openListener close $ \listener -> do
    port <- socketPort listener
    requests <- newIORef []
    remaining <- newMVar script
    handlers <- newIORef []
    let fixture = Fixture port requests
        serve conn = do
          mReq <- readRequest conn
          forM_ mReq $ \req -> do
            atomicModifyIORef' requests (\rs -> (req : rs, ()))
            next <- modifyMVar remaining $ \case
              (r : rs) -> pure (rs, Just r)
              [] -> pure ([], Nothing)
            let respond = \case
                  Reply status headers body -> sendResponse conn True status headers body
                  ReplyKeepAlive status headers body -> sendResponse conn False status headers body >> serve conn
                  After signal response -> readMVar signal >> respond response
                  Hangup -> pure ()
                  Stall -> forever (threadDelay 1000000)
            maybe (sendResponse conn True 599 [] "{\"error\":{\"message\":\"fixture: unexpected request beyond the script\"}}") respond next
        acceptLoop = forever $
          bracketOnError (accept listener) (close . fst) $ \(conn, _) ->
            mask_ $ do
              handler <- asyncWithUnmask (\unmask -> unmask (serve conn) `finally` close conn)
              atomicModifyIORef' handlers (\hs -> (handler : hs, ()))
        cancelWithTimeout :: Async () -> IO Bool
        cancelWithTimeout a = isJust <$> timeout 5000000 (cancel a)
        cleanupHandlers = do
          hs <- atomicModifyIORef' handlers (\cur -> ([], cur))
          and <$> mapConcurrently cancelWithTimeout hs
        cleanupAcceptor acceptor = do
          accRef <- newIORef False
          (cancelWithTimeout acceptor >>= writeIORef accRef)
            `finally` do
              handlersOk <- cleanupHandlers
              accOk <- readIORef accRef
              unless (accOk && handlersOk) $
                fail "InferenceFixture teardown timed out"
    bracket (async acceptLoop) cleanupAcceptor (\_ -> action fixture)
  where
    openListener =
      bracketOnError (socket AF_INET Stream defaultProtocol) close $ \sock -> do
        setSocketOption sock ReuseAddr 1
        bind sock (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
        listen sock 16
        pure sock

-- | Read one request: headers to the blank line, then Content-Length bytes.
readRequest :: Socket -> IO (Maybe CapturedRequest)
readRequest conn = go BS.empty
  where
    go acc = case BS.breakSubstring "\r\n\r\n" acc of
      (headPart, rest) | not (BS.null rest) -> do
        let headerLines = BC.lines (BC.filter (/= '\r') headPart)
            (requestLine, headerFields) = case headerLines of
              (l : ls) -> (l, ls)
              [] -> ("", [])
            headers =
              [ (BC.map toLower (BC.strip name), BC.strip (BC.drop 1 value))
              | field <- headerFields
              , let (name, value) = BC.break (== ':') field
              ]
            len = maybe 0 fst (lookup "content-length" headers >>= BC.readInt)
            (method, pathPart) = case BC.words requestLine of
              (m : p : _) -> (m, p)
              _ -> ("", "")
        body <- readBody (BS.drop 4 rest) len
        pure (Just (CapturedRequest method pathPart headers body))
      _ -> do
        chunk <- NSB.recv conn 65536
        if BS.null chunk then pure Nothing else go (acc <> chunk)

    readBody acc len
      | BS.length acc >= len = pure (BS.take len acc)
      | otherwise = do
          chunk <- NSB.recv conn 65536
          if BS.null chunk then pure acc else readBody (acc <> chunk) len

sendResponse :: Socket -> Bool -> Int -> [(BS.ByteString, BS.ByteString)] -> LBS.ByteString -> IO ()
sendResponse conn closeAfter status headers body =
  NSB.sendAll conn $ BS.concat $
    [ "HTTP/1.1 ", BC.pack (show status), " Fixture\r\n"
    , "Content-Length: ", BC.pack (show (LBS.length body)), "\r\n"
    ]
    ++ [ "Connection: close\r\n" | closeAfter ]
    ++ [ name <> ": " <> value <> "\r\n" | (name, value) <- headers ]
    ++ [ "\r\n", LBS.toStrict body ]

--------------------------------------------------------------------------------
-- Canned replies
--------------------------------------------------------------------------------

reply :: Int -> LBS.ByteString -> FixtureReply
reply status = Reply status [("Content-Type", "text/plain")]

replyJson :: Int -> Value -> FixtureReply
replyJson status = Reply status [("Content-Type", "application/json")] . Aeson.encode

-- | A standard assistant text completion with no usage block.
completion :: Text -> FixtureReply
completion text = completionWith text Nothing

-- | A standard assistant text completion with an optional usage block.
completionWith :: Text -> Maybe Value -> FixtureReply
completionWith text mUsage = replyJson 200 $ object $
  [ "id" .= ("chatcmpl-fixture" :: Text)
  , "object" .= ("chat.completion" :: Text)
  , "choices" .=
      [ object
          [ "index" .= (0 :: Int)
          , "message" .= object ["role" .= ("assistant" :: Text), "content" .= text]
          , "finish_reason" .= ("stop" :: Text)
          ]
      ]
  ] ++ maybe [] (\u -> ["usage" .= u]) mUsage

-- | A completion whose first choice asks for tool calls.
toolCallCompletion :: [Value] -> Maybe Value -> FixtureReply
toolCallCompletion calls mUsage = replyJson 200 $ object $
  [ "choices" .=
      [ object
          [ "index" .= (0 :: Int)
          , "message" .= object
              [ "role" .= ("assistant" :: Text)
              , "content" .= Aeson.Null
              , "tool_calls" .= calls
              ]
          , "finish_reason" .= ("tool_calls" :: Text)
          ]
      ]
  ] ++ maybe [] (\u -> ["usage" .= u]) mUsage

-- | One function tool call; arguments are given as a JSON value and sent
-- as the usual JSON-encoded string.
toolCall :: Text -> Text -> Value -> Value
toolCall callId name args = object
  [ "id" .= callId
  , "type" .= ("function" :: Text)
  , "function" .= object
      [ "name" .= name
      , "arguments" .= T.pack (BC.unpack (LBS.toStrict (Aeson.encode args)))
      ]
  ]

-- | A usage block; the cost is included only when given.
usage :: Int -> Int -> Maybe Double -> Value
usage promptTokens completionTokens mCost = object $
  [ "prompt_tokens" .= promptTokens
  , "completion_tokens" .= completionTokens
  , "total_tokens" .= (promptTokens + completionTokens)
  ] ++ maybe [] (\c -> ["cost" .= c]) mCost

-- | Send a reply without closing the connection, so the client may reuse it.
keepAlive :: FixtureReply -> FixtureReply
keepAlive (Reply status headers body) = ReplyKeepAlive status headers body
keepAlive other = other

-- | The inherited environment with every inference and proxy variable
-- removed, home and user configuration isolated in the directory around
-- the workspace, the threaded runtime limited, and the given variables
-- added.
--
-- The workspace sits under its sandboxed HOME (its parent directory), as
-- in production. In particular the /goal trust ancestor walk is bounded by
-- HOME, so it stops at the sandbox instead of escaping to the real home
-- directory when TMPDIR is home-located (issue #413).
sandboxEnvironment :: FilePath -> [(String, String)] -> IO [(String, String)]
sandboxEnvironment workspace extra = do
  inherited <- getEnvironment
  let home = takeDirectory workspace
  createDirectoryIfMissing True home
  pure $
    extra
      ++ filter (not . overridden . fst)
         [ ("HOME", home)
         , ("CLAUDE_CONFIG_DIR", home </> ".claude")
         , ("GHCRTS", "-N2")
         , ("NO_PROXY", "*")
         , ("no_proxy", "*")
         ]
      ++ filter (not . cleared . fst) inherited
  where
    overridden name = name `elem` map fst extra
    cleared name =
      overridden name
        || name `elem`
             [ "HOME", "CLAUDE_CONFIG_DIR", "GHCRTS", "HACH_PROVIDER"
             , "http_proxy", "https_proxy", "HTTP_PROXY", "HTTPS_PROXY"
             , "ALL_PROXY", "all_proxy", "NO_PROXY", "no_proxy"
             , "HACH_GOAL_TRUST", "HACH_GOAL_EVALUATOR_MODEL"
             , "HACH_GOAL_EVALUATOR_PROVIDER", "HACH_GOAL_EVALUATOR_EFFORT"
             , "HACH_GOAL_NO_PROGRESS_LIMIT"
             ]
        || "OPENROUTER_" `isPrefixOf` name
        || "OPENAI_" `isPrefixOf` name
        || "OPENCODE_" `isPrefixOf` name
        || "HACH_CRITIC_" `isPrefixOf` name

-- | A fresh empty workspace inside a fresh home directory, removed
-- afterwards.
withSandbox :: (FilePath -> IO a) -> IO a
withSandbox action = do
  tmp <- getTemporaryDirectory >>= canonicalizePath
  bracket (mkdtemp (tmp </> "hach-inference-test")) removeDirectoryRecursive $ \home -> do
    let workspace = home </> "workspace"
    createDirectory workspace
    action workspace

-- The path expected on disk for a process launched by sandboxEnvironment.
sandboxSessionsDir :: FilePath -> IO FilePath
sandboxSessionsDir workspace = do
  canonical <- canonicalizePath workspace
  home <- canonicalizePath (takeDirectory workspace)
  st <- Posix.getFileStatus canonical
  let identity = show (Posix.deviceID st) <> ":" <> show (Posix.fileID st)
      project = hash (TE.encodeUtf8 (T.pack (canonical <> "\NUL" <> identity))) :: Digest SHA256
  pure (home </> ".hach" </> "sessions" </> show project)

launcherDecision :: Bool -> FilePath -> IO (String, String)
launcherDecision trusted workspace = do
  root <- canonicalizePath workspace
  pure ("HACH_GOAL_TRUST", T.unpack (TE.decodeUtf8 (LBS.toStrict (Aeson.encode (object [Key.fromString root .= trusted])))))

-- | The launcher environment entry that approves a workspace.
trustWorkspace :: FilePath -> IO (String, String)
trustWorkspace = launcherDecision True

writeWorkspaceFile :: FilePath -> FilePath -> Text -> IO ()
writeWorkspaceFile workspace relative contents = do
  let path = workspace </> relative
  createDirectoryIfMissing True (takeDirectory path)
  BS.writeFile path (BC.pack (T.unpack contents))
