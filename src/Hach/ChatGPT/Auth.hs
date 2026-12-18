module Hach.ChatGPT.Auth
  ( chatGPTLogin
  , chatGPTModels
  , chatGPTSignedIn
  , chatGPTLogout
  , chatGPTModelOptions
  , chatGPTToken
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (wait, waitEither, withAsync)
import Control.Exception (IOException, bracket, mask, try)
import Control.Monad (unless, void, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT(..), except, runExceptT, throwE)
import Crypto.Random (getRandomBytes)
import Data.Aeson (FromJSON, ToJSON, Value, decodeStrict', encode, withObject, (.:))
import Data.Aeson.Types (parseMaybe)
import Data.Bits ((.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64.URL as Base64
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as BL
import Data.Char (toLower)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime, addUTCTime, getCurrentTime)
import GHC.Generics (Generic)
import Hach.Types (EffortLevel)
import Hach.ChatGPT.Protocol
import Hach.ChatGPT.Store (readCredentialRecord, withCredentialLock, writeCredentialRecord)
import Hach.CredentialStore (Credential(ChatGPTRecord), removeRecord)
import Hach.HTTP (tryNewHTTPManager)
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types (hAccept, hAuthorization, renderQuery, statusCode)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as Socket
import Numeric (showHex)
import System.Exit (ExitCode(..))
import System.Info (os)
import System.IO (hPutStrLn, stderr)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Process (ProcessHandle, StdStream(NoStream), createProcess, getPid, getProcessExitCode,
                       proc, std_err, std_in, std_out, terminateProcess, waitForProcess)
import System.Timeout (timeout)

data CredentialRecord = CredentialRecord
  { hostId :: Text
  , registration :: Maybe Registration
  } deriving (Generic)

data Registration = Registration
  { clientId :: Text
  , session :: Maybe Session
  } deriving (Generic)

data Session = Session
  { subject :: Text
  , sessionState :: SessionState
  } deriving (Generic)

data SessionState
  = Authorized Credentials
  | AwaitingIdentity Rotation
  | SignInRequired
  deriving (Generic)

data Rotation = Rotation
  { nextCredentials :: Credentials
  , nextIdentity :: Text
  , receivedAt :: UTCTime
  } deriving (Generic)

instance FromJSON CredentialRecord
instance ToJSON CredentialRecord
instance FromJSON Registration
instance ToJSON Registration
instance FromJSON Session
instance ToJSON Session
instance FromJSON SessionState
instance ToJSON SessionState
instance FromJSON Rotation
instance ToJSON Rotation

type Auth = ExceptT Text IO

chatGPTLogin :: IO (Either Text ())
chatGPTLogin = withCredentialLock $ runExceptT $ do
  current <- loadRecord >>= maybe createRecord pure
  let previous = registration current
      savedClient = clientId <$> previous
  keys <- discoverKeys
  state <- lift randomChallenge
  nonce <- lift randomChallenge
  verifier <- lift randomChallenge
  (redirect, callback) <- browserCallback current state nonce verifier
  let cid = issuedClientId callback
      registered = current { registration = Just (Registration cid (previous >>= session)) }
  when (savedClient == Nothing) (saveRecord registered)
  (now, raw) <- exchange
    [ ("grant_type", "authorization_code"), ("client_id", TE.encodeUtf8 cid)
    , ("code", authorizationCode callback), ("code_verifier", verifier)
    , ("redirect_uri", redirect)
    ] >>= require grantRejected
  grant <- except (tokenGrant now Nothing raw)
  idToken <- require "ChatGPT did not return an ID token." (identityToken grant)
  account <- checkIdentity keys now cid (Just nonce) idToken
  forPreviousSubject (previous >>= session) account
  saveRecord current { registration = Just (Registration cid (Just (Session account (Authorized (credentials grant))))) }

chatGPTSignedIn :: IO (Either Text Bool)
chatGPTSignedIn = runExceptT $ do
  record <- loadRecord
  pure $ case sessionState <$> (record >>= registration >>= session) of
    Just Authorized{} -> True
    Just AwaitingIdentity{} -> True
    _ -> False

chatGPTLogout :: IO (Either Text Bool)
chatGPTLogout = withCredentialLock (removeRecord ChatGPTRecord)

chatGPTToken :: IO (Either Text Text)
chatGPTToken = withCredentialLock $ runExceptT $ do
  current <- loadRecord >>= require signInRequired
  registered <- require signInRequired (registration current)
  connected <- require signInRequired (session registered)
  let cid = clientId registered
      persist state = saveRecord current
        { registration = Just registered { session = Just connected { sessionState = state } } }
  now <- lift getCurrentTime
  usable <- case sessionState connected of
    SignInRequired -> throwE signInRequired
    AwaitingIdentity rotation -> finishRotation persist cid connected rotation
    Authorized active
      | expiresAt active > addUTCTime 60 now -> pure active
      | maybe False (> now) (refreshAfter active) -> pure active
      | otherwise -> do
          outcome <- refresh persist cid active
          either pure (finishRotation persist cid connected) outcome
  after <- lift getCurrentTime
  if expiresAt usable > after
    then pure (accessToken usable)
    else throwE "The ChatGPT access token expired before it could be used. Try again shortly."

chatGPTModels :: IO (Either Text [Text])
chatGPTModels = fmap (fmap (map fst)) chatGPTModelOptions

chatGPTModelOptions :: IO (Either Text [(Text, Maybe [EffortLevel])])
chatGPTModelOptions = runExceptT $ do
  token <- ExceptT chatGPTToken
  request <- officialRequest (resource <> "/models")
  raw <- requestJSON "ChatGPT model discovery" request
    { HTTP.requestHeaders = [(hAuthorization, "Bearer " <> TE.encodeUtf8 token)] }
  except (modelOptionsWithCredential (Just token) raw)

refresh :: (SessionState -> Auth ()) -> Text -> Credentials -> Auth (Either Credentials Rotation)
refresh persist cid previous = ExceptT $ mask $ \restore -> runExceptT $ do
  exchanged <- ExceptT $ restore $ runExceptT $ exchange
    [ ("grant_type", "refresh_token")
    , ("client_id", TE.encodeUtf8 cid)
    , ("refresh_token", TE.encodeUtf8 (refreshToken previous))
    ]
  case exchanged of
    Nothing -> persist SignInRequired >> throwE grantRejected
    Just (time, raw) -> case tokenGrant time (Just (grantedScopes previous)) raw of
      Left failure -> persist SignInRequired >> throwE failure
      Right grant -> case identityToken grant of
        Nothing -> do
          persist (Authorized (credentials grant))
          pure (Left (credentials grant))
        Just identity -> do
          let rotation = Rotation (credentials grant) identity time
          -- The exchange consumed the previous grant. Keep its replacement through a JWKS outage.
          persist (AwaitingIdentity rotation)
          pure (Right rotation)

finishRotation :: (SessionState -> Auth ()) -> Text -> Session -> Rotation -> Auth Credentials
finishRotation persist cid connected rotation = do
  keys <- discoverKeys
  account <- checkIdentity keys (receivedAt rotation) cid Nothing (nextIdentity rotation)
  forPreviousSubject (Just connected) account
  let updated = nextCredentials rotation
  persist (Authorized updated)
  pure updated

forPreviousSubject :: Maybe Session -> Text -> Auth ()
forPreviousSubject previous account =
  when (maybe False ((/= account) . subject) previous) $
    throwE "ChatGPT returned a different account. Sign in to the original account again."

checkIdentity :: HTTP.Request -> UTCTime -> Text -> Maybe ByteString -> Text -> Auth Text
checkIdentity request time cid nonce token = do
  jwks <- requestJSON "ChatGPT identity verification" request
  except (verifyIdentity time cid nonce jwks token)

discoverKeys :: Auth HTTP.Request
discoverKeys = do
  request <- officialRequest (issuer <> "/.well-known/openid-configuration")
  value <- requestJSON "ChatGPT sign-in discovery" request
  let parse = withObject "OpenID discovery" $ \obj -> (,) <$> obj .: "issuer" <*> obj .: "jwks_uri"
  (actualIssuer, jwksURI) <- require invalid (parseMaybe parse value)
  unless (actualIssuer == issuer && (issuer <> "/") `T.isPrefixOf` jwksURI) (throwE invalid)
  jwks <- officialRequest jwksURI
  unless (HTTP.secure jwks && HTTP.host jwks == "auth.openai.com" && HTTP.port jwks == 443
          && null (HTTP.requestHeaders jwks)) (throwE invalid)
  pure jwks
  where invalid = "ChatGPT sign-in discovery returned an unexpected issuer or signing-key endpoint."

exchange :: [(ByteString, ByteString)] -> Auth (Maybe (UTCTime, Value))
exchange form = do
  base <- officialRequest (issuer <> "/api/accounts/oauth/token")
  let operation = "ChatGPT token exchange"
      request = HTTP.urlEncodedBody (("resource", TE.encodeUtf8 resource) : form) base
  (status, body) <- requestJSONResponse operation request
  now <- lift getCurrentTime
  case status of
    200 -> Just . (now,) <$> require (operation <> " returned invalid JSON.") body
    _ | status `elem` [400, 401, 403]
      , Just code <- body >>= parseMaybe (withObject "OAuth error" (.: "error"))
      , code `elem` unusableGrants -> pure Nothing
    400 -> throwE grantRejected
    _ -> throwE (httpFailure operation status)
  where
    unusableGrants :: [Text]
    unusableGrants =
      [ "invalid_grant", "invalid_refresh_token", "token_expired", "refresh_token_expired"
      , "refresh_token_invalidated", "refresh_token_reused"
      ]

grantRejected :: Text
grantRejected = "OpenAI rejected the ChatGPT authorization grant. Sign in with ChatGPT again."

officialRequest :: Text -> Auth HTTP.Request
officialRequest url = ExceptT $ do
  parsed <- try @HTTP.HttpException (HTTP.parseRequest (T.unpack url))
  pure $ case parsed of
    Left _ -> Left "ChatGPT supplied an invalid service URL."
    Right request -> Right request { HTTP.redirectCount = 0, HTTP.checkResponse = \_ _ -> pure () }

requestJSON :: Text -> HTTP.Request -> Auth Value
requestJSON operation request = do
  (status, body) <- requestJSONResponse operation request
  if status == 200
    then require (operation <> " returned invalid JSON.") body
    else throwE (httpFailure operation status)

requestJSONResponse :: Text -> HTTP.Request -> Auth (Int, Maybe Value)
requestJSONResponse operation request = do
  manager <- ExceptT $ tryNewHTTPManager tlsManagerSettings
    { HTTP.managerRetryableException = const False, HTTP.managerIdleConnectionCount = 0 }
  result <- lift $ try @HTTP.HttpException $ timeout 20000000 $
    HTTP.withResponse request
      { HTTP.requestHeaders = (hAccept, "application/json") : HTTP.requestHeaders request }
      manager $ \response -> do
        body <- readJSONBody (HTTP.responseBody response) 1048576 []
        pure (statusCode (HTTP.responseStatus response), body)
  case result of
    Right (Just response) -> pure response
    _ -> throwE (operation <> " could not reach OpenAI. Try again shortly.")

httpFailure :: Text -> Int -> Text
httpFailure operation status = case status of
  401 -> operation <> " was rejected by OpenAI. Sign in with ChatGPT again."
  403 -> operation <> " was denied by OpenAI. Check your ChatGPT plan permissions."
  429 -> operation <> " was rate limited. Try again shortly."
  _ -> operation <> " failed with HTTP " <> T.pack (show status) <> "."

readJSONBody :: HTTP.BodyReader -> Int -> [ByteString] -> IO (Maybe Value)
readJSONBody reader remaining chunks = do
  chunk <- HTTP.brRead reader
  if BS.null chunk
    then pure (decodeStrict' (BS.concat (reverse chunks)))
    else if BS.length chunk > remaining
      then pure Nothing
      else readJSONBody reader (remaining - BS.length chunk) (chunk : chunks)

saveRecord :: CredentialRecord -> Auth ()
saveRecord = ExceptT . writeCredentialRecord . BL.toStrict . encode

loadRecord :: Auth (Maybe CredentialRecord)
loadRecord = do
  stored <- ExceptT readCredentialRecord
  case stored of
    Nothing -> pure Nothing
    Just bytes -> do
      current <- require invalid (decodeStrict' bytes)
      unless ("urn:uuid:" `T.isPrefixOf` hostId current
              && maybe True (validClientId . clientId) (registration current)) (throwE invalid)
      pure (Just current)
  where invalid = "Hach could not read its ChatGPT credential record."

createRecord :: Auth CredentialRecord
createRecord = do
  bytes <- lift (getRandomBytes 16)
  let hex byte = case showHex byte "" of
        [digit] -> ['0', digit]
        digits -> digits
      octet i = BS.index bytes i
      uuidByte 6 = (octet 6 .&. 15) .|. 64
      uuidByte 8 = (octet 8 .&. 63) .|. 128
      uuidByte i = octet i
      groupOf = concatMap (hex . uuidByte)
      uuid = T.intercalate "-" (map (T.pack . groupOf) [[0..3], [4..5], [6..7], [8..9], [10..15]])
      current = CredentialRecord ("urn:uuid:" <> uuid) Nothing
  saveRecord current
  pure current

randomChallenge :: IO ByteString
randomChallenge = Base64.encodeUnpadded <$> getRandomBytes 32

signInRequired :: Text
signInRequired = "Sign in with ChatGPT before using your plan."

require :: Text -> Maybe a -> Auth a
require message = maybe (throwE message) pure

callbackPath :: ByteString
callbackPath = "/auth/callback"

sessionRequiresSignIn :: SessionState -> Bool
sessionRequiresSignIn = \case
  Authorized _ -> False
  AwaitingIdentity _ -> False
  SignInRequired -> True

registrationNeedsConsent :: Maybe Registration -> Bool
registrationNeedsConsent = maybe False (maybe True (sessionRequiresSignIn . sessionState) . session)

authorizeUrl :: CredentialRecord -> ByteString -> ByteString -> ByteString -> ByteString -> ByteString
authorizeUrl record redirect state nonce verifier =
  let savedClient = clientId <$> registration record
      params =
        [ ("client_id", maybe "dynamic_agent_client" TE.encodeUtf8 savedClient)
        , ("ext_agent_host_id", TE.encodeUtf8 (hostId record))
        , ("redirect_uri", redirect), ("response_type", "code")
        , ("scope", TE.encodeUtf8 (T.unwords (planScopes ++ ["profile", "email"])))
        , ("resource", TE.encodeUtf8 resource), ("state", state), ("nonce", nonce)
        , ("code_challenge_method", "S256"), ("code_challenge", pkceChallenge verifier)
        ] ++ [("agent_name_hint", "Hach") | savedClient == Nothing]
          ++ [("prompt", "consent") | registrationNeedsConsent (registration record)]
  in TE.encodeUtf8 issuer <> "/api/accounts/authorize" <> renderQuery True
       (map (\(name, value) -> (name, Just value)) params)

awaitBrowserSignIn
  :: Socket.Socket -> ByteString -> ByteString -> Maybe Text -> ByteString
  -> IO (Either Text AuthorizationCode)
awaitBrowserSignIn listener host state savedClient url = do
  callback <- timeout 180000000 $
    withAsync (awaitCallback listener host state savedClient) $ \received ->
      withAsync (openBrowser url) $ \opener -> waitEither received opener >>= \case
        Left result -> pure result
        Right True -> wait received
        Right False -> pure (Left "Hach could not open your browser for ChatGPT sign-in.")
  pure (fromMaybe (Left "ChatGPT sign-in timed out. Start ChatGPT sign-in again.") callback)

browserCallback :: CredentialRecord -> ByteString -> ByteString -> ByteString -> Auth (ByteString, AuthorizationCode)
browserCallback record state nonce verifier = ExceptT $ do
  result <- try @IOException $ bracket (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol)
    Socket.close $ \listener -> do
      Socket.bind listener (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
      Socket.listen listener 8
      port <- Socket.socketPort listener
      let host = "127.0.0.1:" <> B8.pack (show port)
          redirect = "http://" <> host <> callbackPath
          savedClient = clientId <$> registration record
          url = authorizeUrl record redirect state nonce verifier
      hPutStrLn stderr "Complete ChatGPT sign-in in your browser."
      fmap (redirect,) <$> awaitBrowserSignIn listener host state savedClient url
  pure (either (const (Left "Hach could not start or reach the local ChatGPT sign-in listener.")) id result)

openBrowser :: ByteString -> IO Bool
openBrowser url = do
  let command = if os == "darwin" then "/usr/bin/open" else "/usr/bin/xdg-open"
  let process = (proc command [B8.unpack url]) { std_in = NoStream, std_out = NoStream, std_err = NoStream }
      start = do
        (_, _, _, child) <- createProcess process
        pure child
  result <- try @IOException (bracket start stopOpener observeExit)
  pure (result == Right ExitSuccess)

-- A blocking waitForProcess can delay cancellation until the browser closes.
observeExit :: ProcessHandle -> IO ExitCode
observeExit child = getProcessExitCode child >>= \case
  Just status -> pure status
  Nothing -> threadDelay 50000 >> observeExit child

stopOpener :: ProcessHandle -> IO ()
stopOpener child = do
  terminateProcess child
  exited <- timeout 500000 (observeExit child)
  case exited of
    Just _ -> pure ()
    Nothing -> do
      getPid child >>= mapM_ (signalProcess sigKILL)
      void (waitForProcess child)

awaitCallback :: Socket.Socket -> ByteString -> ByteString -> Maybe Text -> IO (Either Text AuthorizationCode)
awaitCallback listener host state expectedClient = do
  outcome <- bracket (Socket.accept listener) (Socket.close . fst) $ \(connection, _) -> do
    request <- try @IOException (timeout 3000000 (readHeaders connection BS.empty))
    let callback = either (const Nothing) id request >>= id >>= callbackQuery host
          >>= authorizationCallback state expectedClient
    _ <- try @IOException (timeout 1000000 (reply connection callback))
    pure callback
  maybe (awaitCallback listener host state expectedClient) pure outcome
  where
    reply connection Nothing = Socket.sendAll connection
      "HTTP/1.1 400 Bad Request\r\nConnection: close\r\nCache-Control: no-store\r\nContent-Length: 0\r\n\r\n"
    reply connection (Just _) = Socket.sendAll connection
      ("HTTP/1.1 200 OK\r\nConnection: close\r\nCache-Control: no-store\r\nReferrer-Policy: no-referrer\r\n"
      <> "Content-Type: text/html; charset=utf-8\r\n"
      <> "Content-Security-Policy: default-src 'none'; base-uri 'none'; frame-ancestors 'none'; script-src 'sha256-B+VsP2M8tIiwXxgZyoY6UOrVW4lp3As102Hv9L9JypA='\r\n"
      <> "X-Content-Type-Options: nosniff\r\n\r\n"
      <> "<!doctype html><title>ChatGPT sign-in</title><p>Return to Hach to check the result.</p>"
      <> "<script>history.replaceState(null,'','/auth/complete')</script>")

readHeaders :: Socket.Socket -> ByteString -> IO (Maybe ByteString)
readHeaders connection input
  | BS.length input > 16384 = pure Nothing
  | not (BS.null end) = pure (Just headers)
  | otherwise = do
      chunk <- Socket.recv connection 2048
      if BS.null chunk then pure Nothing else readHeaders connection (input <> chunk)
  where (headers, end) = BS.breakSubstring "\r\n\r\n" input

callbackQuery :: ByteString -> ByteString -> Maybe ByteString
callbackQuery expectedHost request = case map (B8.dropWhileEnd (== '\r')) (B8.lines request) of
  requestLine : headers
    | [method, target, version] <- B8.split ' ' requestLine
    , method == "GET" && version == "HTTP/1.1"
    , [expectedHost] == [B8.dropWhile (== ' ') (BS.drop 1 value) | header <- headers
      , let (name, value) = B8.break (== ':') header, B8.map toLower name == "host"]
    , let (path, query) = B8.break (== '?') target
    , path == callbackPath -> Just query
  _ -> Nothing
