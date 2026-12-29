{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Hach.WebFetch
  ( fetchWebText
  , isPublicWebFetchAddress
  , resolveWebFetchReference
  ) where

import Hach.Exception (trySync)
import Control.Exception (bracketOnError)
import Control.Monad (unless)
import Data.Bits (shiftL, shiftR)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BSL
import Data.Default (def)
import Data.List (find)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Network.HTTP.Client
  ( BodyReader
  , ManagerSettings(..)
  , Request(..)
  , Response(..)
  , brReadSome
  , makeConnection
  , newManager
  , noProxy
  , parseRequest
  , redirectCount
  , socketConnection
  , strippedHostName
  , withResponse
  )
import Network.HTTP.Client.Internal
  ( Connection
  , managerProxyInsecure
  , managerProxySecure
  , managerTlsProxyConnection
  )
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types (hLocation, statusCode, statusIsSuccessful)
import Network.URI
  ( URI(..)
  , URIAuth(..)
  , parseURI
  , parseURIReference
  , relativeTo
  , uriToString
  )
import qualified Network.Connection as NC
import qualified Network.Socket as NS
import System.Timeout (timeout)

data WebFetchTarget = WebFetchTarget
  { targetRequest :: !Request
  , targetHost    :: !String
  , targetAddress :: !NS.SockAddr
  }

data FetchStep
  = FetchSuccess !Text
  | FetchRedirect !Text
  | FetchFailure !Text

webFetchRedirectLimit :: Int
webFetchRedirectLimit = 5

dnsResolutionTimeoutMicros :: Int
dnsResolutionTimeoutMicros = 5 * 1000000

unsafeIPv4Prefixes :: [(Integer, Int)]
unsafeIPv4Prefixes =
  [ ipv4Prefix (0, 0, 0, 0) 8
  , ipv4Prefix (10, 0, 0, 0) 8
  , ipv4Prefix (100, 64, 0, 0) 10
  , ipv4Prefix (127, 0, 0, 0) 8
  , ipv4Prefix (169, 254, 0, 0) 16
  , ipv4Prefix (172, 16, 0, 0) 12
  , ipv4Prefix (192, 0, 0, 0) 24
  , ipv4Prefix (192, 0, 2, 0) 24
  , ipv4Prefix (192, 88, 99, 0) 24
  , ipv4Prefix (192, 168, 0, 0) 16
  , ipv4Prefix (198, 18, 0, 0) 15
  , ipv4Prefix (198, 51, 100, 0) 24
  , ipv4Prefix (203, 0, 113, 0) 24
  , ipv4Prefix (224, 0, 0, 0) 4
  , ipv4Prefix (240, 0, 0, 0) 4
  ]

unsafeIPv6Prefixes :: [(Integer, Int)]
unsafeIPv6Prefixes =
  [ ipv6Prefix (0, 0, 0, 0, 0, 0, 0, 0) 96
  , ipv6Prefix (0, 0, 0, 0, 0, 0xffff, 0, 0) 96
  , ipv6Prefix (0x64, 0xff9b, 0, 0, 0, 0, 0, 0) 96
  , ipv6Prefix (0x64, 0xff9b, 1, 0, 0, 0, 0, 0) 48
  , ipv6Prefix (0x100, 0, 0, 0, 0, 0, 0, 0) 64
  , ipv6Prefix (0x2001, 0, 0, 0, 0, 0, 0, 0) 32
  , ipv6Prefix (0x2001, 2, 0, 0, 0, 0, 0, 0) 48
  , ipv6Prefix (0x2001, 0x10, 0, 0, 0, 0, 0, 0) 28
  , ipv6Prefix (0x2001, 0x20, 0, 0, 0, 0, 0, 0) 28
  , ipv6Prefix (0x2001, 0xdb8, 0, 0, 0, 0, 0, 0) 32
  , ipv6Prefix (0x2002, 0, 0, 0, 0, 0, 0, 0) 16
  , ipv6Prefix (0x3fff, 0, 0, 0, 0, 0, 0, 0) 20
  , ipv6Prefix (0xfc00, 0, 0, 0, 0, 0, 0, 0) 7
  , ipv6Prefix (0xfe80, 0, 0, 0, 0, 0, 0, 0) 10
  , ipv6Prefix (0xfec0, 0, 0, 0, 0, 0, 0, 0) 10
  , ipv6Prefix (0xff00, 0, 0, 0, 0, 0, 0, 0) 8
  ]

ipv4Prefix :: (Integer, Integer, Integer, Integer) -> Int -> (Integer, Int)
ipv4Prefix octets bits = (ipv4Number octets, bits)

ipv6Prefix
  :: (Integer, Integer, Integer, Integer, Integer, Integer, Integer, Integer)
  -> Int
  -> (Integer, Int)
ipv6Prefix words' bits = (ipv6Number words', bits)

isPublicWebFetchAddress :: NS.SockAddr -> Bool
isPublicWebFetchAddress (NS.SockAddrInet _ address) =
  not $ inBlockedPrefix 32 (ipv4Number (NS.hostAddressToTuple address)) unsafeIPv4Prefixes
isPublicWebFetchAddress (NS.SockAddrInet6 _ _ address _) =
  not $ inBlockedPrefix 128 (ipv6Number (NS.hostAddress6ToTuple address)) unsafeIPv6Prefixes
isPublicWebFetchAddress _ = False

inBlockedPrefix :: Int -> Integer -> [(Integer, Int)] -> Bool
inBlockedPrefix width address = any prefixMatches
  where
    prefixMatches (prefix, bits) =
      address `shiftR` (width - bits) == prefix `shiftR` (width - bits)

ipv4Number :: Integral a => (a, a, a, a) -> Integer
ipv4Number (a, b, c, d) =
  foldl (\n value -> (n `shiftL` 8) + fromIntegral value) 0 [a, b, c, d]

ipv6Number :: Integral a => (a, a, a, a, a, a, a, a) -> Integer
ipv6Number (a, b, c, d, e, f, g, h) =
  foldl (\n value -> (n `shiftL` 16) + fromIntegral value) 0 [a, b, c, d, e, f, g, h]

fetchWebText :: BS.ByteString -> Int -> Text -> IO (Either Text Text)
fetchWebText userAgent maxBytes initialUrl = go 0 initialUrl
  where
    go redirects url
      | redirects > webFetchRedirectLimit =
          pure (Left ("WebFetch refused more than " <> T.pack (show webFetchRedirectLimit) <> " redirects."))
      | otherwise = do
          step <- trySync (fetchOne userAgent maxBytes url)
          case step of
            Left err -> pure (Left ("HTTP fetch error: " <> T.pack (show err)))
            Right (FetchSuccess body) -> pure (Right body)
            Right (FetchFailure err) -> pure (Left err)
            Right (FetchRedirect next) -> go (redirects + 1) next

fetchOne :: BS.ByteString -> Int -> Text -> IO FetchStep
fetchOne userAgent maxBytes url = do
  resolved <- resolveWebFetchTarget url
  case resolved of
    Left err -> pure (FetchFailure err)
    Right target -> do
      let req = targetRequest target
          settings = pinnedManagerSettings target
          responseFailure status =
            FetchFailure ("HTTP " <> T.pack (show status) <> " fetching " <> url)
          consume resp = do
            let status = responseStatus resp
            if isWebFetchRedirect (statusCode status)
              then pure (redirectStep url resp)
              else if statusIsSuccessful status
                then do
                  bytes <- brReadSome (responseBody resp) maxBytes
                  pure (FetchSuccess (TE.decodeUtf8With TEE.lenientDecode (BSL.toStrict bytes)))
                else pure (responseFailure (statusCode status))
      manager <- newManager settings
      withResponse
        (req { requestHeaders = [("User-Agent", userAgent)], redirectCount = 0 })
        manager consume

isWebFetchRedirect :: Int -> Bool
isWebFetchRedirect status = status `elem` [301, 302, 303, 307, 308]

redirectStep :: Text -> Response BodyReader -> FetchStep
redirectStep current response =
  case lookup hLocation (responseHeaders response) of
    Nothing -> FetchFailure "WebFetch received a redirect without a Location header."
    Just location ->
      case resolveWebFetchReference current (TE.decodeUtf8With TEE.lenientDecode location) of
        Left err -> FetchFailure err
        Right next -> FetchRedirect next

resolveWebFetchReference :: Text -> Text -> Either Text Text
resolveWebFetchReference baseText reference = do
  base <- maybe (Left "WebFetch could not parse the current URL.") Right (parseURI (T.unpack baseText))
  ref <- maybe (Left "WebFetch received an invalid redirect URL.") Right
    (parseURIReference (T.unpack reference))
  let resolved = ref `relativeTo` base
  validateWebFetchScheme resolved
  unless (safeRedirect base resolved)
    (Left "WebFetch refused a redirect from HTTPS to HTTP.")
  Right (T.pack (uriToString id resolved ""))

safeRedirect :: URI -> URI -> Bool
safeRedirect current next =
  T.toLower (T.pack (uriScheme current)) /= "https:"
    || T.toLower (T.pack (uriScheme next)) == "https:"

resolveWebFetchTarget :: Text -> IO (Either Text WebFetchTarget)
resolveWebFetchTarget url = parseWebFetchRequest url >>= \case
  Left err -> pure (Left err)
  Right request -> do
    addresses <- resolveAddress url (BSC.unpack (host request)) (port request)
    pure $ do
      address <- addresses
      Right WebFetchTarget
        { targetRequest = request
        , targetHost = strippedHostName (BSC.unpack (host request))
        , targetAddress = address
        }

parseWebFetchRequest :: Text -> IO (Either Text Request)
parseWebFetchRequest url = pure validated >>= \case
  Left err -> pure (Left err)
  Right () -> do
    parsed <- trySync (parseRequest (T.unpack url))
    pure $ case parsed of
      Left err -> Left ("Invalid URL '" <> url <> "': " <> T.pack (show err))
      Right req -> Right req
        { requestHeaders = []
        , proxy = Nothing
        , redirectCount = 0
        }
  where
    validated = do
      uri <- maybe (Left "WebFetch requires an absolute HTTP or HTTPS URL.") Right
        (parseURI (T.unpack url))
      validateWebFetchScheme uri
      auth <- maybe (Left "WebFetch URL is missing a host.") Right (uriAuthority uri)
      unless (null (uriUserInfo auth)) (Left "WebFetch URLs must not contain user information.")
      unless (not (null (uriRegName auth))) (Left "WebFetch URL is missing a host.")

validateWebFetchScheme :: URI -> Either Text ()
validateWebFetchScheme uri =
  if T.toLower (T.pack (uriScheme uri)) `elem` ["http:", "https:"]
    then Right ()
    else Left "WebFetch supports only HTTP and HTTPS URLs."

resolveAddress :: Text -> String -> Int -> IO (Either Text NS.SockAddr)
resolveAddress url host port = do
  let hints = NS.defaultHints { NS.addrSocketType = NS.Stream }
      resolve = NS.getAddrInfo (Just hints) (Just (strippedHostName host)) (Just (show port))
  result <- timeout dnsResolutionTimeoutMicros (trySync resolve)
  case result of
    Nothing -> pure (Left ("WebFetch DNS resolution timed out for " <> url))
    Just (Left err) -> pure (Left ("WebFetch could not resolve " <> url <> ": " <> T.pack (show err)))
    Just (Right infos) ->
      let addresses = map NS.addrAddress infos
      in if null addresses
           then pure (Left ("WebFetch could not resolve " <> url))
           else case find (not . isPublicWebFetchAddress) addresses of
             Just _ -> pure (Left ("WebFetch refused non-public network address for " <> url))
             Nothing -> pure (maybe (Left ("WebFetch could not select a public address for " <> url))
                                    Right (listToMaybe addresses))

pinnedManagerSettings :: WebFetchTarget -> ManagerSettings
pinnedManagerSettings target =
  tlsManagerSettings
    { managerConnCount = 1
    , managerIdleConnectionCount = 0
    , managerRawConnection = pure (openPinnedConnection False target)
    , managerTlsConnection = pure (openPinnedConnection True target)
    , managerTlsProxyConnection = pure rejectTlsProxyConnection
    , managerProxyInsecure = noProxy
    , managerProxySecure = noProxy
    }

rejectTlsProxyConnection
  :: BS.ByteString
  -> (Connection -> IO ())
  -> String
  -> Maybe NS.HostAddress
  -> String
  -> Int
  -> IO Connection
rejectTlsProxyConnection _ _ _ _ _ _ =
  ioError (userError "WebFetch proxy connections are disabled.")

openPinnedConnection
  :: Bool -> WebFetchTarget -> Maybe NS.HostAddress -> String -> Int -> IO Connection
openPinnedConnection useTls target _ actualHost actualPort = do
  let request = targetRequest target
  unless (strippedHostName actualHost == targetHost target && actualPort == port request) $
    ioError (userError "WebFetch host changed after DNS validation.")
  bracketOnError (connectPinnedSocket (targetAddress target)) NS.close $ \socket ->
    if useTls
      then do
        context <- NC.initConnectionContext
        connection <- NC.connectFromSocket context socket
          NC.ConnectionParams
            { NC.connectionHostname = targetHost target
            , NC.connectionPort = fromIntegral (port request)
            , NC.connectionUseSecure = Just (def :: NC.TLSSettings)
            , NC.connectionUseSocks = Nothing
            }
        makeConnection
          (NC.connectionGetChunk connection)
          (NC.connectionPut connection)
          (NC.connectionClose connection)
      else socketConnection socket 8192

connectPinnedSocket :: NS.SockAddr -> IO NS.Socket
connectPinnedSocket address =
  bracketOnError (NS.socket family NS.Stream NS.defaultProtocol) NS.close $ \socket -> do
    NS.setSocketOption socket NS.NoDelay 1
    NS.connect socket address
    pure socket
  where
    family = case address of
      NS.SockAddrInet{} -> NS.AF_INET
      _ -> NS.AF_INET6
