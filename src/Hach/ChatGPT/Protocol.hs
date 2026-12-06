module Hach.ChatGPT.Protocol
  ( AuthorizationCode(..)
  , Credentials(..)
  , TokenGrant(..)
  , authorizationCallback
  , issuer
  , modelCatalog
  , modelOptions
  , pkceChallenge
  , planScopes
  , resource
  , tokenGrant
  , validClientId
  , verifyIdentity
  ) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Crypto.Hash (Digest, SHA256(..), hash)
import Crypto.Number.Serialize (os2ip)
import qualified Crypto.PubKey.RSA.PKCS15 as RSA
import Crypto.PubKey.RSA.Types (PublicKey(..))
import Data.Aeson
  ( FromJSON(..), ToJSON(..), Value, decodeStrict', defaultOptions, genericParseJSON, withObject, (.:), (.:?) )
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser, parseMaybe)
import qualified Data.ByteArray as BA
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64.URL as Base64
import Data.Char (isAlphaNum, isAscii, isControl, isSpace)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (POSIXTime, posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import GHC.Generics (Generic)
import Hach.Types (EffortLevel, parseEffortLevel)
import Network.HTTP.Types.URI (Query, parseQuery)

issuer, resource :: Text
issuer = "https://auth.openai.com"
resource = "https://api.openai.com/v1"

planScopes :: [Text]
planScopes = ["openid", "offline_access", "resource.invoke", "chatgpt.tokens.use.direct"]

data AuthorizationCode = AuthorizationCode
  { issuedClientId :: Text
  , authorizationCode :: ByteString
  } deriving (Eq)

validClientId :: Text -> Bool
validClientId cid = cid /= "dynamic_agent_client"
  && not (T.null cid) && T.length cid <= 200
  && T.all (\ch -> isAscii ch && (isAlphaNum ch || ch == '-' || ch == '_')) cid

pkceChallenge :: ByteString -> ByteString
pkceChallenge verifier = Base64.encodeUnpadded (BA.convert (hash verifier :: Digest SHA256))

-- Ignore unrelated browser requests without consuming the pending authorization.
authorizationCallback :: ByteString -> Maybe Text -> ByteString -> Maybe (Either Text AuthorizationCode)
authorizationCallback state savedClient rawQuery = do
  let query = parseQuery rawQuery
  returnedState <- single "state" query
  guard (BA.constEq state returnedState)
  pure $ if present "error" query
    then Left "ChatGPT authorization was declined or could not be completed."
    else maybe (Left "ChatGPT returned an invalid authorization callback.") Right $ do
      let callbackIssuer = TE.encodeUtf8 issuer
      guard (not (present "iss" query) || single "iss" query == Just callbackIssuer)
      code <- single "code" query
      guard (not (BS.null code) && BS.length code <= 4096 && BS.all (\b -> b >= 33 && b <= 126) code)
      cid <- if present "client_id" query
        then single "client_id" query >>= either (const Nothing) Just . TE.decodeUtf8'
        else savedClient
      guard (validClientId cid && maybe True (== cid) savedClient)
      pure (AuthorizationCode cid code)
  where
    present key = any ((== key) . fst)
    single :: ByteString -> Query -> Maybe ByteString
    single key query = case [value | (name, value) <- query, name == key] of
      [Just value] -> Just value
      _ -> Nothing

data Credentials = Credentials
  { accessToken :: Text
  , refreshToken :: Text
  , grantedScopes :: [Text]
  , expiresAt :: UTCTime
  , refreshAfter :: Maybe UTCTime
  } deriving (Generic)

instance FromJSON Credentials where
  parseJSON value = do
    fields <- genericParseJSON defaultOptions value
    guard (validBearer (accessToken fields) && validBearer (refreshToken fields)
      && validScopes (grantedScopes fields))
    pure fields
instance ToJSON Credentials

data TokenGrant = TokenGrant
  { credentials :: Credentials
  , identityToken :: Maybe Text
  }

tokenGrant :: UTCTime -> Maybe [Text] -> Value -> Either Text TokenGrant
tokenGrant receivedAt previousScopes raw = do
  (access, refresh, tokenType, seconds, scopes, next, identity) <-
    maybe (Left invalid) Right $ parseMaybe parse raw
  let actualScopes = maybe [] id (fmap T.words scopes <|> previousScopes)
  if validScopes actualScopes
    then pure ()
    else Left "ChatGPT did not grant the permissions Hach needs to use your plan."
  if validBearer access && validBearer refresh && T.toCaseFold tokenType == "bearer"
     && seconds > 0 && seconds <= (86400 :: Integer)
     && maybe (previousScopes /= Nothing) validBearer identity
    then Right (TokenGrant (Credentials access refresh actualScopes
      (posixSecondsToUTCTime (utcTimeToPOSIXSeconds receivedAt + fromInteger seconds)) next) identity)
    else Left invalid
  where
    invalid = "ChatGPT returned invalid credentials. Sign in with ChatGPT again."
    parse = withObject "OAuth token grant" $ \obj -> do
      access <- obj .: "access_token"
      refresh <- obj .: "refresh_token"
      tokenType <- obj .: "token_type"
      seconds <- obj .: "expires_in"
      scopes <- traverse parseJSON (KM.lookup "scope" obj)
      next <- traverse parseRefreshTime (KM.lookup "earliest_refresh_at" obj)
      identity <- traverse parseJSON (KM.lookup "id_token" obj)
      pure (access, refresh, tokenType, seconds, scopes, next, identity)
    parseRefreshTime value =
      (parseJSON value >>= \seconds -> do
        guard (not (isNaN seconds || isInfinite seconds))
        pure (posixSecondsToUTCTime (realToFrac (seconds :: Double))))
      <|> (parseJSON value >>= maybe (fail "invalid refresh time") pure . iso8601ParseM)

validScopes :: [Text] -> Bool
validScopes scopes = length scopes <= 64 && all ((<= 128) . T.length) scopes && all (`elem` scopes) planScopes

validBearer :: Text -> Bool
validBearer token = not (T.null content) && T.length token <= 16384
  && T.all (\ch -> isAscii ch && (isAlphaNum ch || ch `elem` ("-._~+/" :: String))) content
  && T.all (== '=') padding
  where (content, padding) = T.breakOn "=" token

modelCatalog :: Value -> Either Text [Text]
modelCatalog = fmap (map fst) . modelOptions

modelOptions :: Value -> Either Text [(Text, [EffortLevel])]
modelOptions raw = maybe (Left "ChatGPT returned an invalid model catalog.") Right
  (parseMaybe (withObject "model catalog" (\obj -> catMaybes <$> (obj .: "models" >>= traverse parseModel))) raw)
  where
    parseModel = withObject "model" $ \obj -> do
      visibility <- obj .:? "visibility"
      case (visibility :: Maybe Text) of
        Just "list" -> do
          slug <- obj .: "slug"
          label <- obj .: "display_name"
          if all (\value -> not (T.null (T.strip value)) && T.length value <= 200) [slug, label]
             && T.all (\ch -> isAscii ch && not (isControl ch || isSpace ch)) slug
            then do
              let levels = KM.lookup "supported_reasoning_levels" obj >>= parseMaybe (parseJSON :: Value -> Parser [Value])
                  efforts = [level | Just entries <- [levels], entry <- entries
                    , Just rawLevel <- [parseMaybe (withObject "effort" (.: "effort")) entry]
                    , Right level <- [parseEffortLevel rawLevel]]
              pure (Just (slug, efforts))
            else fail "invalid listed model"
        _ -> pure Nothing

verifyIdentity :: UTCTime -> Text -> Maybe ByteString -> Value -> Text -> Either Text Text
verifyIdentity receivedAt clientId nonce jwks token =
  maybe (Left "ChatGPT identity verification failed. Sign in with ChatGPT again.") Right $ do
    (header, claims, signature, signed) <- case BS.split 46 (TE.encodeUtf8 token) of
      [a, b, c] -> do
        header <- decodeJSON a
        claims <- decodeJSON b
        signature <- decodeBase64 c
        pure (header, claims, signature, a <> "." <> b)
      _ -> Nothing
    kid <- parseMaybe (withObject "ID token header" $ \obj -> do
      alg <- obj .: "alg"
      let hasUnsupportedHeader = any (`KM.member` obj) ["crit", "b64", "jku", "jwk", "x5u"]
      guard ((alg :: Text) == "RS256" && not hasUnsupportedHeader)
      keyId <- obj .: "kid"
      guard (not (T.null keyId) && T.length keyId <= 256)
      pure keyId) header
    keys <- parseMaybe (withObject "JWKS" (.: "keys")) jwks
    key <- case filter (hasKeyId kid) keys of
      [candidate] -> parseMaybe parseRSA candidate
      _ -> Nothing
    guard (BS.length signature == public_size key)
    guard (RSA.verify (Just SHA256) key signed signature)
    parseMaybe (parseClaims (utcTimeToPOSIXSeconds receivedAt) clientId nonce) claims
  where
    decodeBase64 = either (const Nothing) Just . Base64.decodeUnpadded
    decodeJSON encoded = decodeBase64 encoded >>= decodeStrict'
    hasKeyId kid = (== Just (kid :: Text)) . parseMaybe (withObject "JWK" (.: "kid"))
    parseRSA = withObject "RSA JWK" $ \obj -> do
      keyType <- obj .: "kty"
      alg <- obj .:? "alg"
      use <- obj .:? "use"
      operations <- obj .:? "key_ops"
      guard ((keyType :: Text) == "RSA" && maybe True (== ("RS256" :: Text)) alg
        && maybe True (== ("sig" :: Text)) use && maybe True (elem ("verify" :: Text)) (operations :: Maybe [Text]))
      modulus <- decodeInteger =<< obj .: "n"
      exponentBytes <- decodeInteger =<< obj .: "e"
      let size = BS.length modulus
          n = os2ip modulus
          e = os2ip exponentBytes
      guard (size >= 256 && size <= 512 && n >= 2 ^ (2047 :: Int) && odd n
        && BS.length exponentBytes <= 4 && e >= 3 && odd e)
      pure (PublicKey size n e)
    decodeInteger encoded = case decodeBase64 (TE.encodeUtf8 encoded) of
      Just bytes | not (BS.null bytes) && BS.head bytes /= 0 -> pure bytes
      _ -> fail "invalid RSA value"

parseClaims :: POSIXTime -> Text -> Maybe ByteString -> Value -> Parser Text
parseClaims now clientId nonce = withObject "ID token claims" $ \obj -> do
  claimIssuer <- obj .: "iss"
  subject <- obj .: "sub"
  audience <- obj .: "aud" >>= \value -> parseJSON value <|> ((: []) <$> parseJSON value)
  presenter <- traverse parseJSON (KM.lookup "azp" obj)
  expires <- fromInteger <$> obj .: "exp"
  issued <- fromInteger <$> obj .: "iat"
  notBefore <- fmap fromInteger <$> obj .:? "nbf"
  returnedNonce <- traverse parseJSON (KM.lookup "nonce" obj)
  guard (claimIssuer == issuer && not (T.null (T.strip subject)) && T.length subject <= 1024 && clientId `elem` audience
    && maybe (length audience == 1) (== clientId) presenter
    && expires > issued && expires > now - 5 && issued <= now + 5
    && maybe True (<= now + 5) notBefore
    && maybe True (\expected -> maybe False (BA.constEq expected . TE.encodeUtf8) returnedNonce) nonce)
  pure subject
