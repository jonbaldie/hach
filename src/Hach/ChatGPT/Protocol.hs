module Hach.ChatGPT.Protocol
  ( AuthorizationCode(..)
  , Credentials(..)
  , TokenGrant(..)
  , authorizationCallback
  , issuer
  , modelCatalog
  , modelCatalogWithCredential
  , modelOptions
  , modelOptionsWithCredential
  , pkceChallenge
  , planScopes
  , resource
  , tokenGrant
  , validClientId
  , verifyIdentity
  ) where

import Control.Applicative ((<|>))
import Control.Monad (guard, join)
import Crypto.Hash (Digest, SHA256(..), hash)
import Crypto.Number.Serialize (os2ip)
import qualified Crypto.PubKey.RSA.PKCS15 as RSA
import Crypto.PubKey.RSA.Types (PublicKey(..))
import Data.Aeson
  ( FromJSON(..), Object, ToJSON(..), Value, decodeStrict', defaultOptions, genericParseJSON, withObject, (.:), (.:?) )
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser, parseMaybe)
import qualified Data.ByteArray as BA
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64.URL as Base64
import Data.Char (isAlphaNum, isAscii, isControl, isSpace)
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (POSIXTime, posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import GHC.Generics (Generic)
import Hach.Types (EffortLevel, dedupFirstBy, parseEffortLevel, redactCredential)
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
  returnedState <- singleQueryParam "state" query
  guard (BA.constEq state returnedState)
  pure $ if hasQueryParam "error" query
    then Left "ChatGPT authorization was declined or could not be completed."
    else maybe (Left "ChatGPT returned an invalid authorization callback.") Right
      (parseAuthorizationCode savedClient query)

hasQueryParam :: ByteString -> Query -> Bool
hasQueryParam key = any ((== key) . fst)

singleQueryParam :: ByteString -> Query -> Maybe ByteString
singleQueryParam key query = case [value | (name, value) <- query, name == key] of
  [Just value] -> Just value
  _ -> Nothing

parseAuthorizationCode :: Maybe Text -> Query -> Maybe AuthorizationCode
parseAuthorizationCode savedClient query = do
  guard (validCallbackIssuer query)
  code <- singleQueryParam "code" query
  guard (validAuthorizationCodeBytes code)
  cid <- resolveCallbackClientId savedClient query
  guard (validClientId cid && maybe True (== cid) savedClient)
  pure (AuthorizationCode cid code)

validCallbackIssuer :: Query -> Bool
validCallbackIssuer query =
  not (hasQueryParam "iss" query) || singleQueryParam "iss" query == Just (TE.encodeUtf8 issuer)

validAuthorizationCodeBytes :: ByteString -> Bool
validAuthorizationCodeBytes code =
  not (BS.null code) && BS.length code <= 4096 && BS.all (\b -> b >= 33 && b <= 126) code

resolveCallbackClientId :: Maybe Text -> Query -> Maybe Text
resolveCallbackClientId savedClient query
  | hasQueryParam "client_id" query =
      singleQueryParam "client_id" query >>= either (const Nothing) Just . TE.decodeUtf8'
  | otherwise = savedClient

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

data RawTokenGrant = RawTokenGrant
  { rtgAccessToken :: !Text
  , rtgRefreshToken :: !Text
  , rtgTokenType :: !Text
  , rtgExpiresIn :: !Integer
  , rtgScope :: !(Maybe Text)
  , rtgRefreshAfter :: !(Maybe UTCTime)
  , rtgIdentityToken :: !(Maybe Text)
  }

tokenGrant :: UTCTime -> Maybe [Text] -> Value -> Either Text TokenGrant
tokenGrant receivedAt previousScopes raw = do
  grant <- maybe (Left invalidGrantMessage) Right (parseMaybe parseRawTokenGrant raw)
  let actualScopes = fromMaybe [] (fmap T.words (rtgScope grant) <|> previousScopes)
  if validScopes actualScopes
    then pure ()
    else Left "ChatGPT did not grant the permissions Hach needs to use your plan."
  if validTokenGrantFields previousScopes grant
    then Right (buildTokenGrant receivedAt actualScopes grant)
    else Left invalidGrantMessage

invalidGrantMessage :: Text
invalidGrantMessage = "ChatGPT returned invalid credentials. Sign in with ChatGPT again."

validTokenGrantFields :: Maybe [Text] -> RawTokenGrant -> Bool
validTokenGrantFields previousScopes RawTokenGrant{..} =
  and
    [ validBearer rtgAccessToken
    , validBearer rtgRefreshToken
    , T.toCaseFold rtgTokenType == "bearer"
    , rtgExpiresIn > 0
    , rtgExpiresIn <= 86400
    , maybe (isJust previousScopes) validBearer rtgIdentityToken
    ]

buildTokenGrant :: UTCTime -> [Text] -> RawTokenGrant -> TokenGrant
buildTokenGrant receivedAt actualScopes RawTokenGrant{..} =
  TokenGrant
    (Credentials rtgAccessToken rtgRefreshToken actualScopes grantExpiresAt rtgRefreshAfter)
    rtgIdentityToken
  where
    grantExpiresAt = posixSecondsToUTCTime (utcTimeToPOSIXSeconds receivedAt + fromInteger rtgExpiresIn)

parseRawTokenGrant :: Value -> Parser RawTokenGrant
parseRawTokenGrant = withObject "OAuth token grant" $ \obj ->
  RawTokenGrant
    <$> obj .: "access_token"
    <*> obj .: "refresh_token"
    <*> obj .: "token_type"
    <*> obj .: "expires_in"
    <*> traverse parseJSON (KM.lookup "scope" obj)
    <*> traverse parseRefreshTime (KM.lookup "earliest_refresh_at" obj)
    <*> traverse parseJSON (KM.lookup "id_token" obj)

parseRefreshTime :: Value -> Parser UTCTime
parseRefreshTime value =
  parseUnixRefreshTime value
    <|> (parseJSON value >>= maybe (fail "invalid refresh time") pure . iso8601ParseM)

parseUnixRefreshTime :: Value -> Parser UTCTime
parseUnixRefreshTime value = do
  seconds <- parseJSON value :: Parser Double
  guard (not (isNaN seconds || isInfinite seconds))
  pure (posixSecondsToUTCTime (realToFrac seconds))

validScopes :: [Text] -> Bool
validScopes scopes = length scopes <= 64 && all ((<= 128) . T.length) scopes && all (`elem` scopes) planScopes

validBearer :: Text -> Bool
validBearer token = not (T.null content) && T.length token <= 16384
  && T.all (\ch -> isAscii ch && (isAlphaNum ch || ch `elem` ("-._~+/" :: String))) content
  && T.all (== '=') padding
  where (content, padding) = T.breakOn "=" token

modelCatalog :: Value -> Either Text [Text]
modelCatalog = modelCatalogWithCredential Nothing

modelCatalogWithCredential :: Maybe Text -> Value -> Either Text [Text]
modelCatalogWithCredential mCred = fmap (map fst) . modelOptionsWithCredential mCred

validModelField :: Text -> Bool
validModelField value = not (T.null (T.strip value)) && T.length value <= 200

validModelSlug :: Text -> Bool
validModelSlug slug =
  validModelField slug && T.all (\ch -> isAscii ch && not (isControl ch || isSpace ch)) slug

parseSupportedEfforts :: Object -> Maybe [EffortLevel]
parseSupportedEfforts obj =
  let entries = KM.lookup "supported_reasoning_levels" obj >>= parseMaybe parseJSON
      parseEntry entry = do
        rawLevel <- parseMaybe (withObject "effort" (.: "effort")) entry
        either (const Nothing) Just (parseEffortLevel rawLevel)
  in mapMaybe parseEntry <$> entries

parseCatalogModel :: Maybe Text -> Value -> Parser (Maybe (Text, Maybe [EffortLevel]))
parseCatalogModel mCred = withObject "model" $ \obj -> do
  visibility <- obj .:? "visibility"
  case (visibility :: Maybe Text) of
    Just "list" -> do
      slug <- obj .: "slug"
      label <- obj .: "display_name"
      if validModelSlug slug
        && validModelField label
        && redactCredential mCred slug == slug
        && redactCredential mCred label == label
        then pure (Just (slug, parseSupportedEfforts obj))
        else fail "invalid listed model"
    _ -> pure Nothing

modelOptions :: Value -> Either Text [(Text, Maybe [EffortLevel])]
modelOptions = modelOptionsWithCredential Nothing

modelOptionsWithCredential :: Maybe Text -> Value -> Either Text [(Text, Maybe [EffortLevel])]
modelOptionsWithCredential mCred raw =
  maybe (Left "ChatGPT returned an invalid model catalog.") (Right . dedupModelOptions) $
    parseMaybe
      (withObject "model catalog" (\obj -> mapMaybe (join . parseMaybe (parseCatalogModel mCred)) <$> obj .: "models"))
      raw

dedupModelOptions :: [(Text, Maybe [EffortLevel])] -> [(Text, Maybe [EffortLevel])]
dedupModelOptions = dedupFirstBy (T.strip . fst)

data DecodedJwt = DecodedJwt
  { jwtHeader :: !Value
  , jwtClaims :: !Value
  , jwtSignature :: !ByteString
  , jwtSigned :: !ByteString
  }

verifyIdentity :: UTCTime -> Text -> Maybe ByteString -> Value -> Text -> Either Text Text
verifyIdentity receivedAt clientId nonce jwks token =
  maybe (Left "ChatGPT identity verification failed. Sign in with ChatGPT again.") Right $ do
    DecodedJwt{..} <- decodeJwt token
    kid <- extractJwtKeyId jwtHeader
    key <- findSigningKey kid jwks
    guard (BS.length jwtSignature == public_size key)
    guard (RSA.verify (Just SHA256) key jwtSigned jwtSignature)
    parseMaybe (parseClaims (utcTimeToPOSIXSeconds receivedAt) clientId nonce) jwtClaims

decodeBase64Url :: ByteString -> Maybe ByteString
decodeBase64Url = either (const Nothing) Just . Base64.decodeUnpadded

decodeBase64UrlJson :: ByteString -> Maybe Value
decodeBase64UrlJson encoded = decodeBase64Url encoded >>= decodeStrict'

decodeJwt :: Text -> Maybe DecodedJwt
decodeJwt token = case BS.split 46 (TE.encodeUtf8 token) of
  [a, b, c] -> do
    header <- decodeBase64UrlJson a
    claims <- decodeBase64UrlJson b
    signature <- decodeBase64Url c
    pure (DecodedJwt header claims signature (a <> "." <> b))
  _ -> Nothing

extractJwtKeyId :: Value -> Maybe Text
extractJwtKeyId = parseMaybe $ withObject "ID token header" $ \obj -> do
  alg <- obj .: "alg"
  let hasUnsupportedHeader = any (`KM.member` obj) ["crit", "b64", "jku", "jwk", "x5u"]
  guard ((alg :: Text) == "RS256" && not hasUnsupportedHeader)
  keyId <- obj .: "kid"
  guard (not (T.null keyId) && T.length keyId <= 256)
  pure keyId

findSigningKey :: Text -> Value -> Maybe PublicKey
findSigningKey kid jwks = do
  keys <- parseMaybe (withObject "JWKS" (.: "keys")) jwks
  case filter (hasJwkKeyId kid) keys of
    [candidate] -> parseMaybe parseRsaJwk candidate
    _ -> Nothing

hasJwkKeyId :: Text -> Value -> Bool
hasJwkKeyId kid = (== Just kid) . parseMaybe (withObject "JWK" (.: "kid"))

parseRsaJwk :: Value -> Parser PublicKey
parseRsaJwk = withObject "RSA JWK" $ \obj -> do
  validateRsaJwkMetadata obj
  modulus <- decodeRsaInteger =<< obj .: "n"
  exponentBytes <- decodeRsaInteger =<< obj .: "e"
  let size = BS.length modulus
      n = os2ip modulus
      e = os2ip exponentBytes
  guard (validRsaKeyParams size n exponentBytes e)
  pure (PublicKey size n e)

validateRsaJwkMetadata :: Object -> Parser ()
validateRsaJwkMetadata obj = do
  keyType <- obj .: "kty"
  alg <- obj .:? "alg"
  use <- obj .:? "use"
  operations <- obj .:? "key_ops"
  guard $ and
    [ (keyType :: Text) == "RSA"
    , maybe True (== ("RS256" :: Text)) alg
    , maybe True (== ("sig" :: Text)) use
    , maybe True (elem ("verify" :: Text)) (operations :: Maybe [Text])
    ]

validRsaKeyParams :: Int -> Integer -> ByteString -> Integer -> Bool
validRsaKeyParams size n exponentBytes e =
  and
    [ size >= 256
    , size <= 512
    , n >= 2 ^ (2047 :: Int)
    , odd n
    , BS.length exponentBytes <= 4
    , e >= 3
    , odd e
    ]

decodeRsaInteger :: Text -> Parser ByteString
decodeRsaInteger encoded = case decodeBase64Url (TE.encodeUtf8 encoded) of
  Just bytes | not (BS.null bytes) && BS.head bytes /= 0 -> pure bytes
  _ -> fail "invalid RSA value"

data IdTokenClaims = IdTokenClaims
  { itcIssuer :: !Text
  , itcSubject :: !Text
  , itcAudience :: ![Text]
  , itcPresenter :: !(Maybe Text)
  , itcExpires :: !POSIXTime
  , itcIssued :: !POSIXTime
  , itcNotBefore :: !(Maybe POSIXTime)
  , itcNonce :: !(Maybe Text)
  }

parseClaims :: POSIXTime -> Text -> Maybe ByteString -> Value -> Parser Text
parseClaims now clientId nonce = withObject "ID token claims" $ \obj -> do
  claims <- parseIdTokenClaims obj
  guard (validateIdTokenClaims now clientId nonce claims)
  pure (itcSubject claims)

parseIdTokenClaims :: Object -> Parser IdTokenClaims
parseIdTokenClaims obj =
  IdTokenClaims
    <$> obj .: "iss"
    <*> obj .: "sub"
    <*> (obj .: "aud" >>= \value -> parseJSON value <|> ((: []) <$> parseJSON value))
    <*> traverse parseJSON (KM.lookup "azp" obj)
    <*> (fromInteger <$> obj .: "exp")
    <*> (fromInteger <$> obj .: "iat")
    <*> (fmap fromInteger <$> obj .:? "nbf")
    <*> traverse parseJSON (KM.lookup "nonce" obj)

validateIdTokenClaims :: POSIXTime -> Text -> Maybe ByteString -> IdTokenClaims -> Bool
validateIdTokenClaims now clientId nonce IdTokenClaims{..} =
  and
    [ itcIssuer == issuer
    , validSubjectClaim itcSubject
    , validAudienceClaim clientId itcAudience itcPresenter
    , validClaimTimestamps now itcIssued itcExpires itcNotBefore
    , validNonceClaim nonce itcNonce
    ]

validSubjectClaim :: Text -> Bool
validSubjectClaim subject = not (T.null (T.strip subject)) && T.length subject <= 1024

validAudienceClaim :: Text -> [Text] -> Maybe Text -> Bool
validAudienceClaim clientId audience presenter =
  clientId `elem` audience && maybe (length audience == 1) (== clientId) presenter

validClaimTimestamps :: POSIXTime -> POSIXTime -> POSIXTime -> Maybe POSIXTime -> Bool
validClaimTimestamps now issued expires notBefore =
  and
    [ expires > issued
    , expires > now - 5
    , issued <= now + 5
    , maybe True (<= now + 5) notBefore
    ]

validNonceClaim :: Maybe ByteString -> Maybe Text -> Bool
validNonceClaim expected returned =
  maybe True (\expBytes -> maybe False (BA.constEq expBytes . TE.encodeUtf8) returned) expected
