{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | The single inference boundary. Hach speaks one wire protocol, the
-- non-streaming Chat Completions contract, in two dialects: OpenRouter's
-- (the default) and the plain OpenAI-compatible one. A connection, resolved
-- once at startup, names the dialect, the endpoint, and an optional key.
module Hach.Inference
  ( -- * Interfaces and connections
    InferenceInterface(..)
  , interfaceName
  , interfaceLabel
  , parseInferenceInterface
  , InferenceConnection(..)
  , openRouterBaseUrl
  , openCodeGoBaseUrl
  , openCodeGoPreferredModel
  , FreeGoModel
  , freeGoModelId
  , discoverOpenCodeGoModel
  , defaultInferenceEffort
  , openAIBaseUrl
  , antigravityEndpoint
  , xaiEndpoint
  , mkInferenceConnection
  , openRouterConnection
  , chatCompletionsEndpoint
  , validateApiKey
  , CostPolicy(..)
  , connectionCostPolicy
  , ProviderCapabilities(..)
  , providerCapabilities
    -- * Model metadata & context limits
  , ModelLimits
  , ModelInfo(..)
  , fetchHttpModels
  , openRouterModelsEndpoint
  , parseOpenRouterModels
  , openRouterCacheFilePath
  , saveOpenRouterModelsCache
  , loadOpenRouterModelsCache
  , fetchOpenRouterModels
    -- * Requests and responses
  , ChatRequest(..)
  , encodeChatRequest
  , parseChatResponse
  , parseCompletion
    -- * Transport
  , newInferenceManager
  , sendInference
  , sendInteractiveInference
  , sendInferenceWithMaxTokens
  , diagnosticExcerpt
  , maxDiagnosticLength
  ) where

import Hach.Types
import Hach.Exception (trySync)
import Hach.Version (userAgent)
import Hach.ChatGPT.Responses (encodeResponsesRequestWithMaxTokens, sendChatGPTResponsesWithMaxTokens)
import Hach.Inference.Retry (withInferenceResponse)
import Hach.WireTurn (providerMessage, wireTurns)
import Control.Applicative ((<|>))
import Control.Exception
  ( IOException, SomeException, bracketOnError, displayException, finally
  , fromException, try
  )
import Data.Aeson
  ( FromJSON(..), Key, ToJSON(..), Value, object, withObject, (.:), (.:?), (.=)
  )
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Control.Monad (forM, forM_, guard, join, void)
import Data.Either (rights)
import Data.Foldable (traverse_)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString.Lazy as LBS
import Data.Char (GeneralCategory(Format, LineSeparator, ParagraphSeparator), generalCategory, isAlphaNum, isAscii, isControl, isDigit, isHexDigit, isSpace)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Network.HTTP.Client
  ( HttpException(..)
  , HttpExceptionContent(..)
  , Manager
  , ManagerSettings(managerRetryableException)
  , Request(..)
  , RequestBody(RequestBodyLBS)
  , Response(..)
  , brConsume
  , httpLbs
  , newManager
  , parseRequest
  , responseTimeoutMicro
  )
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types.Header (HeaderName, hAuthorization, hContentType, hUserAgent)
import Network.HTTP.Types.URI (urlEncode)
import Network.HTTP.Types.Status (statusCode, statusMessage)
import System.Directory
  ( createDirectoryIfMissing, doesFileExist, getHomeDirectory, getXdgDirectory
  , removeFile, renameFile, XdgDirectory(XdgCache)
  )
import System.Environment (lookupEnv)
import System.FilePath ((</>), takeDirectory)
import System.IO (hClose, openBinaryTempFile)
import System.IO.Error (catchIOError, isDoesNotExistError)
import Text.Read (readMaybe)

--------------------------------------------------------------------------------
-- Interfaces and connections
--------------------------------------------------------------------------------

-- | The request dialect Hach speaks to its inference endpoint.
data InferenceInterface
  = InterfaceOpenRouter
  | InterfaceOpenAICompatible
  | InterfaceOpenCodeGo
  | InterfaceChatGPT
  | InterfaceAntigravity
  | InterfaceXAI
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Canonical configuration name, as accepted by @--provider@.
interfaceName :: InferenceInterface -> Text
interfaceName InterfaceChatGPT          = "chatgpt"
interfaceName InterfaceOpenRouter       = "openrouter"
interfaceName InterfaceOpenAICompatible = "openai-compatible"
interfaceName InterfaceOpenCodeGo       = "opencode-go"
interfaceName InterfaceAntigravity      = externalAgentProvider (externalAgentConfig AntigravityAgent)
interfaceName InterfaceXAI              = externalAgentProvider (externalAgentConfig GrokAgent)

-- | Human-readable name used in diagnostics.
interfaceLabel :: InferenceInterface -> Text
interfaceLabel InterfaceChatGPT          = "ChatGPT plan"
interfaceLabel InterfaceOpenRouter       = "OpenRouter"
interfaceLabel InterfaceOpenAICompatible = "OpenAI-compatible API"
interfaceLabel InterfaceOpenCodeGo       = "OpenCode Go"
interfaceLabel InterfaceAntigravity      = "Antigravity (Google AI subscription)"
interfaceLabel InterfaceXAI              = externalAgentName (externalAgentConfig GrokAgent)

-- | Parse a configured interface name. Surrounding whitespace is ignored;
-- anything but a canonical name, including a blank value, is rejected.
parseInferenceInterface :: Text -> Either String InferenceInterface
parseInferenceInterface raw =
  case lookup (T.strip raw) [ (interfaceName i, i) | i <- [minBound ..] ] of
    Just iface -> Right iface
    Nothing
      | T.null (T.strip raw) -> Left ("provider is blank. " <> supported)
      | otherwise -> Left ("unknown provider " <> show (T.strip raw) <> ". " <> supported)
  where
    supported = "Supported providers: " <> T.unpack (T.intercalate ", " [interfaceName i | i <- [minBound ..]]) <> "."

-- | Everything the transport needs to reach one endpoint. The key is never
-- shown.
data InferenceConnection = InferenceConnection
  { icInterface :: !InferenceInterface
  , icEndpoint  :: !Text          -- ^ Complete Chat Completions URL.
  , icApiKey    :: !(Maybe Text)  -- ^ Bearer token; 'Nothing' sends none.
  , icSessionId :: !(Maybe Text)
  } deriving (Eq)

instance Show InferenceConnection where
  show InferenceConnection{..} =
    "InferenceConnection " <> show icInterface <> " " <> show icEndpoint
      <> maybe " <no key>" (const " <key redacted>") icApiKey

-- | Default OpenRouter API root.
openRouterBaseUrl :: Text
openRouterBaseUrl = "https://openrouter.ai/api/v1"

-- | Default API root in OpenAI-compatible mode.
openAIBaseUrl :: Text
openAIBaseUrl = "https://api.openai.com/v1"

openCodeGoBaseUrl :: Text
openCodeGoBaseUrl = openCodeGoRoot <> "/openai/v1"

openCodeGoPreferredModel :: Text
openCodeGoPreferredModel = "muse-ember-1.1-free"

openCodeGoRoot :: Text
openCodeGoRoot = "https://opencode.ai/inference/go"

defaultInferenceEffort :: InferenceInterface -> Maybe EffortLevel
defaultInferenceEffort InterfaceOpenCodeGo = Nothing
defaultInferenceEffort _ = Just EffortMedium

-- | Fixed ACP stdio command for Antigravity.
antigravityEndpoint :: Text
antigravityEndpoint = agentEndpoint AntigravityAgent

xaiEndpoint :: Text
xaiEndpoint = agentEndpoint GrokAgent

agentEndpoint :: ExternalAgent -> Text
agentEndpoint agent = T.unwords (externalAgentRunner config : map T.pack (externalAgentStdioArgs config))
  where config = externalAgentConfig agent

-- | Build a connection from an API root and optional key, validating both
-- before any request can be made.
mkInferenceConnection
  :: InferenceInterface -> Text -> Maybe Text -> Either String InferenceConnection
mkInferenceConnection iface baseUrl key = case iface of
  InterfaceChatGPT -> keyless openAIBaseUrl (openAIBaseUrl <> "/responses")
    "The ChatGPT plan uses its own sign-in and a fixed OpenAI endpoint."
  InterfaceAntigravity -> keyless antigravityEndpoint antigravityEndpoint
    "Antigravity uses its own Google sign-in via agy and does not accept a custom base URL or API key."
  InterfaceXAI -> keyless xaiEndpoint xaiEndpoint
    "Grok Build requires the official Grok CLI and its own OAuth sign-in."
  InterfaceOpenCodeGo -> openCodeGoConnection baseUrl key
  InterfaceOpenRouter -> compatible
  InterfaceOpenAICompatible -> compatible
  where
    keyless base endpoint message
      | baseUrl == base && isNothing key = Right (InferenceConnection iface endpoint Nothing Nothing)
      | otherwise = Left message
    compatible = InferenceConnection iface
      <$> chatCompletionsEndpoint baseUrl
      <*> traverse validateApiKey key
      <*> pure Nothing

openCodeGoConnection :: Text -> Maybe Text -> Either String InferenceConnection
openCodeGoConnection baseUrl mKey
  | baseUrl /= openCodeGoBaseUrl = Left "OpenCode Go uses a fixed endpoint."
  | otherwise = do
      key <- maybe (Left "OpenCode Go requires an API key.") validateApiKey mKey
      pure (InferenceConnection InterfaceOpenCodeGo (baseUrl <> "/chat/completions") (Just key) Nothing)

-- | The default OpenRouter connection for a key.
openRouterConnection :: Text -> InferenceConnection
openRouterConnection key =
  InferenceConnection InterfaceOpenRouter (openRouterBaseUrl <> "/chat/completions") (Just key) Nothing

-- | A key goes into a header verbatim, so a line break would split it.
validateApiKey :: Text -> Either String Text
validateApiKey key
  | T.any (`elem` ("\r\n" :: String)) key = Left "the API key contains a line break."
  | otherwise = Right key

-- | Turn an API root into its Chat Completions URL. The root must be an
-- absolute http(s) URL with a host and nothing that could smuggle
-- credentials or change the route: no userinfo, query, or fragment. Trailing
-- slashes are dropped and @/chat/completions@ is appended; any version or
-- gateway prefix is kept as given.
chatCompletionsEndpoint :: Text -> Either String Text
chatCompletionsEndpoint raw = do
  endpoint <- first (formatBaseUrlError raw) (normalizeBaseUrl raw)
  case parseRequest (T.unpack endpoint) :: Maybe Request of
    Just _  -> Right endpoint
    Nothing -> Left "the base URL is not a valid URL."

-- A URL carrying userinfo is not echoed: it may hold a password.
formatBaseUrlError :: Text -> String -> String
formatBaseUrlError raw msg
  | urlHasUserinfo raw = "Invalid base URL: " <> msg
  | otherwise = "Invalid base URL " <> show (T.strip raw) <> ": " <> msg

urlHasUserinfo :: Text -> Bool
urlHasUserinfo =
  T.any (== '@') . T.takeWhile (`notElem` ("/?#" :: String)) . snd . T.breakOnEnd "://"

rejectIf :: Bool -> String -> Either String ()
rejectIf True msg = Left msg
rejectIf False _ = Right ()

checkRules :: [(Bool, String)] -> Either String ()
checkRules = traverse_ (uncurry rejectIf)

normalizeBaseUrl :: Text -> Either String Text
normalizeBaseUrl raw = do
  let url = T.strip raw
  checkRules
    [ (T.null url, "the base URL is blank.")
    , (T.any (\c -> isSpace c || isControl c) url, "the base URL contains whitespace or control characters.")
    ]
  (scheme, rest) <- splitHttpScheme url
  let (authority, path) = T.break (== '/') rest
  checkRules
    [ (T.any (== '?') rest, "the base URL must not contain a query string.")
    , (T.any (== '#') rest, "the base URL must not contain a fragment.")
    , (T.any (== '@') authority, "the base URL must not contain user credentials.")
    ]
  validateAuthority authority
  validateUrlPath path
  let root = T.dropWhileEnd (== '/') path
  rejectIf
    ("/chat/completions" `T.isSuffixOf` T.toLower root)
    "give the API root (for example http://localhost:8080/v1), not the /chat/completions route; hach appends it."
  pure (scheme <> "://" <> authority <> root <> "/chat/completions")

splitHttpScheme :: Text -> Either String (Text, Text)
splitHttpScheme url = case T.breakOn "://" url of
  (s, r)
    | not (T.null r) && T.toLower s `elem` ["http", "https"] ->
        Right (T.toLower s, T.drop 3 r)
  _ -> Left "it must be an absolute http:// or https:// URL."

validateAuthority :: Text -> Either String ()
validateAuthority authority = do
  (host, portPart) <- splitAuthorityHostPort authority
  rejectIf (T.null host) "the base URL has no host."
  validatePortPart portPart

splitAuthorityHostPort :: Text -> Either String (Text, Text)
splitAuthorityHostPort authority = case T.uncons authority of
  Just ('[', v6) -> parseIpv6Authority v6
  _ -> do
    let (host, portPart) = T.break (== ':') authority
    rejectIf (T.any (not . isHostChar) host) "the host contains invalid characters."
    Right (host, portPart)

parseIpv6Authority :: Text -> Either String (Text, Text)
parseIpv6Authority v6 = case T.breakOn "]" v6 of
  (addr, close)
    | not (T.null close) && not (T.null addr) && T.all isIpv6Char addr ->
        Right (addr, T.drop 1 close)
  _ -> Left "the IPv6 host is malformed."

isIpv6Char :: Char -> Bool
isIpv6Char c = isHexDigit c || c `elem` (":." :: String)

isHostChar :: Char -> Bool
isHostChar c = isAscii c && (isAlphaNum c || c `elem` ("-._~" :: String))

validatePortPart :: Text -> Either String ()
validatePortPart portPart = case T.uncons portPart of
  Nothing -> Right ()
  Just (':', port)
    | isValidPortText port -> Right ()
  _ -> Left "the port is malformed."

isValidPortText :: Text -> Bool
isValidPortText port =
  not (T.null port)
    && T.all isDigit port
    && case readMaybe (T.unpack port) :: Maybe Int of
         Just n -> n >= 1 && n <= 65535
         Nothing -> False

validateUrlPath :: Text -> Either String ()
validateUrlPath = validatePathChars . T.unpack

validatePathChars :: String -> Either String ()
validatePathChars [] = Right ()
validatePathChars ('%' : rest) = validatePercentEscape rest >>= validatePathChars
validatePathChars (c : cs)
  | isAllowedPathChar c = validatePathChars cs
  | otherwise = Left "the path contains characters that must be percent-encoded."

validatePercentEscape :: String -> Either String String
validatePercentEscape (a : b : cs)
  | isHexDigit a && isHexDigit b = Right cs
validatePercentEscape _ = Left "the path contains a malformed percent escape."

isAllowedPathChar :: Char -> Bool
isAllowedPathChar c = isAscii c && (isAlphaNum c || c `elem` ("/-._~!$&'()*+,;=:@" :: String))

-- | How the TUI accounts for cost the endpoint does not report. OpenRouter
-- and compatible providers use reported cost only; missing cost stays unknown.
data CostPolicy
  = CostReportedOnly
  deriving (Show, Eq)

connectionCostPolicy :: InferenceConnection -> CostPolicy
connectionCostPolicy _ = CostReportedOnly

data ProviderCapabilities = ProviderCapabilities
  { pcToolOwner                 :: !ToolExecutionOwner
  , pcSupportsCustomBaseUrl     :: !Bool
  , pcSupportsApiKey            :: !Bool
  , pcSupportsGoals             :: !Bool
  , pcSupportsCompaction        :: !Bool
  , pcSupportsHachPermissions   :: !Bool
  , pcSupportsToolProfiles      :: !Bool
  , pcSupportsAppendSystemPrompt :: !Bool
  , pcSupportsAddDir            :: !Bool
  , pcSupportsMaxTurns          :: !Bool
  , pcSupportsMaxBudgetUsd      :: !Bool
  , pcSupportsEffortLevel       :: !Bool
  , pcProviderLockedSessions    :: !Bool
  , pcStartupNotice             :: !(Maybe Text)
  , pcRunnerBadge               :: !(Maybe Text)
  } deriving (Show, Eq)

providerCapabilities :: InferenceInterface -> ProviderCapabilities
providerCapabilities = \case
  InterfaceOpenRouter -> standardCaps
  InterfaceOpenAICompatible -> standardCaps
  InterfaceOpenCodeGo -> standardCaps { pcSupportsCustomBaseUrl = False }
  InterfaceChatGPT -> standardCaps
    { pcSupportsCustomBaseUrl = False
    , pcSupportsApiKey = False
    , pcProviderLockedSessions = True
    , pcStartupNotice = Just "Using ChatGPT plan. Manage usage: https://chatgpt.com/settings/usage"
    }
  InterfaceAntigravity -> externalCaps AntigravityAgent
  InterfaceXAI -> externalCaps GrokAgent
  where
    externalCaps agent = ProviderCapabilities
      { pcToolOwner = ExternalAgentTools agent
      , pcSupportsCustomBaseUrl = False
      , pcSupportsApiKey = False
      , pcSupportsGoals = False
      , pcSupportsCompaction = False
      , pcSupportsHachPermissions = False
      , pcSupportsToolProfiles = False
      , pcSupportsAppendSystemPrompt = False
      , pcSupportsAddDir = False
      , pcSupportsMaxTurns = False
      , pcSupportsMaxBudgetUsd = False
      , pcSupportsEffortLevel = False
      , pcProviderLockedSessions = True
      , pcStartupNotice = Just $ case agent of
          AntigravityAgent -> "Using Antigravity (Google AI subscription). Tools are executed by Antigravity (agy), not Hach."
          GrokAgent -> "Using Grok Build. Grok runs tools. Hach cannot enforce its permission rules or hooks."
      , pcRunnerBadge = Just (" ✻ " <> externalAgentRunner (externalAgentConfig agent) <> "   ")
      }
    standardCaps = ProviderCapabilities
      { pcToolOwner = HachOwnedTools
      , pcSupportsCustomBaseUrl = True
      , pcSupportsApiKey = True
      , pcSupportsGoals = True
      , pcSupportsCompaction = True
      , pcSupportsHachPermissions = True
      , pcSupportsToolProfiles = True
      , pcSupportsAppendSystemPrompt = True
      , pcSupportsAddDir = True
      , pcSupportsMaxTurns = True
      , pcSupportsMaxBudgetUsd = True
      , pcSupportsEffortLevel = True
      , pcProviderLockedSessions = False
      , pcStartupNotice = Nothing
      , pcRunnerBadge = Nothing
      }

--------------------------------------------------------------------------------
-- OpenRouter Model Metadata & Context Limits
--------------------------------------------------------------------------------

-- | Model limits mapping model identifiers and aliases to context length in tokens.
type ModelLimits = Map Text Int

-- | Extract models endpoint from an inference connection.
-- For an OpenRouter connection ending in "/chat/completions",
-- this resolves to "/models".
openRouterModelsEndpoint :: InferenceConnection -> Maybe Text
openRouterModelsEndpoint conn
  | icInterface conn == InterfaceOpenRouter =
      let ep = icEndpoint conn
      in if "/chat/completions" `T.isSuffixOf` ep
           then Just (T.dropEnd (T.length "/chat/completions") ep <> "/models")
           else Just (openRouterBaseUrl <> "/models")
  | otherwise = Nothing

-- | Parse OpenRouter /models response into a mapping of model ID to context length.
parseOpenRouterModels :: LBS.ByteString -> Either String ModelLimits
parseOpenRouterModels bs = do
  val <- Aeson.eitherDecode bs
  AesonTypes.parseEither parseModels val
  where
    parseModels = withObject "OpenRouterModels" $ \o -> do
      items <- (o .: "data" :: AesonTypes.Parser [Value])
      entries <- forM items $ withObject "ModelEntry" $ \m -> do
        mid <- m .: "id"
        mSlug <- m .:? "canonical_slug"
        mClen <- m .:? "context_length"
        pure [ (k, clen) | Just clen <- [mClen], k <- mid : maybe [] pure mSlug ]
      pure (Map.fromList (concat entries))

-- Discovery can report a usable ID without supplying context or reasoning metadata.
data ModelInfo = ModelInfo
  { miId :: !Text
  , miLabel :: !(Maybe Text)
  , miContext :: !(Maybe Int)
  , miEfforts :: !(Maybe [EffortLevel])
  } deriving (Show, Eq)

fetchHttpModels :: Manager -> InferenceConnection -> IO (Either Text (Maybe [ModelInfo]))
fetchHttpModels manager conn = case httpModelsEndpoint conn of
  Nothing -> pure (Right Nothing)
  Just endpoint -> do
    result <- trySync (requestModels manager conn endpoint)
    pure (classifyModelsResponse (icApiKey conn) result)

httpModelsEndpoint :: InferenceConnection -> Maybe Text
httpModelsEndpoint conn
  | icInterface conn == InterfaceOpenCodeGo = Just openCodeGoCatalogUrl
  | icInterface conn `elem` [InterfaceOpenRouter, InterfaceOpenAICompatible] =
      (<> "/models") <$> T.stripSuffix "/chat/completions" (icEndpoint conn)
  | otherwise = Nothing

classifyModelsResponse
  :: Maybe Text
  -> Either SomeException (Int, Maybe LBS.ByteString)
  -> Either Text (Maybe [ModelInfo])
classifyModelsResponse _ (Right (status, _))
  | status == 401 || status == 403 =
      Left "The provider rejected the model catalog credentials."
classifyModelsResponse mKey (Right (_, body)) =
  Right (body >>= parseModelCatalog mKey)
classifyModelsResponse _ (Left _) = Right Nothing

openCodeGoCatalogUrl :: Text
openCodeGoCatalogUrl = openCodeGoRoot <> "/v1/models"

newtype FreeGoModel = FreeGoModel Text

freeGoModelId :: FreeGoModel -> Text
freeGoModelId (FreeGoModel model) = model

discoverOpenCodeGoModel :: Manager -> InferenceConnection -> IO (Either Text FreeGoModel)
discoverOpenCodeGoModel manager conn
  | icInterface conn /= InterfaceOpenCodeGo = pure (Left "Expected an OpenCode Go connection.")
  | otherwise = do
      result <- trySync (requestModels manager conn openCodeGoCatalogUrl)
      pure $ case result of
        Right (200, Just body) -> chooseOpenCodeGoModel (icApiKey conn) body
        Right (status, _) | status `elem` [401, 403] -> Left "OpenCode Go rejected the catalog credentials. Check OPENCODE_API_KEY."
        _ -> Left "Could not load the OpenCode Go model catalog. Retry or specify --model."

chooseOpenCodeGoModel :: Maybe Text -> LBS.ByteString -> Either Text FreeGoModel
chooseOpenCodeGoModel key body = do
  facts <- maybe (Left "Invalid OpenCode Go model catalog. Retry or specify --model.") Right
    (parseCatalog (goModelFact key) body)
  let admitted = Map.mapMaybe id (Map.fromListWith (*>) facts)
      selected = Map.lookup openCodeGoPreferredModel admitted <|> listToMaybe (Map.elems admitted)
  maybe (Left noEligibleGoModel) Right selected
  where
    noEligibleGoModel = "No free OpenCode Go model with tool support and training disabled was confirmed. Specify --model to choose one explicitly."

goModelFact :: Maybe Text -> Value -> AesonTypes.Parser (Text, Maybe FreeGoModel)
goModelFact key = withObject "Go model" $ \entry -> do
  model <- catalogModelId key entry
  pure (model, FreeGoModel model <$ AesonTypes.parseMaybe eligibleGoModel entry)

eligibleGoModel :: Aeson.Object -> AesonTypes.Parser ()
eligibleGoModel entry = do
  kind <- entry .: "type"
  supportsTools <- entry .: "capabilities" >>= (.: "tools") >>= (.: "supported")
  trains <- entry .: "go" >>= (.: "training")
  guard (kind == ("chat" :: Text) && supportsTools && not trains)
  cost <- entry .: "cost"
  textCost <- cost .: "text"
  input <- textCost .: "input" >>= (.: "price")
  output <- textCost .: "output" >>= (.: "price")
  guard (input == Aeson.Number 0 && output == Aeson.Number 0)
  guard (all zeroGoCharge (KM.elems cost))

zeroGoCharge :: Value -> Bool
zeroGoCharge (Aeson.Number amount) = amount == 0
zeroGoCharge (Aeson.Object fields) = not (KM.null fields) && all zeroGoCharge (KM.elems fields)
zeroGoCharge _ = False

parseCatalog :: (Value -> AesonTypes.Parser a) -> LBS.ByteString -> Maybe [a]
parseCatalog parseEntry bytes = do
  value <- Aeson.decode bytes
  AesonTypes.parseMaybe
    (withObject "model catalog" (\o -> mapMaybe (AesonTypes.parseMaybe parseEntry) <$> o .: "data"))
    value

parseModelCatalog :: Maybe Text -> LBS.ByteString -> Maybe [ModelInfo]
parseModelCatalog = parseCatalog . parseModelEntry

catalogModelId :: Maybe Text -> Aeson.Object -> AesonTypes.Parser Text
catalogModelId key entry = do
  model <- entry .: "id"
  guard (validModelId model && redactSecret key model == model)
  pure model

parseModelEntry :: Maybe Text -> Value -> AesonTypes.Parser ModelInfo
parseModelEntry mKey = withObject "model" $ \o -> do
  model <- catalogModelId mKey o
  let label = sanitizeModelLabel . redactSecret mKey <$> optionalField o "name"
      ctx = optionalField o "context_length"
      efforts = parseModelEfforts o
  pure (ModelInfo model label ctx efforts)

parseModelEfforts :: Aeson.Object -> Maybe [EffortLevel]
parseModelEfforts o = case optionalField o "supported_reasoning_efforts" of
  Just values -> Just (rights (map parseEffortLevel values))
  Nothing -> fromParameters <$> optionalField o "supported_parameters"
  where
    fromParameters params
      | any (`elem` (params :: [Text])) ["reasoning", "reasoning_effort"] = [EffortLow, EffortMedium, EffortHigh]
      | otherwise = []

optionalField :: FromJSON a => Aeson.Object -> Key -> Maybe a
optionalField obj key = join (AesonTypes.parseMaybe (.:? key) obj)

sanitizeModelLabel :: Text -> Text
sanitizeModelLabel =
  T.take 200 . T.filter (\ch -> not (isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]))

redactSecret :: Maybe Text -> Text -> Text
redactSecret (Just key) value | not (T.null key) = T.replace key "[REDACTED]" value
redactSecret _ value = value

requestModels :: Manager -> InferenceConnection -> Text -> IO (Int, Maybe LBS.ByteString)
requestModels mgr conn endpoint = do
  req0 <- parseRequest (T.unpack endpoint)
  let req = req0
        { requestHeaders = [(hUserAgent, userAgent), ("Accept", "application/json")]
            ++ maybe [] (\k -> [(hAuthorization, "Bearer " <> TE.encodeUtf8 k)]) (icApiKey conn)
        , responseTimeout = responseTimeoutMicro 3000000
        , redirectCount = 0
        , checkResponse = \_ _ -> pure ()
        }
  resp <- httpLbs req mgr
  let status = statusCode (responseStatus resp)
  pure (status, if status >= 200 && status < 300 then Just (responseBody resp) else Nothing)

-- | Determine cache file path for OpenRouter model metadata.
openRouterCacheFilePath :: IO (Maybe FilePath)
openRouterCacheFilePath = do
  mCustom <- lookupEnv "HACH_CACHE_DIR"
  case mCustom of
    Just dir | not (null dir) -> pure (Just (dir </> "openrouter-models.json"))
    _ -> do
      res <- trySync (getXdgDirectory XdgCache "hach")
      case res of
        Right cacheDir -> pure (Just (cacheDir </> "openrouter-models.json"))
        Left _ -> do
          homeRes <- trySync getHomeDirectory
          case homeRes of
            Right home -> pure (Just (home </> ".cache" </> "hach" </> "openrouter-models.json"))
            Left _     -> pure Nothing

-- | Save model limits mapping to disk cache.
saveOpenRouterModelsCache :: FilePath -> ModelLimits -> IO ()
saveOpenRouterModelsCache path limits = do
  let dir = takeDirectory path
  createDirectoryIfMissing True dir
  bracketOnError (openBinaryTempFile dir "openrouter-models.tmp") cleanup $ \(tmp, handle) -> do
    LBS.hPut handle (Aeson.encode limits)
    hClose handle
    renameFile tmp path
  where
    cleanup (tmp, handle) = hClose handle `finally`
      (removeFile tmp `catchIOError` \err -> if isDoesNotExistError err then pure () else ioError err)

-- | Load model limits from disk cache. Supports both the map format and raw OpenRouter response.
loadOpenRouterModelsCache :: FilePath -> IO (Maybe ModelLimits)
loadOpenRouterModelsCache path = do
  exists <- doesFileExist path
  if not exists
    then pure Nothing
    else do
      bsRes <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
      case bsRes of
        Left _ -> pure Nothing
        Right bs -> case Aeson.decodeStrict bs of
          Just limits -> pure (Just limits)
          Nothing -> case parseOpenRouterModels (LBS.fromStrict bs) of
            Right limits -> pure (Just limits)
            Left _       -> pure Nothing

-- | Fetch model metadata from OpenRouter models endpoint with bounded timeout and disk caching.
-- When offline or when the endpoint fails, returns the cached metadata if available.
fetchOpenRouterModels :: Manager -> InferenceConnection -> IO (Maybe ModelLimits)
fetchOpenRouterModels mgr conn = do
  case openRouterModelsEndpoint conn of
    Nothing -> pure Nothing
    Just endpoint -> do
      mCachePath <- if endpoint == openRouterBaseUrl <> "/models" then openRouterCacheFilePath else pure Nothing
      netRes <- trySync (fetchWithTimeout endpoint)
      case netRes of
        Right (Just limits) -> do
          forM_ mCachePath $ \cp ->
            void (trySync (saveOpenRouterModelsCache cp limits))
          pure (Just limits)
        _ -> do
          case mCachePath of
            Nothing -> pure Nothing
            Just cp -> do
              cacheRes <- trySync (loadOpenRouterModelsCache cp)
              pure (either (const Nothing) id cacheRes)
  where
    fetchWithTimeout endpoint = do
      (_, bytes) <- requestModels mgr conn endpoint
      pure (bytes >>= either (const Nothing) Just . parseOpenRouterModels)

--------------------------------------------------------------------------------
-- Requests
--------------------------------------------------------------------------------

-- | Outgoing chat completion request payload.
data ChatRequest = ChatRequest
  { reqModel      :: !Text
  , reqMessages   :: ![Message]
  , reqTools      :: ![ToolDef]
  , reqToolChoice :: !(Maybe Text)
  , reqEffort     :: !(Maybe EffortLevel)
  } deriving (Show, Eq)

-- | The OpenRouter encoding, kept as the default instance.
instance ToJSON ChatRequest where
  toJSON = encodeChatRequest InterfaceOpenRouter

-- | Encode a request in the interface's dialect. The dialects differ only in
-- how a configured effort is spelled; an unset effort sends neither form.
encodeChatRequest :: InferenceInterface -> ChatRequest -> Value
encodeChatRequest iface = encodeChatRequestWithMaxTokens iface Nothing

encodeChatRequestWithMaxTokens :: InferenceInterface -> Maybe Int -> ChatRequest -> Value
encodeChatRequestWithMaxTokens InterfaceChatGPT maxTokens ChatRequest{..} =
  encodeResponsesRequestWithMaxTokens maxTokens reqModel reqMessages reqTools reqToolChoice reqEffort
encodeChatRequestWithMaxTokens iface maxTokens ChatRequest{..} =
  object (base ++ toolsPart ++ effortPart ++ [maxTokensField .= n | Just n <- [maxTokens]])
  where
    base = [ "model" .= reqModel, "messages" .= map providerMessage (wireTurns reqMessages) ]
    toolsPart
      | null reqTools = []
      | otherwise =
          [ "tools" .= reqTools
          , "tool_choice" .= fromMaybe "auto" reqToolChoice
          ]
    effortPart = case (iface, reqEffort) of
      (_, Nothing) -> []
      (InterfaceOpenRouter, Just effort) -> [ "reasoning" .= object ["effort" .= effort] ]
      (_, Just effort) -> [ "reasoning_effort" .= effort ]
    maxTokensField = case iface of
      InterfaceOpenRouter -> "max_tokens"
      _ -> "max_completion_tokens"

--------------------------------------------------------------------------------
-- Responses
--------------------------------------------------------------------------------

-- Helper wire types for the Chat Completions response envelope.
data ChoiceWire = ChoiceWire !AssistantResponse !(Maybe Text) !(Maybe Text)

instance FromJSON ChoiceWire where
  parseJSON = withObject "ChoiceWire" $ \o -> do
    msg <- o .: "message"
    refusal <- withObject "message" (\m -> m .:? "refusal") msg
    ChoiceWire <$> parseJSON msg <*> pure refusal <*> o .:? "finish_reason"

data CompletionEnvelope = CompletionEnvelope ![ChoiceWire] !(Maybe TokenUsage)

instance FromJSON CompletionEnvelope where
  parseJSON = withObject "CompletionEnvelope" $ \o ->
    CompletionEnvelope <$> o .: "choices" <*> parseResponseUsage o

parseResponseUsage :: Aeson.Object -> AesonTypes.Parser (Maybe TokenUsage)
parseResponseUsage o = do
  mUsage <- o .:? "usage"
  mCost <- o .:? "cost"
  mTotalCost <- o .:? "total_cost"
  pure $ case (mUsage, mCost <|> mTotalCost) of
    (Just u, Just rc) | Nothing <- tuCost u -> Just u { tuCost = Just rc }
    (Just u, _) -> Just u
    (Nothing, Just rc) -> Just (TokenUsage 0 0 0 0 (Just rc))
    (Nothing, Nothing) -> Nothing

-- | Parse an OpenRouter response body.
parseChatResponse :: LBS.ByteString -> Either Text AssistantResponse
parseChatResponse = parseCompletion InterfaceOpenRouter

-- | Parse a successful (2xx) response body in the interface's dialect. An
-- error envelope is a failure whatever the status. OpenRouter keeps its
-- tolerated standalone-message fallback; compatible mode requires the
-- standard choices envelope and a first message that says something.
parseCompletion :: InferenceInterface -> LBS.ByteString -> Either Text AssistantResponse
parseCompletion iface body
  | Just errMsg <- decodeErrorEnvelope iface body = Left errMsg
  | otherwise = case Aeson.eitherDecode body of
      Right (CompletionEnvelope (ChoiceWire msg refusal finish : _) mUsage) ->
        let resp = msg { respUsage = mUsage }
        in case iface of
             InterfaceOpenRouter -> Right resp
             _ -> validateUsableCompletion iface resp refusal finish
      Right (CompletionEnvelope [] _) ->
        Left (interfaceLabel iface <> " returned empty choices array.")
      Left envelopeErr -> decodeFallbackCompletion iface body envelopeErr

decodeErrorEnvelope :: InferenceInterface -> LBS.ByteString -> Maybe Text
decodeErrorEnvelope iface body = case Aeson.decode body :: Maybe Value of
  Just (Aeson.Object o) -> ((apiErrorPrefix iface <> ": ") <>) <$> errorPayloadMessage o
  _ -> Nothing

decodeFallbackCompletion :: InferenceInterface -> LBS.ByteString -> String -> Either Text AssistantResponse
decodeFallbackCompletion InterfaceOpenRouter body _
  | Right directMsg <- Aeson.eitherDecode body
  , isNonEmptyResponse directMsg = Right directMsg
decodeFallbackCompletion iface _ envelopeErr =
  Left (interfaceLabel iface <> " response JSON parse failure: " <> T.pack envelopeErr)

isNonEmptyResponse :: AssistantResponse -> Bool
isNonEmptyResponse (AssistantResponse mContent calls mUsage) =
  hasNonBlankText mContent || not (null calls) || isJust mUsage

hasNonBlankText :: Maybe Text -> Bool
hasNonBlankText = maybe False (not . T.null . T.strip)

validateUsableCompletion
  :: InferenceInterface -> AssistantResponse -> Maybe Text -> Maybe Text -> Either Text AssistantResponse
validateUsableCompletion iface resp refusal finish
  | hasNonBlankText (respContent resp) || not (null (respToolCalls resp)) = Right resp
  | Just r <- refusal, not (T.null (T.strip r)) =
      Left (interfaceLabel iface <> " refused the request: " <> T.strip r)
  | finish == Just "content_filter" =
      Left (interfaceLabel iface <> " blocked the completion with a content filter.")
  | otherwise =
      Left (interfaceLabel iface <> " returned a completion with no text or tool calls.")

apiErrorPrefix :: InferenceInterface -> Text
apiErrorPrefix InterfaceChatGPT          = "ChatGPT plan error"
apiErrorPrefix InterfaceOpenRouter       = "OpenRouter API error"
apiErrorPrefix InterfaceOpenAICompatible = "OpenAI-compatible API error"
apiErrorPrefix InterfaceOpenCodeGo       = "OpenCode Go API error"
apiErrorPrefix InterfaceAntigravity      = "Antigravity error"
apiErrorPrefix InterfaceXAI              = "Grok Build error"

-- | The useful message in an error envelope, if the body is one.
errorPayloadMessage :: Aeson.Object -> Maybe Text
errorPayloadMessage o =
  case AesonTypes.parseMaybe (.: "error") o of
    Just (Aeson.String msg) -> Just msg
    Just (Aeson.Object errObj) -> Just (formatErrorObject errObj)
    _ -> AesonTypes.parseMaybe (.: "message") o

formatErrorObject :: Aeson.Object -> Text
formatErrorObject errObj = case (mMsg, mRaw) of
  (Just msg, Just inner)
    | not (T.null inner) && inner /= msg -> msg <> ": " <> inner
  (Just msg, _) -> msg
  (Nothing, Just inner) | not (T.null inner) -> inner
  _ -> fromMaybe (TE.decodeUtf8 (LBS.toStrict (Aeson.encode errObj))) (mDetail <|> mCode)
  where
    mMsg = AesonTypes.parseMaybe (.: "message") errObj
    mDetail = AesonTypes.parseMaybe (.: "detail") errObj
    mRaw = extractInnerErrorText
      <$> AesonTypes.parseMaybe (\obj -> obj .: "metadata" >>= (.: "raw")) errObj
    mCode = (\c -> "Error code " <> T.pack (show (c :: Int)))
      <$> AesonTypes.parseMaybe (.: "code") errObj

extractInnerErrorText :: Text -> Text
extractInnerErrorText raw =
  case Aeson.decode (LBS.fromStrict (TE.encodeUtf8 raw)) :: Maybe Value of
    Just (Aeson.Object innerObj) ->
      case AesonTypes.parseMaybe parseNestedErrorMessage innerObj of
        Just nested | not (T.null nested) -> nested
        _ -> raw
    _ -> raw

parseNestedErrorMessage :: Aeson.Object -> AesonTypes.Parser Text
parseNestedErrorMessage obj =
  (obj .: "error" >>= parseNestedErrorValue) <|> obj .: "message"

parseNestedErrorValue :: Value -> AesonTypes.Parser Text
parseNestedErrorValue (Aeson.String m) = pure m
parseNestedErrorValue (Aeson.Object e) = e .: "message"
parseNestedErrorValue _ = fail "no nested error message"

--------------------------------------------------------------------------------
-- Transport
--------------------------------------------------------------------------------

-- | The HTTP manager shared by every inference request. http-client would
-- otherwise resend a request whose reused connection fails.
newInferenceManager :: IO Manager
newInferenceManager =
  newManager tlsManagerSettings { managerRetryableException = const False }

-- | Send one request over the connection. There is exactly one attempt: no
-- redirect is followed, nothing is retried, and nothing falls back to
-- another endpoint. Every diagnostic is bounded, stripped of terminal
-- controls, and has the connection's key redacted. Asynchronous exceptions
-- (cancellation) propagate rather than becoming an API error.
sendInference :: Manager -> InferenceConnection -> ChatRequest -> IO (Either Text AssistantResponse)
sendInference mgr conn req =
  first fst <$> sendInferenceRequest [] Nothing mgr conn req

-- | Replay only the pending interactive completion, on the same connection.
sendInteractiveInference :: [IO Bool] -> Manager -> InferenceConnection -> ChatRequest -> IO (Either Text AssistantResponse)
sendInteractiveInference onRetry mgr conn req =
  first fst <$> sendInferenceRequest onRetry Nothing mgr conn req

-- | Bound the output and retain reported usage even if the reply is unusable.
sendInferenceWithMaxTokens
  :: Int -> Manager -> InferenceConnection -> ChatRequest
  -> IO (Either (Text, Maybe TokenUsage) AssistantResponse)
sendInferenceWithMaxTokens = sendInferenceRequest [] . Just

sendInferenceRequest
  :: [IO Bool] -> Maybe Int -> Manager -> InferenceConnection -> ChatRequest
  -> IO (Either (Text, Maybe TokenUsage) AssistantResponse)
sendInferenceRequest _ _ _ InferenceConnection{icInterface = InterfaceAntigravity} _ =
  pure (Left ("Antigravity runs through ACP, not Hach HTTP inference.", Nothing))
sendInferenceRequest _ _ _ InferenceConnection{icInterface = InterfaceXAI} _ =
  pure (Left ("Grok Build requires ACP through the Grok CLI.", Nothing))
sendInferenceRequest onRetry maxTokens mgr InferenceConnection{icInterface = InterfaceChatGPT} ChatRequest{..} =
  sendChatGPTResponsesWithMaxTokens onRetry maxTokens mgr reqModel reqMessages reqTools reqToolChoice reqEffort
sendInferenceRequest onRetry maxTokens mgr conn chatReq = do
  req <- buildInferenceHttpRequest conn maxTokens chatReq
  res <- trySync $ withInferenceResponse onRetry Nothing req mgr $ \response -> do
    body <- LBS.fromChunks <$> brConsume (responseBody response)
    pure response {responseBody = body}
  pure $ case res of
    Left ex -> Left (sanitizeWith (icApiKey conn) (formatRequestFailure conn ex), Nothing)
    Right response ->
      first (\err -> (sanitizeWith (icApiKey conn) err, extractResponseUsage response))
        (classifyInferenceResponse conn response)

buildInferenceHttpRequest :: InferenceConnection -> Maybe Int -> ChatRequest -> IO Request
buildInferenceHttpRequest InferenceConnection{..} maxTokens chatReq = do
  initReq <- parseRequest (T.unpack icEndpoint)
  pure initReq
    { method = "POST"
    , requestHeaders = authHeader ++ (hContentType, "application/json") : attributionHeaders icInterface icSessionId
    , requestBody = RequestBodyLBS (Aeson.encode (encodeChatRequestWithMaxTokens icInterface maxTokens chatReq))
    , redirectCount = 0
    , checkResponse = \_ _ -> pure ()
    }
  where
    authHeader = [(hAuthorization, "Bearer " <> TE.encodeUtf8 k) | Just k <- [icApiKey]]

attributionHeaders :: InferenceInterface -> Maybe Text -> [(HeaderName, BS.ByteString)]
attributionHeaders InterfaceOpenRouter _ =
  [ ("HTTP-Referer", "https://github.com/jonbaldie/agent")
  , ("X-Title", "Haskell Agentic Coding Harness")
  ]
attributionHeaders InterfaceOpenCodeGo sessionId =
  (hUserAgent, userAgent) : [("x-opencode-session", urlEncode False (TE.encodeUtf8 sid)) | Just sid <- [sessionId]]
attributionHeaders _ _ = []

extractResponseUsage :: Response LBS.ByteString -> Maybe TokenUsage
extractResponseUsage response
  | code >= 200 && code < 300 =
      join (Aeson.decode (responseBody response) >>= AesonTypes.parseMaybe parseResponseUsage)
  | otherwise = Nothing
  where
    code = statusCode (responseStatus response)

classifyInferenceResponse :: InferenceConnection -> Response LBS.ByteString -> Either Text AssistantResponse
classifyInferenceResponse InferenceConnection{..} response
  | code >= 200 && code < 300 = parseCompletion icInterface (responseBody response)
  | code >= 300 && code < 400 =
      Left (statusPrefix <> ": redirect refused; inference requests are never redirected. Check the base URL.")
  | otherwise = Left (statusPrefix <> ": " <> formatHttpErrorDetail icApiKey response)
  where
    code = statusCode (responseStatus response)
    statusPrefix = apiErrorPrefix icInterface <> " (HTTP " <> T.pack (show code) <> ")"

formatHttpErrorDetail :: Maybe Text -> Response LBS.ByteString -> Text
formatHttpErrorDetail mKey response = case Aeson.decode body of
  Just (Aeson.Object o) | Just msg <- errorPayloadMessage o -> msg
  _
    | LBS.null body -> decodeLenient (LBS.fromStrict (statusMessage (responseStatus response)))
    | otherwise -> diagnosticExcerpt mKey (decodeLenient body)
  where
    body = responseBody response

formatRequestFailure :: InferenceConnection -> SomeException -> Text
formatRequestFailure InferenceConnection{..} ex =
  interfaceLabel icInterface <> " request failed: " <> case fromException ex of
    Just (HttpExceptionRequest _ content) -> describeHttpExceptionContent icEndpoint content
    Just (InvalidUrlException _ reason) -> "invalid URL (" <> T.pack reason <> ")"
    Nothing -> T.pack (displayException ex)

describeHttpExceptionContent :: Text -> HttpExceptionContent -> Text
describeHttpExceptionContent endpoint = \case
  ConnectionFailure inner -> "could not connect to " <> endpoint <> " (" <> T.pack (displayException inner) <> ")"
  ConnectionTimeout -> "timed out connecting to " <> endpoint
  ResponseTimeout -> "timed out waiting for a response from " <> endpoint
  TooManyRedirects _ -> "redirect refused; inference requests are never redirected. Check the base URL."
  other -> T.pack (takeWhile (/= ' ') (show other)) <> " while contacting " <> endpoint

-- | Longest transport-generated diagnostic.
maxDiagnosticLength :: Int
maxDiagnosticLength = 2048

-- | Make text from the network safe to show and store: redact the key first
-- (so truncation cannot leave a fragment of it), then neutralise terminal
-- control characters, then bound the length.
diagnosticExcerpt :: Maybe Text -> Text -> Text
diagnosticExcerpt = sanitizeWith

sanitizeWith :: Maybe Text -> Text -> Text
sanitizeWith mKey = bound . T.map neutralise . redactSecret mKey
  where
    neutralise c = if isControl c then ' ' else c
    marker = " …[truncated]"
    bound t
      | T.length t <= maxDiagnosticLength = t
      | otherwise = T.take (maxDiagnosticLength - T.length marker) t <> marker

decodeLenient :: LBS.ByteString -> Text
decodeLenient = TE.decodeUtf8With TEE.lenientDecode . LBS.toStrict
