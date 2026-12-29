{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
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
  , discoverOpenCodeGoCatalog
  , defaultInferenceEffort
  , openAIBaseUrl
  , antigravityEndpoint
  , xaiEndpoint
  , mkInferenceConnection
  , NormalizedBaseUrl
  , normalizedBaseUrlRoot
  , normalizedBaseUrlEndpoint
  , openRouterNormalizedBaseUrl
  , openAINormalizedBaseUrl
  , openCodeGoNormalizedBaseUrl
  , parseNormalizedBaseUrl
  , mkNormalizedInferenceConnection
  , openRouterConnection
  , chatCompletionsEndpoint
  , validateApiKey
  , CostPolicy(..)
  , connectionCostPolicy
  , ProviderCapabilities(..)
  , providerCapabilities
    -- * Model metadata & context limits
  , ModelLimits
  , ModelInfo(ModelInfoData, ModelInfo, miId, miLabel, miContext, miEfforts, miAliases)
  , ModelCatalogEndpoint
  , ModelCatalog
  , CatalogFetchResult(..)
  , catalogEntriesFor
  , endpointCatalogLoaded
  , endpointCatalogEntries
  , lookupModelCatalog
  , replaceEndpointCatalog
  , dedupModelInfos
  , projectCatalogLimits
  , parseModelCatalog
  , fetchHttpModels
  , fetchHttpModelsCatalog
  , openRouterModelsEndpoint
  , parseOpenRouterModels
  , parseOpenRouterModelsWithCredential
  , openRouterCacheFilePath
  , saveOpenRouterModelsCache
  , loadOpenRouterModelsCache
  , loadOpenRouterModelsCacheFor
  , fetchOpenRouterModels
  , fetchOpenRouterStartupCatalog
    -- * Requests and responses
  , ChatRequest(..)
  , encodeChatRequest
  , parseChatResponse
  , parseCompletion
    -- * Transport
  , newInferenceManager
  , sendInference
  , sendInteractiveInference
  , sendInteractiveInferenceWithUsage
  , sendInferenceWithUsage
  , sendInferenceWithMaxTokens
  , diagnosticExcerpt
  , redactApiKey
  , redactAssistantResponse
  , maxDiagnosticLength
  ) where

import Hach.Types
import Hach.Exception (trySync)
import Hach.Version (userAgent)
import Hach.ChatGPT.Responses (encodeResponsesRequestWithMaxTokens, sendChatGPTResponsesWithMaxTokens)
import Hach.Inference.Retry
  ( isHostCannotConnect, isTlsConnectionInterrupted, withInferenceResponse )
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
import Data.Bifunctor (bimap, first)
import qualified Data.ByteString as BS
import Control.Monad (forM_, guard, join, void)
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

data NormalizedBaseUrl = NormalizedBaseUrl !Text !Text
  deriving (Show, Eq)

normalizedBaseUrlRoot :: NormalizedBaseUrl -> Text
normalizedBaseUrlRoot (NormalizedBaseUrl root _) = root

normalizedBaseUrlEndpoint :: NormalizedBaseUrl -> Text
normalizedBaseUrlEndpoint (NormalizedBaseUrl _ endpoint) = endpoint

openRouterNormalizedBaseUrl :: NormalizedBaseUrl
openRouterNormalizedBaseUrl =
  NormalizedBaseUrl openRouterBaseUrl (openRouterBaseUrl <> "/chat/completions")

openAINormalizedBaseUrl :: NormalizedBaseUrl
openAINormalizedBaseUrl =
  NormalizedBaseUrl openAIBaseUrl (openAIBaseUrl <> "/chat/completions")

openCodeGoNormalizedBaseUrl :: NormalizedBaseUrl
openCodeGoNormalizedBaseUrl =
  NormalizedBaseUrl openCodeGoBaseUrl (openCodeGoBaseUrl <> "/chat/completions")

parseNormalizedBaseUrl :: Text -> Either String NormalizedBaseUrl
parseNormalizedBaseUrl raw = do
  root <- first formatBaseUrlError (normalizeBaseUrlRoot raw)
  let endpoint = root <> "/chat/completions"
  case parseRequest (T.unpack endpoint) :: Maybe Request of
    Just _  -> Right (NormalizedBaseUrl root endpoint)
    Nothing -> Left (formatBaseUrlError "the base URL is not a valid URL.")

mkNormalizedInferenceConnection
  :: String -> InferenceInterface -> NormalizedBaseUrl -> Maybe Text -> Either String InferenceConnection
mkNormalizedInferenceConnection keyName iface nbu mKey = case iface of
  InterfaceChatGPT ->
    if normalizedBaseUrlRoot nbu == openAIBaseUrl && isNothing mKey
      then Right (InferenceConnection iface (openAIBaseUrl <> "/responses") Nothing Nothing)
      else Left "The ChatGPT plan uses its own sign-in and a fixed OpenAI endpoint."
  InterfaceAntigravity ->
    Left "Antigravity uses its own Google sign-in via agy and does not accept a custom base URL or API key."
  InterfaceXAI ->
    Left "Grok Build requires the official Grok CLI and its own OAuth sign-in."
  InterfaceOpenCodeGo -> openCodeGoConnection checkKey (normalizedBaseUrlRoot nbu) mKey
  InterfaceOpenRouter ->
    InferenceConnection iface (normalizedBaseUrlEndpoint nbu) <$> traverse checkKey mKey <*> pure Nothing
  InterfaceOpenAICompatible ->
    InferenceConnection iface (normalizedBaseUrlEndpoint nbu) <$> traverse checkKey mKey <*> pure Nothing
  where
    checkKey = first ((keyName <> " is invalid: ") <>) . validateApiKey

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
  InterfaceOpenCodeGo -> openCodeGoConnection validateApiKey baseUrl key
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

openCodeGoConnection :: (Text -> Either String Text) -> Text -> Maybe Text -> Either String InferenceConnection
openCodeGoConnection checkKey baseUrl mKey
  | baseUrl /= openCodeGoBaseUrl = Left "OpenCode Go uses a fixed endpoint."
  | otherwise = do
      key <- maybe (Left "OpenCode Go requires an API key.") checkKey mKey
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
chatCompletionsEndpoint = fmap normalizedBaseUrlEndpoint . parseNormalizedBaseUrl

formatBaseUrlError :: String -> String
formatBaseUrlError msg = "Invalid base URL: " <> msg

rejectIf :: Bool -> String -> Either String ()
rejectIf True msg = Left msg
rejectIf False _ = Right ()

checkRules :: [(Bool, String)] -> Either String ()
checkRules = traverse_ (uncurry rejectIf)

normalizeBaseUrlRoot :: Text -> Either String Text
normalizeBaseUrlRoot raw = do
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
  pure (scheme <> "://" <> authority <> root)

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

parseOpenRouterModels :: LBS.ByteString -> Either String ModelLimits
parseOpenRouterModels = parseOpenRouterModelsWithCredential Nothing

parseOpenRouterModelsWithCredential :: Maybe Text -> LBS.ByteString -> Either String ModelLimits
parseOpenRouterModelsWithCredential mCred bs = do
  val <- Aeson.eitherDecode bs
  AesonTypes.parseEither parseModels val
  where
    parseModels = withObject "OpenRouterModels" $ \o -> do
      items <- (o .: "data" :: AesonTypes.Parser [Value])
      let entries = mapMaybe (AesonTypes.parseMaybe (parseModelEntry mCred)) items
      pure (projectCatalogLimits entries)

-- Discovery can report a usable ID without supplying context or reasoning metadata.
data ModelInfo = ModelInfoData
  { miId      :: !Text
  , miLabel   :: !(Maybe Text)
  , miContext :: !(Maybe Int)
  , miEfforts :: !(Maybe [EffortLevel])
  , miAliases :: ![Text]
  } deriving (Show, Eq)

pattern ModelInfo :: Text -> Maybe Text -> Maybe Int -> Maybe [EffortLevel] -> ModelInfo
pattern ModelInfo mid label ctx effs <- ModelInfoData mid label ctx effs _
  where ModelInfo mid label ctx effs = ModelInfoData mid label ctx effs []

{-# COMPLETE ModelInfo #-}

data EndpointCatalog = EndpointCatalog
  { ecEntries :: ![ModelInfo]
  , ecIndex   :: !(Map Text ModelInfo)
  } deriving (Show, Eq)

type ModelCatalogEndpoint = (InferenceInterface, Text)

type ModelCatalog = Map ModelCatalogEndpoint EndpointCatalog

data CatalogFetchResult
  = CatalogFetched ![ModelInfo]
  | CatalogAuthRejected !Text
  | CatalogUnavailable
  deriving (Show, Eq)

catalogEntriesFor :: InferenceConnection -> [ModelInfo] -> ModelCatalog
catalogEntriesFor conn entries =
  replaceEndpointCatalog (icInterface conn) (icEndpoint conn) entries Map.empty

endpointCatalogLoaded :: InferenceConnection -> ModelCatalog -> Bool
endpointCatalogLoaded conn =
  Map.member (icInterface conn, icEndpoint conn)

endpointCatalogEntries :: InferenceConnection -> ModelCatalog -> [ModelInfo]
endpointCatalogEntries conn catalog =
  maybe [] ecEntries (Map.lookup (icInterface conn, icEndpoint conn) catalog)

lookupModelCatalog :: InferenceConnection -> Text -> ModelCatalog -> Maybe ModelInfo
lookupModelCatalog conn model catalog =
  Map.lookup (icInterface conn, icEndpoint conn) catalog >>= Map.lookup (T.strip model) . ecIndex

dedupModelInfos :: [ModelInfo] -> [ModelInfo]
dedupModelInfos = dedupFirstBy (T.strip . miId)

projectCatalogLimits :: [ModelInfo] -> ModelLimits
projectCatalogLimits entries =
  let unique = dedupModelInfos entries
      primaryMap = Map.fromListWith (\_ earlier -> earlier)
        [(T.strip (miId entry), miContext entry) | entry <- unique]
      aliasMap = Map.fromListWith (\_ earlier -> earlier)
        [(T.strip alias, miContext entry) | entry <- unique, alias <- miAliases entry]
  in Map.mapMaybe id (Map.union primaryMap aliasMap)

replaceEndpointCatalog :: InferenceInterface -> Text -> [ModelInfo] -> ModelCatalog -> ModelCatalog
replaceEndpointCatalog iface endpoint entries =
  let unique = dedupModelInfos entries
      primaryMap = Map.fromListWith (\_ earlier -> earlier)
        [(T.strip (miId entry), entry) | entry <- unique]
      aliasMap = Map.fromListWith (\_ earlier -> earlier)
        [(T.strip alias, entry) | entry <- unique, alias <- miAliases entry]
  in Map.insert (iface, endpoint) (EndpointCatalog unique (Map.union primaryMap aliasMap))

fetchHttpModelsCatalog :: Manager -> InferenceConnection -> IO CatalogFetchResult
fetchHttpModelsCatalog manager conn = case httpModelsEndpoint conn of
  Nothing -> pure CatalogUnavailable
  Just endpoint -> do
    result <- trySync (requestModels manager conn endpoint)
    pure (classifyModelsCatalog (icApiKey conn) result)

fetchHttpModels :: Manager -> InferenceConnection -> IO (Either Text (Maybe [ModelInfo]))
fetchHttpModels manager conn = toLegacy <$> fetchHttpModelsCatalog manager conn
  where
    toLegacy (CatalogFetched entries)  = Right (Just entries)
    toLegacy (CatalogAuthRejected err) = Left err
    toLegacy CatalogUnavailable        = Right Nothing

httpModelsEndpoint :: InferenceConnection -> Maybe Text
httpModelsEndpoint conn
  | icInterface conn == InterfaceOpenCodeGo = Just openCodeGoCatalogUrl
  | icInterface conn `elem` [InterfaceOpenRouter, InterfaceOpenAICompatible] =
      (<> "/models") <$> T.stripSuffix "/chat/completions" (icEndpoint conn)
  | otherwise = Nothing

classifyModelsCatalog
  :: Maybe Text
  -> Either SomeException (Int, Maybe LBS.ByteString)
  -> CatalogFetchResult
classifyModelsCatalog _ (Right (status, _))
  | status == 401 || status == 403 =
      CatalogAuthRejected "The provider rejected the model catalog credentials."
classifyModelsCatalog mKey (Right (_, body)) =
  maybe CatalogUnavailable CatalogFetched (body >>= parseModelCatalog mKey)
classifyModelsCatalog _ (Left _) = CatalogUnavailable

openCodeGoCatalogUrl :: Text
openCodeGoCatalogUrl = openCodeGoRoot <> "/v1/models"

newtype FreeGoModel = FreeGoModel Text

freeGoModelId :: FreeGoModel -> Text
freeGoModelId (FreeGoModel model) = model

discoverOpenCodeGoModel :: Manager -> InferenceConnection -> IO (Either Text FreeGoModel)
discoverOpenCodeGoModel manager conn = fmap fst <$> discoverOpenCodeGoCatalog manager conn

discoverOpenCodeGoCatalog :: Manager -> InferenceConnection -> IO (Either Text (FreeGoModel, [ModelInfo]))
discoverOpenCodeGoCatalog manager conn
  | icInterface conn /= InterfaceOpenCodeGo = pure (Left "Expected an OpenCode Go connection.")
  | otherwise = do
      result <- trySync (requestModels manager conn openCodeGoCatalogUrl)
      pure $ case result of
        Right (200, Just body) -> decodeOpenCodeGoCatalog (icApiKey conn) body
        Right (status, _) | status `elem` [401, 403] -> Left "OpenCode Go rejected the catalog credentials. Check OPENCODE_API_KEY."
        _ -> Left "Could not load the OpenCode Go model catalog. Retry or specify --model."

decodeOpenCodeGoCatalog :: Maybe Text -> LBS.ByteString -> Either Text (FreeGoModel, [ModelInfo])
decodeOpenCodeGoCatalog key body = do
  decoded <- maybe (Left "Invalid OpenCode Go model catalog. Retry or specify --model.") Right
    (parseCatalog (goCatalogEntry key) body)
  let facts = [(miId info, mFree) | (info, mFree) <- decoded]
      admitted = Map.mapMaybe id (Map.fromListWith (*>) facts)
      selected = Map.lookup openCodeGoPreferredModel admitted <|> listToMaybe (Map.elems admitted)
      entries = dedupModelInfos (map fst decoded)
  freeModel <- maybe (Left noEligibleGoModel) Right selected
  pure (freeModel, entries)
  where
    noEligibleGoModel = "No free OpenCode Go model with tool support and training disabled was confirmed. Specify --model to choose one explicitly."

goCatalogEntry :: Maybe Text -> Value -> AesonTypes.Parser (ModelInfo, Maybe FreeGoModel)
goCatalogEntry key value = do
  info <- parseModelEntry key value
  eligible <- withObject "Go model" (\entry -> pure (FreeGoModel (miId info) <$ AesonTypes.parseMaybe eligibleGoModel entry)) value
  pure (info, eligible)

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
parseModelCatalog mKey = fmap dedupModelInfos . parseCatalog (parseModelEntry mKey)

catalogModelId :: Maybe Text -> Aeson.Object -> AesonTypes.Parser Text
catalogModelId key entry = do
  model <- entry .: "id"
  guard (validModelId model && redactCredential key model == model)
  pure model

parseCatalogAliases :: Maybe Text -> Aeson.Object -> AesonTypes.Parser [Text]
parseCatalogAliases mKey o = case optionalField o "canonical_slug" of
  Nothing -> pure []
  Just slug -> do
    guard (redactCredential mKey slug == slug)
    pure [slug | validModelId slug]

parseModelEntry :: Maybe Text -> Value -> AesonTypes.Parser ModelInfo
parseModelEntry mKey = withObject "model" $ \o -> do
  model <- catalogModelId mKey o
  aliases <- parseCatalogAliases mKey o
  let label = sanitizeModelLabel . redactCredential mKey <$> optionalField o "name"
      ctx = optionalField o "context_length"
      efforts = parseModelEfforts o
  pure (ModelInfoData model label ctx efforts (filter (/= model) aliases))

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

redactApiKey :: Maybe Text -> Text -> Text
redactApiKey = redactCredential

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

sanitizeModelLimits :: Maybe Text -> ModelLimits -> ModelLimits
sanitizeModelLimits mCred =
  Map.filterWithKey (\k _ -> validModelId k && redactCredential mCred k == k)

loadOpenRouterModelsCache :: FilePath -> IO (Maybe ModelLimits)
loadOpenRouterModelsCache = loadOpenRouterModelsCacheFor Nothing

loadOpenRouterModelsCacheFor :: Maybe Text -> FilePath -> IO (Maybe ModelLimits)
loadOpenRouterModelsCacheFor mCred path = do
  exists <- doesFileExist path
  if not exists
    then pure Nothing
    else do
      bsRes <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
      case bsRes of
        Left _ -> pure Nothing
        Right bs -> case Aeson.decodeStrict bs of
          Just limits -> pure (Just (sanitizeModelLimits mCred limits))
          Nothing -> case parseOpenRouterModelsWithCredential mCred (LBS.fromStrict bs) of
            Right limits -> pure (Just limits)
            Left _       -> pure Nothing

loadCachedOpenRouterLimits :: Maybe Text -> Maybe FilePath -> IO (Maybe ModelLimits)
loadCachedOpenRouterLimits _ Nothing = pure Nothing
loadCachedOpenRouterLimits mCred (Just cp) =
  either (const Nothing) id <$> trySync (loadOpenRouterModelsCacheFor mCred cp)

fetchOpenRouterModels :: Manager -> InferenceConnection -> IO (Maybe ModelLimits)
fetchOpenRouterModels mgr conn = case openRouterModelsEndpoint conn of
  Nothing -> pure Nothing
  Just endpoint -> do
    mCachePath <- if endpoint == openRouterBaseUrl <> "/models" then openRouterCacheFilePath else pure Nothing
    netRes <- trySync (fetchWithTimeout endpoint)
    case netRes of
      Right (Just limits) -> do
        forM_ mCachePath $ \cp ->
          void (trySync (saveOpenRouterModelsCache cp limits))
        pure (Just limits)
      _ -> loadCachedOpenRouterLimits (icApiKey conn) mCachePath
  where
    fetchWithTimeout endpoint = do
      (_, bytes) <- requestModels mgr conn endpoint
      pure (bytes >>= either (const Nothing) Just . parseOpenRouterModelsWithCredential (icApiKey conn))

fetchOpenRouterStartupCatalog :: Manager -> InferenceConnection -> IO (Maybe [ModelInfo], ModelLimits)
fetchOpenRouterStartupCatalog mgr conn = case openRouterModelsEndpoint conn of
  Nothing -> pure (Nothing, Map.empty)
  Just endpoint -> do
    mCachePath <- if endpoint == openRouterBaseUrl <> "/models" then openRouterCacheFilePath else pure Nothing
    fetchHttpModelsCatalog mgr conn >>= \case
      CatalogFetched entries -> do
        let limits = projectCatalogLimits entries
        forM_ mCachePath $ \cp ->
          void (trySync (saveOpenRouterModelsCache cp limits))
        pure (Just entries, limits)
      CatalogAuthRejected _ -> pure (Nothing, Map.empty)
      CatalogUnavailable -> do
        cached <- loadCachedOpenRouterLimits (icApiKey conn) mCachePath
        pure (Nothing, fromMaybe Map.empty cached)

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
parseResponseUsage = pure . extractObjectUsage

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
      Right (CompletionEnvelope (choice : _) mUsage) ->
        validateCompletionChoice iface mUsage choice
      Right (CompletionEnvelope [] _) ->
        Left (interfaceLabel iface <> " returned empty choices array.")
      Left envelopeErr -> decodeFallbackCompletion iface body envelopeErr

validateCompletionChoice
  :: InferenceInterface -> Maybe TokenUsage -> ChoiceWire -> Either Text AssistantResponse
validateCompletionChoice iface mUsage (ChoiceWire msg refusal finish)
  | finish == Just "error" =
      Left (interfaceLabel iface <> " terminated the completion with finish_reason=error.")
  | otherwise =
      let resp = msg { respUsage = mUsage }
      in case iface of
           InterfaceOpenRouter       -> Right resp
           InterfaceOpenAICompatible -> validateUsableCompletion iface resp refusal finish
           InterfaceOpenCodeGo       -> validateUsableCompletion iface resp refusal finish
           InterfaceChatGPT          -> validateUsableCompletion iface resp refusal finish
           InterfaceAntigravity      -> validateUsableCompletion iface resp refusal finish
           InterfaceXAI              -> validateUsableCompletion iface resp refusal finish

decodeErrorEnvelope :: InferenceInterface -> LBS.ByteString -> Maybe Text
decodeErrorEnvelope iface body = case Aeson.decode body :: Maybe Value of
  Just (Aeson.Object o) -> ((apiErrorPrefix iface <> ": ") <>) <$> errorPayloadMessage o
  _ -> Nothing

decodeFallbackCompletion :: InferenceInterface -> LBS.ByteString -> String -> Either Text AssistantResponse
decodeFallbackCompletion iface body envelopeErr = case Aeson.decode body of
  Just (Aeson.Object o)
    | KM.member "choices" o ->
        if hasChoiceErrorFinishReason o
          then Left (interfaceLabel iface <> " terminated the completion with finish_reason=error.")
          else Left (interfaceLabel iface <> " response JSON parse failure: " <> T.pack envelopeErr)
    | iface == InterfaceOpenRouter ->
        decodeOpenRouterStandalone o body envelopeErr
  _ -> Left (interfaceLabel iface <> " response JSON parse failure: " <> T.pack envelopeErr)

decodeOpenRouterStandalone :: Aeson.Object -> LBS.ByteString -> String -> Either Text AssistantResponse
decodeOpenRouterStandalone obj body envelopeErr
  | AesonTypes.parseMaybe (.: "finish_reason") obj == Just ("error" :: Text) =
      Left "OpenRouter terminated the completion with finish_reason=error."
  | Right directMsg <- Aeson.eitherDecode body
  , isNonEmptyResponse directMsg =
      let mUsage = extractObjectUsage obj
      in Right directMsg { respUsage = mUsage <|> respUsage directMsg }
  | otherwise = Left ("OpenRouter response JSON parse failure: " <> T.pack envelopeErr)

hasChoiceErrorFinishReason :: Aeson.Object -> Bool
hasChoiceErrorFinishReason obj = case AesonTypes.parseMaybe (.: "choices") obj of
  Just choices -> any isErrorChoice (choices :: [Value])
  Nothing      -> False
  where
    isErrorChoice (Aeson.Object choice) =
      AesonTypes.parseMaybe (.: "finish_reason") choice == Just ("error" :: Text)
    isErrorChoice _ = False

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

sendInteractiveInferenceWithUsage
  :: [IO Bool] -> Manager -> InferenceConnection -> ChatRequest
  -> IO (Either (Text, Maybe TokenUsage) AssistantResponse)
sendInteractiveInferenceWithUsage onRetry = sendInferenceRequest onRetry Nothing

-- | Send one request with no output token cap while retaining reported usage
-- even if the reply is unusable.
sendInferenceWithUsage
  :: Manager -> InferenceConnection -> ChatRequest
  -> IO (Either (Text, Maybe TokenUsage) AssistantResponse)
sendInferenceWithUsage = sendInferenceRequest [] Nothing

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
      bimap
        (\err -> (sanitizeWith (icApiKey conn) err, extractResponseUsage response))
        (redactAssistantResponse (icApiKey conn))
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
extractResponseUsage response =
  Aeson.decode (responseBody response) >>= extractObjectUsage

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
  InternalException cause | isHostCannotConnect cause -> "could not connect to " <> endpoint
  InternalException cause | isTlsConnectionInterrupted cause ->
    "TLS connection interrupted while contacting " <> endpoint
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
sanitizeWith mKey = bound . T.map neutralise . redactApiKey mKey
  where
    neutralise c = if isControl c then ' ' else c
    marker = " …[truncated]"
    bound t
      | T.length t <= maxDiagnosticLength = t
      | otherwise = T.take (maxDiagnosticLength - T.length marker) t <> marker

decodeLenient :: LBS.ByteString -> Text
decodeLenient = TE.decodeUtf8With TEE.lenientDecode . LBS.toStrict
