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
  , newInferenceManagerFor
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
  ( IOException, SomeAsyncException, SomeException, bracketOnError, displayException, finally
  , fromException, throwIO, toException, try
  )
import Data.Aeson
  ( FromJSON(..), ToJSON(..), Value, object, withObject, (.:), (.:?), (.=)
  )
import qualified Data.Aeson as Aeson
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import Control.Monad (forM, forM_, guard, void)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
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
  , defaultManagerSettings
  , httpLbs
  , newManager
  , parseRequest
  , responseTimeoutMicro
  )
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types.Header (hAuthorization, hContentType)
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
  | InterfaceChatGPT
  | InterfaceAntigravity
  | InterfaceXAI
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Canonical configuration name, as accepted by @--provider@.
interfaceName :: InferenceInterface -> Text
interfaceName InterfaceChatGPT          = "chatgpt"
interfaceName InterfaceOpenRouter       = "openrouter"
interfaceName InterfaceOpenAICompatible = "openai-compatible"
interfaceName InterfaceAntigravity      = externalAgentProvider (externalAgentConfig AntigravityAgent)
interfaceName InterfaceXAI              = externalAgentProvider (externalAgentConfig GrokAgent)

-- | Human-readable name used in diagnostics.
interfaceLabel :: InferenceInterface -> Text
interfaceLabel InterfaceChatGPT          = "ChatGPT plan"
interfaceLabel InterfaceOpenRouter       = "OpenRouter"
interfaceLabel InterfaceOpenAICompatible = "OpenAI-compatible API"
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
mkInferenceConnection InterfaceChatGPT baseUrl key
  | baseUrl == openAIBaseUrl && key == Nothing = Right (InferenceConnection InterfaceChatGPT (openAIBaseUrl <> "/responses") Nothing)
  | otherwise = Left "The ChatGPT plan uses its own sign-in and a fixed OpenAI endpoint."
mkInferenceConnection InterfaceAntigravity baseUrl key
  | baseUrl == antigravityEndpoint && key == Nothing = Right (InferenceConnection InterfaceAntigravity antigravityEndpoint Nothing)
  | otherwise = Left "Antigravity uses its own Google sign-in via agy and does not accept a custom base URL or API key."
mkInferenceConnection InterfaceXAI baseUrl key
  | baseUrl == xaiEndpoint && key == Nothing = Right (InferenceConnection InterfaceXAI xaiEndpoint Nothing)
  | otherwise = Left "Grok Build requires the official Grok CLI and its own OAuth sign-in."
mkInferenceConnection iface baseUrl mKey =
  InferenceConnection iface
    <$> chatCompletionsEndpoint baseUrl
    <*> traverse validateApiKey mKey

-- | The default OpenRouter connection for a key.
openRouterConnection :: Text -> InferenceConnection
openRouterConnection key =
  InferenceConnection InterfaceOpenRouter (openRouterBaseUrl <> "/chat/completions") (Just key)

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
  let url = T.strip raw
  when' (T.null url) "the base URL is blank."
  when' (T.any (\c -> isSpace c || isControl c) url)
    "the base URL contains whitespace or control characters."
  (scheme, rest) <- splitScheme url
  let (authority, path) = T.break (== '/') rest
  when' (T.any (== '?') rest) "the base URL must not contain a query string."
  when' (T.any (== '#') rest) "the base URL must not contain a fragment."
  when' (T.any (== '@') authority) "the base URL must not contain user credentials."
  validateAuthority authority
  validatePath path
  let root = T.dropWhileEnd (== '/') path
  when' ("/chat/completions" `T.isSuffixOf` T.toLower root)
    "give the API root (for example http://localhost:8080/v1), not the /chat/completions route; hach appends it."
  let endpoint = scheme <> "://" <> authority <> root <> "/chat/completions"
  case parseRequest (T.unpack endpoint) :: Maybe Request of
    Just _  -> Right endpoint
    Nothing -> Left "the base URL is not a valid URL."
  where
    when' cond msg = if cond then Left (baseUrlError msg) else Right ()
    -- A URL carrying userinfo is not echoed: it may hold a password.
    baseUrlError msg
      | hasUserinfo = "Invalid base URL: " <> msg
      | otherwise = "Invalid base URL " <> show (T.strip raw) <> ": " <> msg
    hasUserinfo =
      T.any (== '@') . T.takeWhile (`notElem` ("/?#" :: String)) . snd $ T.breakOnEnd "://" raw

    splitScheme url =
      case T.breakOn "://" url of
        (s, r) | not (T.null r), T.toLower s `elem` ["http", "https"] ->
          Right (T.toLower s, T.drop 3 r)
        _ -> Left (baseUrlError "it must be an absolute http:// or https:// URL.")

    validateAuthority authority = do
      (host, portPart) <- case T.uncons authority of
        Just ('[', v6) -> case T.breakOn "]" v6 of
          (addr, close)
            | not (T.null close), not (T.null addr)
            , T.all (\c -> isHexDigit c || c `elem` (":." :: String)) addr ->
                Right (addr, T.drop 1 close)
          _ -> Left (baseUrlError "the IPv6 host is malformed.")
        _ -> do
          let (h, p) = T.break (== ':') authority
          when' (T.any (not . isHostChar) h) "the host contains invalid characters."
          Right (h, p)
      when' (T.null host) "the base URL has no host."
      case T.uncons portPart of
        Nothing -> Right ()
        Just (':', port)
          | not (T.null port), T.all isDigit port
          , Just n <- readMaybe (T.unpack port) :: Maybe Int
          , n >= 1, n <= 65535 -> Right ()
        _ -> Left (baseUrlError "the port is malformed.")

    isHostChar c = isAscii c && (isAlphaNum c || c `elem` ("-._~" :: String))

    validatePath path = go (T.unpack path)
      where
        go [] = Right ()
        go ('%' : a : b : cs) | isHexDigit a && isHexDigit b = go cs
        go ('%' : _) = Left (baseUrlError "the path contains a malformed percent escape.")
        go (c : cs)
          | isAscii c && (isAlphaNum c || c `elem` ("/-._~!$&'()*+,;=:@" :: String)) = go cs
          | otherwise = Left (baseUrlError "the path contains characters that must be percent-encoded.")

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
  , miEfforts :: ![EffortLevel]
  } deriving (Show, Eq)

fetchHttpModels :: Manager -> InferenceConnection -> IO (Either Text (Maybe [ModelInfo]))
fetchHttpModels manager conn = case T.stripSuffix "/chat/completions" (icEndpoint conn) of
  Just base | icInterface conn `elem` [InterfaceOpenRouter, InterfaceOpenAICompatible] -> do
    result <- trySync (requestModels manager conn (base <> "/models"))
    pure $ case result of
      Right (status, _) | status == 401 || status == 403 ->
        Left "The provider rejected the model catalog credentials."
      Right (_, body) -> Right (body >>= parseCatalog)
      Left _ -> Right Nothing
  _ -> pure (Right Nothing)
  where
    parseCatalog bytes = do
      value <- Aeson.decode bytes
      AesonTypes.parseMaybe (withObject "model catalog" (\o -> mapMaybe (AesonTypes.parseMaybe parseModel) <$> o .: "data")) value
    parseModel = withObject "model" $ \o -> do
      model <- o .: "id"
      guard (not (T.null model) && T.length model <= 200 && not (T.any invalidIdChar model))
      guard (redact model == model)
      let label = sanitizeLabel . redact <$> optional o "name"
          ctx = optional o "context_length"
          params = fromMaybe [] (optional o "supported_parameters" :: Maybe [Text])
          efforts = case optional o "supported_reasoning_efforts" of
            Just values -> [level | Right level <- map parseEffortLevel values]
            Nothing | any (`elem` params) ["reasoning", "reasoning_effort"] ->
              [EffortLow, EffortMedium, EffortHigh]
            Nothing -> []
      pure (ModelInfo model label ctx efforts)
    optional obj key = joinMaybe (AesonTypes.parseMaybe (.:? key) obj)
    joinMaybe = fromMaybe Nothing
    invalidIdChar ch = isSpace ch || isControl ch || generalCategory ch == Format
    sanitizeLabel = T.take 200 . T.filter (\ch -> not (isControl ch || generalCategory ch `elem` [Format, LineSeparator, ParagraphSeparator]))
    redact value = case icApiKey conn of
      Just key | not (T.null key) -> T.replace key "[REDACTED]" value
      _ -> value

requestModels :: Manager -> InferenceConnection -> Text -> IO (Int, Maybe LBS.ByteString)
requestModels mgr conn endpoint = do
  req0 <- parseRequest (T.unpack endpoint)
  let req = req0
        { requestHeaders = [("User-Agent", userAgent), ("Accept", "application/json")]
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
parseCompletion iface body =
  case Aeson.decode body :: Maybe Value of
    Just (Aeson.Object o)
      | Just errMsg <- errorPayloadMessage o ->
          Left (apiErrorPrefix iface <> ": " <> errMsg)
    _ -> case Aeson.eitherDecode body of
      Right (CompletionEnvelope (ChoiceWire msg refusal finish : _) mUsage) ->
        let resp = msg { respUsage = mUsage }
        in case iface of
             InterfaceOpenRouter -> Right resp
             _ -> usableCompletion resp refusal finish
      Right (CompletionEnvelope [] _) ->
        Left (interfaceLabel iface <> " returned empty choices array.")
      Left envelopeErr -> case iface of
        InterfaceOpenRouter
          | Right directMsg <- Aeson.eitherDecode body
          , isNonEmptyResponse directMsg -> Right directMsg
        _ -> Left (interfaceLabel iface <> " response JSON parse failure: " <> T.pack envelopeErr)
  where
    isNonEmptyResponse (AssistantResponse mContent calls mUsage) =
      hasText mContent || not (null calls) || isJust mUsage

    hasText = maybe False (not . T.null . T.strip)

    usableCompletion resp refusal finish
      | hasText (respContent resp) || not (null (respToolCalls resp)) = Right resp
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
apiErrorPrefix InterfaceAntigravity      = "Antigravity error"
apiErrorPrefix InterfaceXAI              = "Grok Build error"

-- | The useful message in an error envelope, if the body is one.
errorPayloadMessage :: Aeson.Object -> Maybe Text
errorPayloadMessage o =
  case AesonTypes.parseMaybe (.: "error") o of
    Just (Aeson.String msg) -> Just msg
    Just (Aeson.Object errObj) ->
      let mMsg = AesonTypes.parseMaybe (.: "message") errObj
          mDetail = AesonTypes.parseMaybe (.: "detail") errObj
          mRaw = fmap innerErrorText $
            AesonTypes.parseMaybe (\obj -> obj .: "metadata" >>= (.: "raw")) errObj
          mCode = fmap (\c -> "Error code " <> T.pack (show (c :: Int)))
            (AesonTypes.parseMaybe (.: "code") errObj)
      in case (mMsg, mRaw) of
           (Just msg, Just inner)
             | not (T.null inner) && inner /= msg -> Just (msg <> ": " <> inner)
           (Just msg, _) -> Just msg
           (Nothing, Just inner) | not (T.null inner) -> Just inner
           _ -> mDetail <|> mCode <|> Just (TE.decodeUtf8 (LBS.toStrict (Aeson.encode errObj)))
    _ -> AesonTypes.parseMaybe (.: "message") o
  where
    innerErrorText raw =
      case Aeson.decode (LBS.fromStrict (TE.encodeUtf8 raw)) :: Maybe Value of
        Just (Aeson.Object innerObj) ->
          case AesonTypes.parseMaybe nestedErrorMessage innerObj of
            Just nested | not (T.null nested) -> nested
            _ -> raw
        _ -> raw

    nestedErrorMessage obj =
      (do
          err <- obj .: "error"
          case err of
            Aeson.String m -> pure m
            Aeson.Object e -> e .: "message"
            _ -> fail "no nested error message")
      <|> obj .: "message"

--------------------------------------------------------------------------------
-- Transport
--------------------------------------------------------------------------------

-- | The HTTP manager shared by every inference request. http-client would
-- otherwise resend a request whose reused connection fails.
newInferenceManager :: IO Manager
newInferenceManager =
  newManager tlsManagerSettings { managerRetryableException = const False }

newInferenceManagerFor :: InferenceConnection -> IO Manager
newInferenceManagerFor conn
  | "http://" `T.isPrefixOf` T.toLower (icEndpoint conn) =
      newManager defaultManagerSettings { managerRetryableException = const False }
  | otherwise = newInferenceManager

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
sendInferenceRequest onRetry maxTokens mgr InferenceConnection{..} chatReq = do
  initReq <- parseRequest (T.unpack icEndpoint)
  let req = initReq
        { method = "POST"
        , requestHeaders = authHeader ++ (hContentType, "application/json") : attributionHeaders
        , requestBody = RequestBodyLBS (Aeson.encode (encodeChatRequestWithMaxTokens icInterface maxTokens chatReq))
        , redirectCount = 0
        , checkResponse = \_ _ -> pure ()
        }
  res <- try $ withInferenceResponse onRetry Nothing req mgr $ \response -> do
    body <- LBS.fromChunks <$> brConsume (responseBody response)
    pure response {responseBody = body}
  case res of
    Left ex
      | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
      | otherwise -> pure (Left (safe (requestFailure ex), Nothing))
    Right response -> pure (first (\err -> (safe err, responseUsage response)) (classify response))
  where
    authHeader = [ (hAuthorization, "Bearer " <> TE.encodeUtf8 k) | Just k <- [icApiKey] ]
    attributionHeaders = case icInterface of
      InterfaceOpenRouter ->
        [ ("HTTP-Referer", "https://github.com/jonbaldie/agent")
        , ("X-Title", "Haskell Agentic Coding Harness")
        ]
      _ -> []

    safe = sanitizeWith icApiKey
    label = interfaceLabel icInterface

    responseUsage response
      | code >= 200 && code < 300 =
          Aeson.decode (responseBody response) >>= AesonTypes.parseMaybe parseResponseUsage >>= id
      | otherwise = Nothing
      where code = statusCode (responseStatus response)

    classify response
      | code >= 200 && code < 300 = parseCompletion icInterface body
      | code >= 300 && code < 400 =
          Left (statusPrefix <> ": redirect refused; inference requests are never redirected. Check the base URL.")
      | otherwise = Left (statusPrefix <> ": " <> errorDetail)
      where
        status = responseStatus response
        code = statusCode status
        body = responseBody response
        statusPrefix = apiErrorPrefix icInterface <> " (HTTP " <> T.pack (show code) <> ")"
        errorDetail = case Aeson.decode body of
          Just (Aeson.Object o) | Just msg <- errorPayloadMessage o -> msg
          _ | LBS.null body -> decodeLenient (LBS.fromStrict (statusMessage status))
            | otherwise -> diagnosticExcerpt icApiKey (decodeLenient body)

    requestFailure :: SomeException -> Text
    requestFailure ex = label <> " request failed: " <> case fromException ex of
      Just (HttpExceptionRequest _ content) -> case content of
        ConnectionFailure inner -> "could not connect to " <> icEndpoint <> " (" <> T.pack (displayException inner) <> ")"
        ConnectionTimeout -> "timed out connecting to " <> icEndpoint
        ResponseTimeout -> "timed out waiting for a response from " <> icEndpoint
        TooManyRedirects _ -> "redirect refused; inference requests are never redirected. Check the base URL."
        other -> T.pack (takeWhile (/= ' ') (show other)) <> " while contacting " <> icEndpoint
      Just (InvalidUrlException _ reason) -> "invalid URL (" <> T.pack reason <> ")"
      Nothing -> T.pack (displayException (toException ex))

-- | Longest transport-generated diagnostic.
maxDiagnosticLength :: Int
maxDiagnosticLength = 2048

-- | Make text from the network safe to show and store: redact the key first
-- (so truncation cannot leave a fragment of it), then neutralise terminal
-- control characters, then bound the length.
diagnosticExcerpt :: Maybe Text -> Text -> Text
diagnosticExcerpt = sanitizeWith

sanitizeWith :: Maybe Text -> Text -> Text
sanitizeWith mKey = bound . T.map neutralise . redact
  where
    redact t = case mKey of
      Just k | not (T.null k) -> T.replace k "[REDACTED]" t
      _ -> t
    neutralise c = if isControl c then ' ' else c
    marker = " …[truncated]"
    bound t
      | T.length t <= maxDiagnosticLength = t
      | otherwise = T.take (maxDiagnosticLength - T.length marker) t <> marker

decodeLenient :: LBS.ByteString -> Text
decodeLenient = TE.decodeUtf8With TEE.lenientDecode . LBS.toStrict
