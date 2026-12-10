{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.Antigravity.Protocol
  ( JsonRpcId(..)
  , AcpError(..)
  , classifyRpcError
  , classifyStderrError
  , renderAcpError
  , renderAcpErrorFor
  , AcpInitResult(..)
  , AcpModelInfo(..)
  , AcpSessionResult(..)
  , AcpPromptUsage(..)
  , AcpPromptResult(..)
  , AcpToolStatus(..)
  , AcpToolCallData(..)
  , AcpSessionUpdate(..)
  , AcpPermissionOption(..)
  , AcpPermissionRequest(..)
  , AcpPermissionOutcome(..)
  , AcpIncoming(..)
  , encodeInitialize
  , encodeCachedTokenAuth
  , encodeSessionNew
  , encodeSessionLoad
  , encodeSessionClose
  , encodeSessionSetModel
  , encodeSessionPrompt
  , encodeSessionCancel
  , encodePermissionSelected
  , encodePermissionCancelled
  , parseAcpMessage
  , parseAcpMessageFor
  , parseInitializeResult
  , parseInitializeResultFor
  , parseCachedTokenAuthResult
  , parseSessionResult
  , parseSessionLoadResult
  , parsePromptResult
  , selectPermissionOption
  , promptUsageToTokenUsage
  , acpToolDisplayName
  , acpToolArgsText
  , acpToolOutputText
  ) where

import Hach.Types (ExternalAgent(..), TokenUsage(..), validModelId)
import Control.Applicative ((<|>))
import Data.Aeson
  ( FromJSON(..), ToJSON(..), Value, object, withObject, (.:), (.:?), (.!=), (.=)
  )
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser, parseEither, parseMaybe)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Foldable as Foldable
import Data.Int (Int64)
import Data.List (find)
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Version (showVersion)
import qualified Paths_hach as Paths
import System.Exit (ExitCode(..))

data JsonRpcId
  = RpcInt !Int64
  | RpcText !Text
  deriving (Show, Eq, Ord)

instance ToJSON JsonRpcId where
  toJSON (RpcInt n)  = toJSON n
  toJSON (RpcText t) = toJSON t

instance FromJSON JsonRpcId where
  parseJSON = \case
    v@(Aeson.Number _) -> RpcInt <$> parseJSON v
    Aeson.String t     -> pure (RpcText t)
    _                  -> fail "Expected JSON-RPC id to be integer or string"

data AcpError
  = AcpBinaryMissing !FilePath
  | AcpSetupError !Text
  | AcpProcessExited !(Maybe ExitCode) !Text
  | AcpProtocolError !Text
  | AcpRpcError !Int !Text !(Maybe Value)
  | AcpAuthError !Text
  | AcpQuotaError !Text
  | AcpModelUnavailable !Text
  deriving (Show, Eq)

formatRpcErrorDetail :: Text -> Maybe Value -> Text
formatRpcErrorDetail msg mData = case mData of
  Just v | v /= Aeson.Null ->
    let extra = T.strip (valueText v)
    in if T.null extra || extra == T.strip msg
         then msg
         else msg <> " (" <> extra <> ")"
  _ -> msg

classifyRpcError :: Int -> Text -> Maybe Value -> AcpError
classifyRpcError code msg mData
  | matchesAny quotaPhrases = AcpQuotaError detail
  | matchesAny modelPhrases || (code == -32602 && "model" `T.isInfixOf` lower) =
      AcpModelUnavailable detail
  | code == -32000 || matchesAny authPhrases = AcpAuthError detail
  | otherwise = AcpRpcError code msg mData
  where
    detail = formatRpcErrorDetail msg mData
    lower = T.toLower detail
    matchesAny = any (`T.isInfixOf` lower)

classifyStderrError :: Text -> Maybe AcpError
classifyStderrError raw
  | T.null trimmed = Nothing
  | matchesAny quotaPhrases = Just (AcpQuotaError trimmed)
  | matchesAny authPhrases = Just (AcpAuthError trimmed)
  | matchesAny modelPhrases = Just (AcpModelUnavailable trimmed)
  | otherwise = Nothing
  where
    trimmed = T.strip raw
    lower = T.toLower trimmed
    matchesAny = any (`T.isInfixOf` lower)

quotaPhrases, authPhrases, modelPhrases :: [Text]
quotaPhrases =
  [ "quota"
  , "rate limit"
  , "rate_limit"
  , "ratelimit"
  , "resource_exhausted"
  , "resource exhausted"
  , "too many requests"
  , "429"
  , "usage limit"
  , "plan limit"
  , "capacity exhausted"
  ]

authPhrases =
  [ "authentication"
  , "auth_required"
  , "auth required"
  , "unauthenticated"
  , "unauthorized"
  , "unauthorised"
  , "not logged in"
  , "login required"
  , "please log in"
  , "please sign in"
  , "invalid credentials"
  , "credentials"
  , "oauth"
  , "agy acp --login"
  , "401"
  ]

modelPhrases =
  [ "unknown model"
  , "model not found"
  , "model_not_found"
  , "model unavailable"
  , "model is not available"
  , "no such model"
  , "unsupported model"
  , "invalid model"
  ]

renderAcpError :: AcpError -> Text
renderAcpError = \case
  AcpSetupError detail -> detail
  AcpBinaryMissing path ->
    "Antigravity CLI binary not found (`" <> T.pack path
      <> "`). Install `agy` or set HACH_AGY_BIN, then run `hach auth login antigravity`."
  AcpProcessExited mCode stderrTxt ->
    "Antigravity (agy) process " <> formatExitStatus mCode <> formatDetailSuffix stderrTxt <> "."
  AcpProtocolError detail ->
    "Antigravity ACP protocol error: " <> detail
  AcpRpcError code msg mData ->
    "Antigravity ACP error (" <> T.pack (show code) <> "): " <> msg <> formatRpcErrorData mData
  AcpAuthError detail ->
    "Antigravity authentication required" <> formatDetailSuffix detail
      <> ". Run `hach auth login antigravity` or `agy acp --login`. Hach will not fall back to another provider or a billed API key."
  AcpQuotaError detail ->
    "Antigravity Google AI subscription quota or rate limit reached" <> formatDetailSuffix detail
      <> ". Hach will not fall back to a billed API key."
  AcpModelUnavailable detail ->
    "Antigravity model unavailable" <> formatDetailSuffix detail
      <> ". Run `hach auth models antigravity` to list available models."

formatExitStatus :: Maybe ExitCode -> Text
formatExitStatus Nothing = "terminated"
formatExitStatus (Just ExitSuccess) = "exited (status 0)"
formatExitStatus (Just (ExitFailure c)) = "exited with code " <> T.pack (show c)

formatRpcErrorData :: Maybe Value -> Text
formatRpcErrorData (Just v) | v /= Aeson.Null = " (" <> valueText v <> ")"
formatRpcErrorData _ = ""

formatDetailSuffix :: Text -> Text
formatDetailSuffix t =
  let s = T.dropWhileEnd (== '.') (T.strip t)
  in if T.null s then "" else ": " <> s

renderAcpErrorFor :: ExternalAgent -> AcpError -> Text
renderAcpErrorFor AntigravityAgent = renderAcpError
renderAcpErrorFor GrokAgent = \case
  AcpSetupError detail -> detail
  AcpBinaryMissing _ -> "Grok CLI binary not found. Install `grok` on PATH."
  AcpAuthError _ -> "Grok cached OAuth authentication required. Run `hach auth login xai`."
  AcpQuotaError _ -> "Grok subscription quota or rate limit reached."
  AcpModelUnavailable _ -> "Grok model unavailable. Run `hach auth models xai` to list available models."
  AcpProtocolError _ -> "Grok returned an invalid ACP message."
  AcpRpcError _ _ _ -> "Grok rejected the ACP request."
  AcpProcessExited _ _ -> "The Grok ACP process exited."

data AcpInitResult = AcpInitResult
  { airProtocolVersion :: !Int
  , airLoadSession     :: !Bool
  , airAgentName       :: !(Maybe Text)
  , airAgentVersion    :: !(Maybe Text)
  , airAuthMethods     :: ![Text]
  } deriving (Show, Eq)

data AcpModelInfo = AcpModelInfo
  { amiModelId :: !Text
  , amiName    :: !(Maybe Text)
  } deriving (Show, Eq)

data AcpSessionResult = AcpSessionResult
  { asrSessionId       :: !Text
  , asrAvailableModels :: ![AcpModelInfo]
  , asrCurrentModelId  :: !(Maybe Text)
  } deriving (Show, Eq)

data AcpPromptUsage = AcpPromptUsage
  { apuInputTokens       :: !Int
  , apuOutputTokens      :: !Int
  , apuCachedReadTokens  :: !Int
  , apuCachedWriteTokens :: !Int
  , apuThoughtTokens     :: !Int
  , apuTotalTokens       :: !Int
  } deriving (Show, Eq)

data AcpPromptResult = AcpPromptResult
  { aprStopReason :: !Text
  , aprUsage      :: !(Maybe AcpPromptUsage)
  } deriving (Show, Eq)

data AcpToolStatus
  = AcpToolPending
  | AcpToolInProgress
  | AcpToolCompleted
  | AcpToolFailed
  | AcpToolCancelled
  | AcpToolUnknownStatus !Text
  deriving (Show, Eq)

data AcpToolCallData = AcpToolCallData
  { atcToolCallId  :: !Text
  , atcName        :: !(Maybe Text)
  , atcTitle       :: !(Maybe Text)
  , atcKind        :: !(Maybe Text)
  , atcStatus      :: !(Maybe AcpToolStatus)
  , atcRawInput    :: !(Maybe Value)
  , atcRawOutput   :: !(Maybe Value)
  , atcContentText :: !(Maybe Text)
  } deriving (Show, Eq)

data AcpSessionUpdate
  = AcpAgentMessageChunk !Text
  | AcpAgentThoughtChunk !Text
  | AcpToolCall !AcpToolCallData
  | AcpToolCallUpdate !AcpToolCallData
  | AcpUsageUpdate !Int !(Maybe Int)
  | AcpOtherUpdate !Text !Value
  deriving (Show, Eq)

data AcpPermissionOption = AcpPermissionOption
  { apoOptionId :: !Text
  , apoName     :: !Text
  , apoKind     :: !Text
  } deriving (Show, Eq)

data AcpPermissionRequest = AcpPermissionRequest
  { aprSessionId :: !Text
  , aprToolCall  :: !AcpToolCallData
  , aprOptions   :: ![AcpPermissionOption]
  } deriving (Show, Eq)

data AcpPermissionOutcome
  = AcpOutcomeSelected !Text
  | AcpOutcomeCancelled
  deriving (Show, Eq)

data AcpIncoming
  = AcpIncomingResponse !JsonRpcId !(Either (Int, Text, Maybe Value) Value)
  | AcpIncomingUpdate !Text !AcpSessionUpdate
  | AcpIncomingPermission !JsonRpcId !AcpPermissionRequest
  | AcpIncomingOtherNotification !Text !Value
  deriving (Show, Eq)

encodeInitialize :: JsonRpcId -> Value
encodeInitialize rid = rpcRequest rid "initialize" $ object
  [ "protocolVersion" .= (1 :: Int)
  , "clientCapabilities" .= object []
  , "clientInfo" .= object
      [ "name" .= ("hach" :: Text)
      , "version" .= T.pack (showVersion Paths.version)
      ]
  ]

encodeCachedTokenAuth :: JsonRpcId -> Value
encodeCachedTokenAuth rid = rpcRequest rid "authenticate" $ object
  [ "methodId" .= ("cached_token" :: Text)
  , "_meta" .= object ["headless" .= True]
  ]

encodeSessionNew :: JsonRpcId -> FilePath -> Value
encodeSessionNew rid cwd = rpcRequest rid "session/new" $ object
  [ "cwd" .= T.pack cwd
  , "mcpServers" .= ([] :: [Value])
  ]

encodeSessionLoad :: JsonRpcId -> Text -> FilePath -> Value
encodeSessionLoad rid sessionId cwd = rpcRequest rid "session/load" $ object
  [ "sessionId" .= sessionId
  , "cwd" .= T.pack cwd
  , "mcpServers" .= ([] :: [Value])
  ]

encodeSessionClose :: JsonRpcId -> Text -> Value
encodeSessionClose rid sessionId = rpcRequest rid "session/close" $ object
  [ "sessionId" .= sessionId
  ]

encodeSessionSetModel :: JsonRpcId -> Text -> Text -> Value
encodeSessionSetModel rid sessionId modelId = rpcRequest rid "session/set_model" $ object
  [ "sessionId" .= sessionId
  , "modelId" .= modelId
  ]

encodeSessionPrompt :: JsonRpcId -> Text -> Text -> Value
encodeSessionPrompt rid sessionId promptText = rpcRequest rid "session/prompt" $ object
  [ "sessionId" .= sessionId
  , "prompt" .= [object ["type" .= ("text" :: Text), "text" .= promptText]]
  ]

encodeSessionCancel :: Text -> Value
encodeSessionCancel sessionId = object
  [ "jsonrpc" .= ("2.0" :: Text)
  , "method" .= ("session/cancel" :: Text)
  , "params" .= object ["sessionId" .= sessionId]
  ]

encodePermissionSelected :: JsonRpcId -> Text -> Value
encodePermissionSelected rid optionId = object
  [ "jsonrpc" .= ("2.0" :: Text)
  , "id" .= rid
  , "result" .= object
      [ "outcome" .= object
          [ "outcome" .= ("selected" :: Text)
          , "optionId" .= optionId
          ]
      ]
  ]

encodePermissionCancelled :: JsonRpcId -> Value
encodePermissionCancelled rid = object
  [ "jsonrpc" .= ("2.0" :: Text)
  , "id" .= rid
  , "result" .= object
      [ "outcome" .= object
          [ "outcome" .= ("cancelled" :: Text)
          ]
      ]
  ]

rpcRequest :: JsonRpcId -> Text -> Value -> Value
rpcRequest rid method params = object
  [ "jsonrpc" .= ("2.0" :: Text)
  , "id" .= rid
  , "method" .= method
  , "params" .= params
  ]

parseAcpMessage :: BS.ByteString -> Either Text AcpIncoming
parseAcpMessage = parseAcpMessageFor AntigravityAgent

parseAcpMessageFor :: ExternalAgent -> BS.ByteString -> Either Text AcpIncoming
parseAcpMessageFor agent raw = do
  val <- either (Left . ("Invalid ACP JSON: " <>) . T.pack) Right (Aeson.eitherDecodeStrict raw)
  either (Left . ("Invalid ACP JSON-RPC message: " <>) . T.pack) Right (parseEither (parseIncoming agent) val)

parseIncoming :: ExternalAgent -> Value -> Parser AcpIncoming
parseIncoming agent = withObject "AcpIncoming" $ \o -> do
  validateJsonRpcVersion agent o
  mMethod <- o .:? "method" :: Parser (Maybe Text)
  mId <- parseOptionalRpcId o
  case (mMethod, mId) of
    (Nothing, Just rid) -> parseRpcResponse agent rid o
    (Just method, Just rid) -> parseServerRequest method rid o
    (Just method, Nothing) -> parseServerNotification method o
    (Nothing, Nothing) -> fail "JSON-RPC message missing both method and id"

validateJsonRpcVersion :: ExternalAgent -> Aeson.Object -> Parser ()
validateJsonRpcVersion GrokAgent o
  | KM.lookup "jsonrpc" o /= Just (Aeson.String "2.0") =
      fail "Expected JSON-RPC version 2.0."
validateJsonRpcVersion _ _ = pure ()

parseOptionalRpcId :: Aeson.Object -> Parser (Maybe JsonRpcId)
parseOptionalRpcId o = case KM.lookup "id" o of
  Nothing -> pure Nothing
  Just Aeson.Null -> pure Nothing
  Just v -> Just <$> parseJSON v

parseRpcResponse :: ExternalAgent -> JsonRpcId -> Aeson.Object -> Parser AcpIncoming
parseRpcResponse agent rid o
  | agent == GrokAgent && KM.member "error" o && KM.member "result" o =
      fail "JSON-RPC response includes both result and error."
  | Just errVal <- KM.lookup "error" o
  , errVal /= Aeson.Null =
      AcpIncomingResponse rid . Left <$> parseRpcErrorTuple errVal
  | Just resVal <- KM.lookup "result" o =
      pure (AcpIncomingResponse rid (Right resVal))
  | otherwise =
      fail "JSON-RPC response missing result and error"

parseRpcErrorTuple :: Value -> Parser (Int, Text, Maybe Value)
parseRpcErrorTuple =
  withObject "JsonRpcError" (\e -> (,,) <$> e .: "code" <*> e .: "message" <*> e .:? "data")

parseServerRequest :: Text -> JsonRpcId -> Aeson.Object -> Parser AcpIncoming
parseServerRequest "session/request_permission" rid o =
  AcpIncomingPermission rid <$> (o .: "params" >>= parsePermissionRequest)
parseServerRequest method _ _ =
  fail ("Unsupported ACP server request: " <> T.unpack method)

parseServerNotification :: Text -> Aeson.Object -> Parser AcpIncoming
parseServerNotification "session/update" o =
  o .: "params" >>= parseSessionUpdateParams
parseServerNotification method o =
  AcpIncomingOtherNotification method . fromMaybe Aeson.Null <$> o .:? "params"

parseSessionUpdateParams :: Value -> Parser AcpIncoming
parseSessionUpdateParams = withObject "SessionUpdateParams" $ \p ->
  AcpIncomingUpdate <$> p .: "sessionId" <*> (p .: "update" >>= parseSessionUpdate)

parsePermissionRequest :: Value -> Parser AcpPermissionRequest
parsePermissionRequest = withObject "AcpPermissionRequest" $ \o -> do
  sid <- o .: "sessionId"
  tc <- o .: "toolCall" >>= parseToolCallDataValue
  opts <- o .:? "options" .!= [] >>= mapM parsePermissionOption
  pure (AcpPermissionRequest sid tc opts)

parsePermissionOption :: Value -> Parser AcpPermissionOption
parsePermissionOption = withObject "AcpPermissionOption" $ \o ->
  AcpPermissionOption
    <$> o .: "optionId"
    <*> o .:? "name" .!= ""
    <*> o .:? "kind" .!= ""

parseSessionUpdate :: Value -> Parser AcpSessionUpdate
parseSessionUpdate = withObject "AcpSessionUpdate" $ \o -> do
  kind <- o .: "sessionUpdate"
  case (kind :: Text) of
    "agent_message_chunk" ->
      AcpAgentMessageChunk . maybe "" extractContentText <$> o .:? "content"
    "agent_thought_chunk" ->
      AcpAgentThoughtChunk . maybe "" extractContentText <$> o .:? "content"
    "tool_call" ->
      AcpToolCall <$> parseToolCallDataObj o
    "tool_call_update" ->
      AcpToolCallUpdate <$> parseToolCallDataObj o
    "usage_update" ->
      AcpUsageUpdate <$> o .:? "used" .!= 0 <*> o .:? "size"
    other ->
      pure (AcpOtherUpdate other (Aeson.Object o))

parseToolCallDataValue :: Value -> Parser AcpToolCallData
parseToolCallDataValue = withObject "AcpToolCallData" parseToolCallDataObj

parseToolCallDataObj :: Aeson.Object -> Parser AcpToolCallData
parseToolCallDataObj o = do
  tcId <- o .: "toolCallId"
  tcName <- o .:? "name"
  tcTitle <- o .:? "title"
  tcKind <- o .:? "kind"
  tcStatus <- fmap parseToolStatus <$> o .:? "status"
  tcInput <- (<|>) <$> o .:? "rawInput" <*> o .:? "args"
  tcOutput <- o .:? "rawOutput"
  tcContent <- (>>= extractMaybeContentText) <$> o .:? "content"
  pure AcpToolCallData
    { atcToolCallId  = tcId
    , atcName        = tcName
    , atcTitle       = tcTitle
    , atcKind        = tcKind
    , atcStatus      = tcStatus
    , atcRawInput    = tcInput
    , atcRawOutput   = tcOutput
    , atcContentText = tcContent
    }

parseToolStatus :: Text -> AcpToolStatus
parseToolStatus = \case
  "pending"     -> AcpToolPending
  "in_progress" -> AcpToolInProgress
  "completed"   -> AcpToolCompleted
  "failed"      -> AcpToolFailed
  "cancelled"   -> AcpToolCancelled
  other         -> AcpToolUnknownStatus other

parseInitializeResult :: Value -> Either Text AcpInitResult
parseInitializeResult = parseInitializeResultFor AntigravityAgent

parseInitializeResultFor :: ExternalAgent -> Value -> Either Text AcpInitResult
parseInitializeResultFor agent =
  either (Left . ("Invalid ACP initialize result: " <>) . T.pack) Right . parseEither parser
  where
    parser = withObject "AcpInitResult" $ \o -> do
      proto <- o .: "protocolVersion"
      caps <- o .:? "agentCapabilities"
      loadSess <- case caps of
        Just (Aeson.Object c) ->
          fromMaybe False <$> ((<|>) <$> c .:? "loadSession" <*> c .:? "load_session")
        _ -> pure False
      info <- o .:? "agentInfo"
      (agentName, agentVer) <- case info of
        Just (Aeson.Object i) -> (,) <$> i .:? "name" <*> i .:? "version"
        _ -> pure (Nothing, Nothing)
      authVals <- o .:? "authMethods" .!= []
      authIds <- catMaybes <$> mapM (withObject "AuthMethod" protocolMethodId) authVals
      pure (AcpInitResult proto loadSess agentName agentVer authIds)
    protocolMethodId method = do
      methodId <- method .: "id"
      case agent of
        AntigravityAgent -> pure (Just methodId)
        GrokAgent -> do
          kind <- method .:? "type" .!= ("agent" :: Text)
          pure (if kind == "agent" then Just methodId else Nothing)

parseCachedTokenAuthResult :: Value -> Either Text ()
parseCachedTokenAuthResult (Aeson.Object fields) = case KM.lookup "_meta" fields of
  Nothing -> Right ()
  Just Aeson.Null -> Right ()
  Just (Aeson.Object _) -> Right ()
  _ -> Left "Invalid ACP authenticate metadata."
parseCachedTokenAuthResult _ = Left "Invalid ACP authenticate result."

parseSessionResult :: Value -> Either Text AcpSessionResult
parseSessionResult = parseSessionWith Nothing

parseSessionLoadResult :: Text -> Value -> Either Text AcpSessionResult
parseSessionLoadResult fallbackSid = parseSessionWith (Just fallbackSid)

parseSessionWith :: Maybe Text -> Value -> Either Text AcpSessionResult
parseSessionWith fallbackSid =
  either (Left . ("Invalid ACP session result: " <>) . T.pack) Right . parseEither parser
  where
    parser = withObject "AcpSessionResult" $ \o -> do
      sid <- case fallbackSid of
        Nothing -> o .: "sessionId"
        Just s  -> fromMaybe s <$> o .:? "sessionId"
      mModels <- o .:? "models"
      (avail, curModel) <- case mModels of
        Just (Aeson.Object m) -> do
          rawAvail <- m .:? "availableModels" .!= []
          let models = filter (validModelId . amiModelId) (mapMaybe (parseMaybe parseModelInfo) rawAvail)
          cur <- m .:? "currentModelId"
          pure (models, cur)
        _ -> pure ([], Nothing)
      pure (AcpSessionResult sid avail curModel)
    parseModelInfo = withObject "AcpModelInfo" $ \m ->
      AcpModelInfo <$> m .: "modelId" <*> m .:? "name"

parsePromptResult :: Value -> Either Text AcpPromptResult
parsePromptResult =
  either (Left . ("Invalid ACP session/prompt result: " <>) . T.pack) Right . parseEither parser
  where
    parser = withObject "AcpPromptResult" $ \o -> do
      stopReason <- o .: "stopReason"
      mUsage <- o .:? "usage" >>= traverse parseUsage
      pure (AcpPromptResult stopReason mUsage)
    parseUsage = withObject "AcpPromptUsage" $ \u ->
      AcpPromptUsage
        <$> u .:? "inputTokens" .!= 0
        <*> u .:? "outputTokens" .!= 0
        <*> u .:? "cachedReadTokens" .!= 0
        <*> u .:? "cachedWriteTokens" .!= 0
        <*> u .:? "thoughtTokens" .!= 0
        <*> u .:? "totalTokens" .!= 0

selectPermissionOption :: Bool -> [AcpPermissionOption] -> Maybe Text
selectPermissionOption approve opts =
  fmap apoOptionId (firstMatch priorities)
  where
    priorities
      | approve   = [exact "allow_once", exact "allow_always", prefix "allow"]
      | otherwise = [exact "reject_once", exact "reject_always", prefixAny ["deny", "reject"]]
    firstMatch []     = Nothing
    firstMatch (p:ps) = find (p . T.toLower . apoKind) opts <|> firstMatch ps
    exact k v = v == k
    prefix p v = p `T.isPrefixOf` v
    prefixAny ps v = any (`T.isPrefixOf` v) ps

promptUsageToTokenUsage :: AcpPromptUsage -> TokenUsage
promptUsageToTokenUsage AcpPromptUsage{..} = TokenUsage
  { tuPromptTokens     = apuInputTokens + apuCachedReadTokens
  , tuCompletionTokens = apuOutputTokens
  , tuTotalTokens      = if apuTotalTokens > 0 then apuTotalTokens else apuInputTokens + apuCachedReadTokens + apuOutputTokens
  , tuCachedTokens     = apuCachedReadTokens
  , tuCost             = Nothing
  }

acpToolDisplayName :: AcpToolCallData -> Text
acpToolDisplayName AcpToolCallData{..} =
  fromMaybe "tool" (nonBlank atcName <|> nonBlank atcTitle <|> nonBlank atcKind)
  where
    nonBlank = (>>= \t -> let s = T.strip t in if T.null s then Nothing else Just s)

acpToolArgsText :: AcpToolCallData -> Text
acpToolArgsText AcpToolCallData{..} = case atcRawInput of
  Nothing              -> "{}"
  Just (Aeson.String t) -> t
  Just val             -> encodeCompact val

acpToolOutputText :: AcpToolCallData -> Text
acpToolOutputText AcpToolCallData{..} =
  fromMaybe rawFallback atcContentText
  where
    rawFallback = case atcRawOutput of
      Nothing               -> ""
      Just (Aeson.String t) -> t
      Just (Aeson.Object o) ->
        fromMaybe (encodeCompact (Aeson.Object o))
          (lookupText "output" o <|> lookupText "error" o <|> lookupText "message" o <|> lookupText "text" o)
      Just val -> encodeCompact val
    lookupText key obj = case KM.lookup (Key.fromText key) obj of
      Just (Aeson.String t) -> Just t
      _                     -> Nothing

extractMaybeContentText :: Value -> Maybe Text
extractMaybeContentText v =
  let txt = extractContentText v
  in if T.null txt then Nothing else Just txt

lookupStringField :: Key.Key -> KM.KeyMap Value -> Maybe Text
lookupStringField key obj = case KM.lookup key obj of
  Just (Aeson.String t) -> Just t
  _ -> Nothing

extractDiffPathText :: KM.KeyMap Value -> Maybe Text
extractDiffPathText o
  | lookupStringField "type" o == Just "diff" = ("Modified " <>) <$> lookupStringField "path" o
  | otherwise = Nothing

extractObjectContentText :: KM.KeyMap Value -> Text
extractObjectContentText o = fromMaybe "" $
  lookupStringField "text" o
    <|> (extractContentText <$> KM.lookup "content" o)
    <|> extractDiffPathText o

extractContentText :: Value -> Text
extractContentText = \case
  Aeson.String t -> t
  Aeson.Array arr -> T.concat (map extractContentText (Foldable.toList arr))
  Aeson.Object o -> extractObjectContentText o
  _ -> ""

valueText :: Value -> Text
valueText (Aeson.String t) = t
valueText val = encodeCompact val

encodeCompact :: Value -> Text
encodeCompact = TE.decodeUtf8 . LBS.toStrict . Aeson.encode
