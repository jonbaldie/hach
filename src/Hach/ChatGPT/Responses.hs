module Hach.ChatGPT.Responses
  ( sendChatGPTResponses
  , sendChatGPTResponsesWithReplay
  , sendChatGPTResponsesWithRetry
  , sendChatGPTResponsesWithMaxTokens
  , ResponsesReplay
  , chatGPTResponsesEndpoint
  , ResponsesResult
  , encodeResponsesRequest
  , encodeResponsesRequestWithMaxTokens
  , readResponsesStream
  , responsesHttpError
  , responsesTransportError
  ) where

import Control.Applicative ((<|>))
import Control.Exception (fromException, throwIO, try)
import Control.Monad (unless)
import Data.Aeson
  ( Object, Value, decode, decodeStrict', object, withObject
  , (.:), (.:?), (.!=), (.=)
  )
import qualified Data.Aeson as Aeson
import Data.Aeson.Types (Parser, parseMaybe)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isAlphaNum, isAscii, isControl, toLower)
import Data.Foldable (asum)
import Data.List (stripPrefix)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Hach.ChatGPT.Auth (chatGPTToken)
import Hach.Inference.Retry (withInferenceResponseCounting)
import Hach.Types
  ( AssistantResponse(..), EffortLevel, Message(..), TokenUsage(..)
  , ToolCall(..), ToolDef(..), effortLevelName
  )
import Hach.WireTurn (providerMessage, wireTurns)
import Network.HTTP.Client
  ( BodyReader, HttpException(..), HttpExceptionContent(..)
  , Manager, Request(..), RequestBody(..), Response
  , parseRequest, responseBody, responseHeaders, responseStatus
  , responseTimeoutMicro
  )
import Network.HTTP.Types (hAccept, hAuthorization, hContentType, statusCode)
import Network.TLS (TLSException(HandshakeFailed), TLSError(Error_Misc))

-- | Keep reported usage even when a terminal event contains no usable reply.
type ResponsesResult = Either (Text, Maybe TokenUsage) AssistantResponse
type WireResult = Either (Text, Maybe TokenUsage) (AssistantResponse, [Value])

-- | Opaque output items and the exact Hach history they represent. Keep this
-- with its conversation and drop it when changing the account.
data ResponsesReplay = ResponsesReplay !Text ![Message] ![Value]

chatGPTResponsesEndpoint :: Text
chatGPTResponsesEndpoint = "https://api.openai.com/v1/responses"

sendChatGPTResponses
  :: Manager -> Text -> [Message] -> [ToolDef] -> Maybe Text -> Maybe EffortLevel
  -> IO ResponsesResult
sendChatGPTResponses manager model messages tools choice effort =
  fmap (fmap fst) (sendChatGPTResponsesWithReplay Nothing manager model messages tools choice effort)

-- | Preserve output items, including encrypted reasoning, across tool rounds.
-- A changed or trimmed history is encoded afresh from Hach's messages.
sendChatGPTResponsesWithReplay
  :: Maybe ResponsesReplay
  -> Manager -> Text -> [Message] -> [ToolDef] -> Maybe Text -> Maybe EffortLevel
  -> IO (Either (Text, Maybe TokenUsage) (AssistantResponse, ResponsesReplay))
sendChatGPTResponsesWithReplay = sendChatGPTResponsesWithRetry []

sendChatGPTResponsesWithRetry
  :: [IO Bool] -> Maybe ResponsesReplay
  -> Manager -> Text -> [Message] -> [ToolDef] -> Maybe Text -> Maybe EffortLevel
  -> IO (Either (Text, Maybe TokenUsage) (AssistantResponse, ResponsesReplay))
sendChatGPTResponsesWithRetry onRetry = sendResponsesRequest onRetry Nothing

sendChatGPTResponsesWithMaxTokens
  :: [IO Bool] -> Maybe Int
  -> Manager -> Text -> [Message] -> [ToolDef] -> Maybe Text -> Maybe EffortLevel
  -> IO ResponsesResult
sendChatGPTResponsesWithMaxTokens onRetry maxTokens manager model messages tools choice effort =
  fmap fst <$> sendResponsesRequest onRetry maxTokens Nothing manager model messages tools choice effort

sendResponsesRequest
  :: [IO Bool] -> Maybe Int -> Maybe ResponsesReplay
  -> Manager -> Text -> [Message] -> [ToolDef] -> Maybe Text -> Maybe EffortLevel
  -> IO (Either (Text, Maybe TokenUsage) (AssistantResponse, ResponsesReplay))
sendResponsesRequest onRetry maxTokens replay manager model messages tools choice effort = do
  credential <- chatGPTToken
  case credential of
    Left err -> pure (streamError (T.take 512 (T.map withoutControls err)))
    Right token
      | T.null token || not (T.all bearerCharacter token) ->
          pure (streamError "ChatGPT sign-in returned an invalid access token. Sign in again.")
      | otherwise -> do
          result <- try (send token)
          pure $ case result of
            Left err -> streamError (responsesTransportError 0 err)
            Right (Left (err, retries)) -> streamError (responsesTransportError retries err)
            Right (Right reply) -> finalize <$> reply
  where
    input = case replay of
      Just (ResponsesReplay priorModel priorMessages priorItems)
        | model == priorModel
        , Just suffix <- stripPrefix priorMessages messages -> priorItems ++ historyItems suffix
      _ -> historyItems messages

    finalize (reply, output) =
      let assistant = AssistantMsg (respContent reply) (respToolCalls reply)
          replay' = ResponsesReplay model (messages ++ [assistant]) (input ++ output)
      in (reply, replay')

    send token = do
      initial <- parseRequest (T.unpack chatGPTResponsesEndpoint)
      let request = initial
            { method = "POST"
            , requestHeaders =
                [ (hAuthorization, "Bearer " <> TE.encodeUtf8 token)
                , (hContentType, "application/json")
                , (hAccept, "text/event-stream")
                ]
            , requestBody = RequestBodyLBS
                (Aeson.encode (requestValue maxTokens model input tools choice effort))
            , redirectCount = 0
            , checkResponse = \_ _ -> pure ()
            , responseTimeout = responseTimeoutMicro requestDeadline
            }
      withInferenceResponseCounting onRetry (Just requestDeadline) request manager $
        readResponse (throwIO (HttpExceptionRequest request ConnectionClosed))

    withoutControls c = if isControl c then ' ' else c
    bearerCharacter c = isAscii c && (isAlphaNum c || c `elem` ("-._~+/=" :: String))

requestDeadline :: Int
requestDeadline = 180 * 1000000

toolNamespace :: Text
toolNamespace = "hach"

encodeResponsesRequest
  :: Text -> [Message] -> [ToolDef] -> Maybe Text -> Maybe EffortLevel -> Value
encodeResponsesRequest = encodeResponsesRequestWithMaxTokens Nothing

encodeResponsesRequestWithMaxTokens
  :: Maybe Int -> Text -> [Message] -> [ToolDef] -> Maybe Text -> Maybe EffortLevel -> Value
encodeResponsesRequestWithMaxTokens maxTokens model messages =
  requestValue maxTokens model (historyItems messages)

requestValue :: Maybe Int -> Text -> [Value] -> [ToolDef] -> Maybe Text -> Maybe EffortLevel -> Value
requestValue maxTokens model input tools choice effort = object $
  [ "model" .= model
  , "input" .= input
  , "store" .= False
  , "stream" .= True
  ] ++ toolFields
    ++ ["reasoning" .= object ["effort" .= effortLevelName level] | Just level <- [effort]]
    ++ ["max_output_tokens" .= n | Just n <- [maxTokens]]
  where
    toolFields
      | null tools = []
      | otherwise =
          [ "include" .= ["reasoning.encrypted_content" :: Text]
          , "tools" .= [object
              [ "type" .= ("namespace" :: Text)
              , "name" .= toolNamespace
              , "description" .= ("Tools executed by Hach." :: Text)
              , "tools" .= map functionDefinition tools
              ]]
          , "tool_choice" .= fromMaybe "auto" choice
          ]

    functionDefinition def = object
      [ "type" .= ("function" :: Text)
      , "name" .= toolName def
      , "description" .= toolDescription def
      , "parameters" .= toolParameters def
      , "strict" .= False
      ]

historyItems :: [Message] -> [Value]
historyItems = concatMap (toItems . providerMessage) . wireTurns
  where
    toItems (SystemMsg content) = [messageItem "developer" content]
    toItems (UserMsg content) = [messageItem "user" content]
    toItems (GoalGuidanceMsg content) = [messageItem "user" content]
    toItems (GoalNoticeMsg content) = [messageItem "user" content]
    toItems (AssistantMsg content calls) =
      [messageItem "assistant" t | Just t <- [content], not (T.null t)] ++ map functionCall calls
    toItems (ToolMsg cid _ output) = [object
      [ "type" .= ("function_call_output" :: Text)
      , "call_id" .= cid
      , "output" .= output
      ]]
    toItems (ToolOutcomeMsg _ cid _ output) = toItems (ToolMsg cid "" output)

    functionCall call = object
      [ "type" .= ("function_call" :: Text)
      , "call_id" .= callId call
      , "name" .= functionName call
      , "namespace" .= toolNamespace
      , "arguments" .= callArgsRaw call
      ]

messageItem :: Text -> Text -> Value
messageItem role content = object ["role" .= role, "content" .= content]

readResponse :: IO WireResult -> Response BodyReader -> IO WireResult
readResponse onEOF response
  | code >= 300 && code < 400 = pure (streamError (responsesHttpError code LBS.empty))
  | code < 200 || code >= 300 = do
      body <- readErrorBody (responseBody response)
      pure (streamError (responsesHttpError code body))
  | Just contentType <- lookup hContentType (responseHeaders response)
  , B8.map toLower (B8.strip (B8.takeWhile (/= ';') contentType)) /= "text/event-stream" =
      pure (streamError "ChatGPT did not return an event stream.")
  | otherwise = readWireStream onEOF (responseBody response)
  where
    code = statusCode (responseStatus response)

maxErrorBytes :: Int
maxErrorBytes = 16 * 1024

readErrorBody :: BodyReader -> IO LBS.ByteString
readErrorBody next = go maxErrorBytes []
  where
    go remaining chunks = do
      chunk <- next
      if BS.null chunk
        then pure (LBS.fromChunks (reverse chunks))
        else if BS.length chunk > remaining
          then pure LBS.empty
          else go (remaining - BS.length chunk) (chunk : chunks)

-- The stream has one authoritative reply. Deltas and output-item notifications
-- never release partial tool calls to Hach's dispatcher.
data StreamEvent
  = Nonterminal
  | Terminal !WireResult

data Frame = Frame
  { frameSize :: !Int
  , lineChunks :: ![BS.ByteString]
  , dataLines :: ![BS.ByteString]
  }

emptyFrame :: Frame
emptyFrame = Frame 0 [] []

maxFrameBytes :: Int
maxFrameBytes = 16 * 1024 * 1024

readResponsesStream :: BodyReader -> IO ResponsesResult
readResponsesStream = fmap (fmap fst) . readWireStream (pure interrupted)

readWireStream :: IO WireResult -> BodyReader -> IO WireResult
readWireStream onEOF next = readChunk False emptyFrame
  where
    readChunk afterCR frame = do
      chunk <- next
      if BS.null chunk
        then onEOF
        else consume afterCR frame chunk

    consume afterCR frame chunk
      | BS.null chunk = readChunk afterCR frame
      | afterCR && BS.head chunk == 10 = consume False frame (BS.tail chunk)
      | size > maxFrameBytes =
          pure (streamError "ChatGPT returned an event that exceeds the response size limit.")
      | BS.null rest = readChunk False (frame { frameSize = size, lineChunks = pieces })
      | BS.null line = case decodeFrame (dataLines frame) of
          Nonterminal -> continue emptyFrame
          Terminal result -> pure result
      | otherwise = continue (Frame size [] fields)
      where
        (part, rest) = BS.break (\byte -> byte == 10 || byte == 13) chunk
        continue nextFrame = consume (BS.head rest == 13) nextFrame (BS.tail rest)
        size = frameSize frame + BS.length part + if BS.null rest then 0 else 1
        pieces = part : lineChunks frame
        line = BS.concat (reverse pieces)
        fields = case BS.break (== 58) line of
          ("data", field) ->
            let value = BS.drop 1 field
            in fromMaybe value (BS.stripPrefix " " value) : dataLines frame
          _ -> dataLines frame

decodeFrame :: [BS.ByteString] -> StreamEvent
decodeFrame [] = Nonterminal
decodeFrame fields
  | BS.null payload = Nonterminal
  | payload == "[DONE]" = Terminal interrupted
  | Just value <- decodeStrict' payload
  , Just event <- parseMaybe parseEvent value = event
  | otherwise = Terminal (streamError "ChatGPT sent an invalid response event.")
  where
    payload = BS.intercalate "\n" (reverse fields)

interrupted :: Either (Text, Maybe TokenUsage) a
interrupted = streamError "ChatGPT's response stream ended before completion."

parseEvent :: Value -> Parser StreamEvent
parseEvent = withObject "Responses event" $ \event -> do
  kind <- event .: "type"
  case (kind :: Text) of
    "response.completed" -> Terminal . completedResponse <$> event .: "response"
    "response.failed" -> pure (Terminal (failedResponse event))
    "response.incomplete" -> do
      response <- event .: "response"
      let reason = parseMaybe (\details -> details .: "incomplete_details" >>= (.: "reason")) response
          detail = case (reason :: Maybe Text) of
            Just "max_output_tokens" -> "ChatGPT stopped at its output token limit."
            Just "content_filter" -> "ChatGPT stopped due to its content policy."
            _ -> "ChatGPT stopped before completing the response."
      pure (Terminal (Left (detail, responseUsage response)))
    "error" -> pure (Terminal (failedResponse event))
    _ -> pure Nonterminal

completedResponse :: Object -> WireResult
completedResponse response = case parseMaybe parseOutput response of
  Just (output, items)
    | any isRefusal items -> Left ("ChatGPT declined the request.", usage)
    | T.null content && null calls -> Left ("ChatGPT returned no assistant text or function calls.", usage)
    | otherwise -> Right (AssistantResponse replyText calls usage, output)
    where
      content = T.concat [t | AssistantText t <- items]
      replyText = if T.null content then Nothing else Just content
      calls = [c | FunctionCall c <- items]
  Nothing -> Left ("ChatGPT returned invalid response output.", usage)
  where
    usage = responseUsage response
    isRefusal Refusal = True
    isRefusal _ = False

data OutputItem
  = AssistantText !Text
  | FunctionCall !ToolCall
  | Refusal
  | OtherOutput

parseOutput :: Object -> Parser ([Value], [OutputItem])
parseOutput response = do
  status <- response .:? "status" .!= ("completed" :: Text)
  unless (status == "completed") (fail "response did not complete")
  output <- response .: "output"
  items <- concat <$> traverse parseOutputItem output
  pure (output, items)

parseOutputItem :: Value -> Parser [OutputItem]
parseOutputItem = withObject "Responses output item" $ \item -> do
  kind <- item .: "type"
  case (kind :: Text) of
    "message" -> do
      role <- item .: "role"
      unless (role == ("assistant" :: Text)) (fail "unexpected message role")
      item .: "content" >>= traverse parseContentPart
    "function_call" -> do
      status <- item .:? "status" .!= ("completed" :: Text)
      unless (status == "completed") (fail "function call did not complete")
      namespace <- item .:? "namespace"
      unless (namespace == Nothing || namespace == Just toolNamespace) (fail "unknown function namespace")
      cid <- item .: "call_id"
      name <- item .: "name"
      args <- item .: "arguments"
      unless (not (T.null cid || T.null name)) (fail "missing function identity")
      pure [FunctionCall (ToolCall cid name args)]
    _ -> pure []

parseContentPart :: Value -> Parser OutputItem
parseContentPart = withObject "Responses content part" $ \part -> do
  kind <- part .: "type"
  case (kind :: Text) of
    "output_text" -> AssistantText <$> part .: "text"
    "refusal" -> pure Refusal
    _ -> pure OtherOutput

responseUsage :: Object -> Maybe TokenUsage
responseUsage = parseMaybe $ \response -> do
  usage <- response .: "usage"
  input <- usage .: "input_tokens"
  output <- usage .: "output_tokens"
  total <- usage .:? "total_tokens" .!= (input + output)
  details <- usage .:? "input_tokens_details"
  cached <- maybe (pure 0) (\o -> o .:? "cached_tokens" .!= 0) details
  pure (TokenUsage input output total cached Nothing)

failedResponse :: Object -> WireResult
failedResponse event = Left (errorDetail Nothing code, usage)
  where
    response = parseMaybe (.: "response") event
    code = (response >>= errorCode) <|> errorCode event
    usage = response >>= responseUsage

responsesHttpError :: Int -> LBS.ByteString -> Text
responsesHttpError status body = "ChatGPT (HTTP " <> T.pack (show status) <> "). "
  <> errorDetail (Just status) (decode (LBS.take (fromIntegral maxErrorBytes) body) >>= errorCode)

errorCode :: Object -> Maybe Text
errorCode obj = asum
  [ parseMaybe (.: "code") obj
  , parseMaybe (\o -> o .: "error" >>= (.: "code")) obj
  , parseMaybe (.: "error") obj
  , parseMaybe (\o -> o .: "detail" >>= (.: "code")) obj
  , parseMaybe (\o -> o .: "detail" >>= (.: "error") >>= (.: "code")) obj
  ]

errorDetail :: Maybe Int -> Maybe Text -> Text
errorDetail status code
  | Just http <- status, http >= 300 && http < 400 = "ChatGPT redirected the request."
  | Just "subscription_sharing_usage_limit_exceeded" <- code =
      "Your ChatGPT sharing quota has been reached. Check ChatGPT Settings → Usage."
  | Just "subscription_sharing_usage_unavailable" <- code =
      "ChatGPT plan usage could not be checked. Try again later."
  | code `elem` map Just ["invalid_token", "token_expired", "invalid_api_key"] ||
    status == Just 401 = "ChatGPT sign-in was rejected. Sign in again."
  | Just "model_not_found" <- code =
      "The selected model is unavailable through your ChatGPT connection."
  | code `elem` map Just ["subscription_sharing_user_not_eligible", "subscription_sharing_v2_user_not_eligible"] =
      "This ChatGPT account or workspace is ineligible for plan sharing."
  | code `elem` map Just ["chatpass_v2_scope_not_authorized", "chatpass_v2_invalid_authorization_context"] =
      "The ChatGPT connection lacks permission for this request. Check the granted permissions."
  | code `elem` map Just ["subscription_sharing_unsupported_capability", "subscription_sharing_route_not_supported"] =
      "ChatGPT plan sharing does not support this request."
  | status == Just 429 || code == Just "rate_limit_exceeded" =
      "ChatGPT rate limited this request. Check your plan usage or try again later."
  | status == Just 403 = "ChatGPT denied this request. Check your account and granted permissions."
  | status `elem` [Just 400, Just 422] = "ChatGPT rejected this request's format or capability."
  | Just http <- status, http >= 500 = "ChatGPT is temporarily unavailable. Try again later."
  | otherwise = "ChatGPT could not complete the request."

responsesTransportError :: Int -> HttpException -> Text
responsesTransportError retries ex = case ex of
  HttpExceptionRequest _ ResponseTimeout ->
    "ChatGPT request timed out (" <> retryOutcome <> ")."
  HttpExceptionRequest _ ConnectionClosed ->
    "ChatGPT's response stream ended before completion (" <> retryOutcome <> ")."
  HttpExceptionRequest _ content ->
    "Could not complete the connection to ChatGPT. "
      <> transportCategory content <> " (" <> retryOutcome <> ")."
  InvalidUrlException _ _ ->
    "Could not complete the connection to ChatGPT. Invalid request URL (" <> retryOutcome <> ")."
  where
    retryOutcome
      | retries <= 0 = "not retried"
      | retries == 1 = "after 1 retry"
      | otherwise    = "after " <> T.pack (show retries) <> " retries"

    transportCategory = \case
      ConnectionTimeout -> "Connection timed out"
      ConnectionFailure{} -> "Connection failed"
      NoResponseDataReceived -> "No response data received"
      ResponseBodyTooShort{} -> "Incomplete response body"
      IncompleteHeaders -> "Incomplete response headers"
      InvalidChunkHeaders -> "Malformed or truncated chunked response"
      ProxyConnectException{} -> "Proxy connection failed"
      InvalidProxyEnvironmentVariable{} -> "Invalid proxy configuration"
      InvalidDestinationHost{} -> "Invalid destination host"
      TlsNotSupported -> "TLS is not supported"
      InternalException cause
        | Just (HandshakeFailed (Error_Misc "Network.Socket.recvBuf: resource vanished (Connection reset by peer)"))
            <- fromException cause -> "TLS connection reset during handshake"
        | Just (_ :: TLSException) <- fromException cause -> "TLS handshake or certificate error"
        | otherwise -> "Internal transport error"
      _ -> "Transport error"

streamError :: Text -> Either (Text, Maybe TokenUsage) a
streamError message = Left (message, Nothing)
