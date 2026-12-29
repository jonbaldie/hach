module Hach.ChatGPT.Responses
  ( sendChatGPTResponses
  , sendChatGPTResponsesWithReplay
  , sendChatGPTResponsesWithRetry
  , sendChatGPTResponsesWithMaxTokens
  , sendResponsesToEndpoint
  , ResponsesReplay
  , chatGPTResponsesEndpoint
  , ResponsesResult
  , encodeResponsesRequest
  , encodeResponsesRequestWithMaxTokens
  , readResponsesStream
  , parseErrorBodyUsage
  , responsesHttpError
  , responsesTransportError
  ) where

import Control.Applicative ((<|>))
import Control.Exception (SomeException, fromException, throwIO, try)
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
import Data.Char (isAlphaNum, isAscii, isControl, isSpace, toLower)
import Data.Foldable (asum)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (stripPrefix)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Hach.ChatGPT.Auth (chatGPTToken)
import Hach.Inference.Retry
  ( isHostCannotConnect, isSocketReset, isTlsConnectionInterrupted
  , withInferenceResponseCounting )
import Hach.Types
  ( AssistantResponse(..), EffortLevel, Message(..), RawUsageFields, TokenUsage(..)
  , ToolCall(..), ToolDef(..), effortLevelName, emptyRawUsageFields
  , extractObjectRawUsage, finalizeRawUsageFields, mergeRawUsageFields
  , redactAssistantResponse, redactCredential, redactJsonValue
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

resolveReplayInput :: Maybe ResponsesReplay -> Text -> [Message] -> [Value]
resolveReplayInput (Just (ResponsesReplay priorModel priorMessages priorItems)) model messages
  | model == priorModel
  , Just suffix <- stripPrefix priorMessages messages = priorItems ++ historyItems suffix
resolveReplayInput _ _ messages = historyItems messages

validateBearerToken :: Either Text Text -> Either Text Text
validateBearerToken (Left err) = Left (T.take 512 (T.map withoutControls err))
  where withoutControls c = if isControl c then ' ' else c
validateBearerToken (Right token)
  | T.null token || not (T.all bearerCharacter token) =
      Left "ChatGPT sign-in returned an invalid access token. Sign in again."
  | otherwise = Right token
  where bearerCharacter c = isAscii c && (isAlphaNum c || c `elem` ("-._~+/=" :: String))

redactReplay :: Text -> ResponsesReplay -> ResponsesReplay
redactReplay token (ResponsesReplay replayModel replayMessages replayItems) =
  ResponsesReplay replayModel replayMessages (map (redactJsonValue (Just token)) replayItems)

redactWireResult :: Text -> WireResult -> WireResult
redactWireResult token = \case
  Left (err, mUsage) -> Left (redactCredential (Just token) err, mUsage)
  Right (resp, output) -> Right (redactAssistantResponse (Just token) resp, map (redactJsonValue (Just token)) output)

sendResponsesRequest
  :: [IO Bool] -> Maybe Int -> Maybe ResponsesReplay
  -> Manager -> Text -> [Message] -> [ToolDef] -> Maybe Text -> Maybe EffortLevel
  -> IO (Either (Text, Maybe TokenUsage) (AssistantResponse, ResponsesReplay))
sendResponsesRequest onRetry maxTokens replay manager model messages tools choice effort = do
  credential <- validateBearerToken <$> chatGPTToken
  case credential of
    Left err -> pure (streamError err)
    Right token ->
      sendResponsesToEndpoint chatGPTResponsesEndpoint token onRetry maxTokens replay
        manager model messages tools choice effort

sendResponsesToEndpoint
  :: Text -> Text -> [IO Bool] -> Maybe Int -> Maybe ResponsesReplay
  -> Manager -> Text -> [Message] -> [ToolDef] -> Maybe Text -> Maybe EffortLevel
  -> IO (Either (Text, Maybe TokenUsage) (AssistantResponse, ResponsesReplay))
sendResponsesToEndpoint endpoint token onRetry maxTokens replay manager model messages tools choice effort =
  handleOutcome <$> try send
  where
    input = resolveReplayInput replay model messages

    handleOutcome (Left err) = streamError (redactCredential (Just token) (responsesTransportError 0 err))
    handleOutcome (Right (Left (err, retries))) = streamError (redactCredential (Just token) (responsesTransportError retries err))
    handleOutcome (Right (Right reply)) = finalize <$> redactWireResult token reply

    finalize (reply, output) =
      let assistant = AssistantMsg (respContent reply) (respToolCalls reply)
          replay' = redactReplay token (ResponsesReplay model (messages ++ [assistant]) (input ++ output))
      in (reply, replay')

    send = do
      initial <- parseRequest (T.unpack endpoint)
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
  | code >= 300 && code < 400 = do
      body <- readErrorBody (responseBody response)
      pure (Left (responsesHttpError code LBS.empty, parseErrorBodyUsage body))
  | code < 200 || code >= 300 = do
      body <- readErrorBody (responseBody response)
      pure (Left (responsesHttpError code body, parseErrorBodyUsage body))
  | otherwise = readSuccessResponse onEOF response
  where
    code = statusCode (responseStatus response)

readSuccessResponse :: IO WireResult -> Response BodyReader -> IO WireResult
readSuccessResponse onEOF response = case lookup hContentType (responseHeaders response) of
  Just contentType
    | not (isEventStreamContentType contentType) -> readNonStreamError (responseBody response)
    | otherwise -> readWireStream onEOF (responseBody response)
  Nothing -> readHeaderlessSuccess onEOF (responseBody response)

isEventStreamContentType :: BS.ByteString -> Bool
isEventStreamContentType contentType =
  B8.map toLower (B8.strip (B8.takeWhile (/= ';') contentType)) == "text/event-stream"

readNonStreamError :: BodyReader -> IO WireResult
readNonStreamError reader = do
  body <- readErrorBody reader
  pure (Left ("ChatGPT did not return an event stream.", parseErrorBodyUsage body))

replayBodyReader :: [BS.ByteString] -> BodyReader -> IO BodyReader
replayBodyReader buffered next = do
  ref <- newIORef buffered
  pure $ readIORef ref >>= \case
    [] -> next
    c : cs -> writeIORef ref cs >> pure c

readHeaderlessSuccess :: IO WireResult -> BodyReader -> IO WireResult
readHeaderlessSuccess onEOF next = readHeaderlessFrom onEOF next maxErrorBytes []

readHeaderlessFrom :: IO WireResult -> BodyReader -> Int -> [BS.ByteString] -> IO WireResult
readHeaderlessFrom onEOF next remaining revPrefix = do
  chunk <- next
  if BS.null chunk
    then replayBodyReader (reverse revPrefix) next >>= readWireStream onEOF
    else inspectHeaderlessChunk onEOF next remaining revPrefix chunk

inspectHeaderlessChunk
  :: IO WireResult -> BodyReader -> Int -> [BS.ByteString] -> BS.ByteString -> IO WireResult
inspectHeaderlessChunk onEOF next remaining revPrefix chunk =
  let trimmed = B8.dropWhile isSpace chunk
      nextChunks = chunk : revPrefix
      nextRemaining = remaining - BS.length chunk
  in case BS.uncons trimmed of
       Nothing
         | nextRemaining >= 0 -> readHeaderlessFrom onEOF next nextRemaining nextChunks
         | otherwise -> replayBodyReader (reverse nextChunks) next >>= readWireStream onEOF
       Just (123, _) -> do
         body <- if nextRemaining < 0
           then pure LBS.empty
           else readErrorBodyFrom nextRemaining nextChunks next
         pure (Left ("ChatGPT did not return an event stream.", parseErrorBodyUsage body))
       Just _ ->
         replayBodyReader (reverse nextChunks) next >>= readWireStream onEOF

maxErrorBytes :: Int
maxErrorBytes = 16 * 1024

readErrorBody :: BodyReader -> IO LBS.ByteString
readErrorBody = readErrorBodyFrom maxErrorBytes []

readErrorBodyFrom :: Int -> [BS.ByteString] -> BodyReader -> IO LBS.ByteString
readErrorBodyFrom remaining0 chunks0 next = go remaining0 chunks0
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

data StreamStep
  = NeedChunk !Bool !Frame
  | EmitTerminal !WireResult

readWireStream :: IO WireResult -> BodyReader -> IO WireResult
readWireStream onEOF next = go False emptyFrame
  where
    go afterCR frame = do
      chunk <- next
      if BS.null chunk
        then onEOF
        else case stepWireChunk afterCR frame chunk of
          NeedChunk afterCR' frame' -> go afterCR' frame'
          EmitTerminal result -> pure result

stepWireChunk :: Bool -> Frame -> BS.ByteString -> StreamStep
stepWireChunk afterCR frame chunk = case BS.uncons chunk of
  Nothing -> NeedChunk afterCR frame
  Just (10, tailChunk) | afterCR -> stepWireChunk False frame tailChunk
  Just _ -> consumeLineSegment frame chunk

consumeLineSegment :: Frame -> BS.ByteString -> StreamStep
consumeLineSegment frame chunk = case BS.uncons rest of
  Nothing
    | partialSize > maxFrameBytes -> EmitTerminal frameTooLargeError
    | otherwise -> NeedChunk False (frame { frameSize = partialSize, lineChunks = pieces })
  Just (delim, remaining)
    | lineSize > maxFrameBytes -> EmitTerminal frameTooLargeError
    | otherwise -> case applyCompleteLine lineSize (BS.concat (reverse pieces)) frame of
        Left result -> EmitTerminal result
        Right nextFrame -> stepWireChunk (delim == 13) nextFrame remaining
  where
    (part, rest) = BS.break isLineBreak chunk
    pieces = part : lineChunks frame
    partialSize = frameSize frame + BS.length part
    lineSize = partialSize + 1

applyCompleteLine :: Int -> BS.ByteString -> Frame -> Either WireResult Frame
applyCompleteLine size line frame
  | BS.null line = case decodeFrame (dataLines frame) of
      Nonterminal -> Right emptyFrame
      Terminal result -> Left result
  | otherwise = Right (Frame size [] (appendDataField line (dataLines frame)))

appendDataField :: BS.ByteString -> [BS.ByteString] -> [BS.ByteString]
appendDataField line existing = case BS.break (== 58) line of
  ("data", field) ->
    let value = BS.drop 1 field
    in fromMaybe value (BS.stripPrefix " " value) : existing
  _ -> existing

isLineBreak :: Integral a => a -> Bool
isLineBreak byte = byte == 10 || byte == 13

frameTooLargeError :: WireResult
frameTooLargeError = streamError "ChatGPT returned an event that exceeds the response size limit."

decodeFrame :: [BS.ByteString] -> StreamEvent
decodeFrame [] = Nonterminal
decodeFrame fields
  | BS.null payload = Nonterminal
  | payload == "[DONE]" = Terminal interrupted
  | Just (Aeson.Object obj) <- decodeStrict' payload = decodeEventObject obj
  | otherwise = Terminal (streamError "ChatGPT sent an invalid response event.")
  where
    payload = BS.intercalate "\n" (reverse fields)

interrupted :: Either (Text, Maybe TokenUsage) a
interrupted = streamError "ChatGPT's response stream ended before completion."

decodeEventObject :: Object -> StreamEvent
decodeEventObject event =
  let eventRaw = extractObjectRawUsage event
      eventUsage = finalizeRawUsageFields eventRaw
      mResponse = parseMaybe (.: "response") event :: Maybe Object
      combinedUsage = mergeEventResponseUsage mResponse eventRaw
  in decodeEventByType event eventUsage combinedUsage mResponse

mergeEventResponseUsage :: Maybe Object -> RawUsageFields -> Maybe TokenUsage
mergeEventResponseUsage mResponse eventRaw =
  let responseRaw = maybe emptyRawUsageFields extractObjectRawUsage mResponse
  in finalizeRawUsageFields (mergeRawUsageFields responseRaw eventRaw)

decodeEventByType :: Object -> Maybe TokenUsage -> Maybe TokenUsage -> Maybe Object -> StreamEvent
decodeEventByType event eventUsage combinedUsage mResponse =
  case parseMaybe (.: "type") event :: Maybe Text of
    Nothing -> Terminal (Left ("ChatGPT sent an invalid response event.", combinedUsage))
    Just "response.completed" -> decodeCompletedEvent eventUsage combinedUsage mResponse
    Just "response.failed" -> Terminal (failedResponse event)
    Just "response.incomplete" -> decodeIncompleteEvent eventUsage combinedUsage mResponse
    Just "error" -> Terminal (failedResponse event)
    Just _ -> Nonterminal

decodeCompletedEvent :: Maybe TokenUsage -> Maybe TokenUsage -> Maybe Object -> StreamEvent
decodeCompletedEvent eventUsage combinedUsage = \case
  Just response -> Terminal (completedResponse combinedUsage response)
  Nothing -> Terminal (Left ("ChatGPT sent an invalid response event.", eventUsage))

decodeIncompleteEvent :: Maybe TokenUsage -> Maybe TokenUsage -> Maybe Object -> StreamEvent
decodeIncompleteEvent eventUsage combinedUsage = \case
  Just response -> Terminal (Left (incompleteDetail response, combinedUsage))
  Nothing -> Terminal (Left ("ChatGPT sent an invalid response event.", eventUsage))

incompleteDetail :: Object -> Text
incompleteDetail response =
  case parseMaybe (\details -> details .: "incomplete_details" >>= (.: "reason")) response of
    Just ("max_output_tokens" :: Text) -> "ChatGPT stopped at its output token limit."
    Just "content_filter" -> "ChatGPT stopped due to its content policy."
    _ -> "ChatGPT stopped before completing the response."

completedResponse :: Maybe TokenUsage -> Object -> WireResult
completedResponse usage response = case parseMaybe parseOutput response of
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

combinedObjectUsage :: Object -> Maybe TokenUsage
combinedObjectUsage obj =
  mergeEventResponseUsage (parseMaybe (.: "response") obj) (extractObjectRawUsage obj)

parseErrorBodyUsage :: LBS.ByteString -> Maybe TokenUsage
parseErrorBodyUsage body =
  decode (LBS.take (fromIntegral maxErrorBytes) body) >>= combinedObjectUsage

failedResponse :: Object -> WireResult
failedResponse event = Left (errorDetail Nothing code, combinedObjectUsage event)
  where
    response = parseMaybe (.: "response") event
    code = (response >>= errorCode) <|> errorCode event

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

authRejectedMessage :: Text
authRejectedMessage = "ChatGPT sign-in was rejected. Sign in again."

rateLimitedMessage :: Text
rateLimitedMessage = "ChatGPT rate limited this request. Check your plan usage or try again later."

highPriorityCodeDetails :: [(Text, Text)]
highPriorityCodeDetails =
  [ ("subscription_sharing_usage_limit_exceeded", "Your ChatGPT sharing quota has been reached. Check ChatGPT Settings → Usage.")
  , ("subscription_sharing_usage_unavailable", "ChatGPT plan usage could not be checked. Try again later.")
  , ("invalid_token", authRejectedMessage)
  , ("token_expired", authRejectedMessage)
  , ("invalid_api_key", authRejectedMessage)
  ]

standardCodeDetails :: [(Text, Text)]
standardCodeDetails =
  [ ("model_not_found", "The selected model is unavailable through your ChatGPT connection.")
  , ("subscription_sharing_user_not_eligible", "This ChatGPT account or workspace is ineligible for plan sharing.")
  , ("subscription_sharing_v2_user_not_eligible", "This ChatGPT account or workspace is ineligible for plan sharing.")
  , ("chatpass_v2_scope_not_authorized", "The ChatGPT connection lacks permission for this request. Check the granted permissions.")
  , ("chatpass_v2_invalid_authorization_context", "The ChatGPT connection lacks permission for this request. Check the granted permissions.")
  , ("subscription_sharing_unsupported_capability", "ChatGPT plan sharing does not support this request.")
  , ("subscription_sharing_route_not_supported", "ChatGPT plan sharing does not support this request.")
  , ("rate_limit_exceeded", rateLimitedMessage)
  ]

redirectErrorDetail :: Int -> Maybe Text
redirectErrorDetail http
  | http >= 300 && http < 400 = Just "ChatGPT redirected the request."
  | otherwise = Nothing

statusErrorDetail :: Int -> Maybe Text
statusErrorDetail http
  | http == 429 = Just rateLimitedMessage
  | http == 403 = Just "ChatGPT denied this request. Check your account and granted permissions."
  | http == 400 || http == 422 = Just "ChatGPT rejected this request's format or capability."
  | http >= 500 = Just "ChatGPT is temporarily unavailable. Try again later."
  | otherwise = Nothing

errorDetail :: Maybe Int -> Maybe Text -> Text
errorDetail status code = fromMaybe "ChatGPT could not complete the request." $ asum
  [ status >>= redirectErrorDetail
  , code >>= (`lookup` highPriorityCodeDetails)
  , if status == Just 401 then Just authRejectedMessage else Nothing
  , code >>= (`lookup` standardCodeDetails)
  , status >>= statusErrorDetail
  ]

responsesTransportError :: Int -> HttpException -> Text
responsesTransportError retries ex = case ex of
  HttpExceptionRequest _ ResponseTimeout ->
    "ChatGPT request timed out (" <> retryOutcome <> ")."
  HttpExceptionRequest _ ConnectionClosed ->
    "ChatGPT's response stream ended before completion (" <> retryOutcome <> ")."
  HttpExceptionRequest _ content ->
    "Could not complete the connection to ChatGPT. "
      <> describeTransportFailure content <> " (" <> retryOutcome <> ")."
  InvalidUrlException _ _ ->
    "Could not complete the connection to ChatGPT. Invalid request URL (" <> retryOutcome <> ")."
  where
    retryOutcome = formatRetryOutcome retries

formatRetryOutcome :: Int -> Text
formatRetryOutcome retries
  | retries <= 0 = "not retried"
  | retries == 1 = "after 1 retry"
  | otherwise = "after " <> T.pack (show retries) <> " retries"

describeTransportFailure :: HttpExceptionContent -> Text
describeTransportFailure (InternalException cause) = describeInternalTransportError cause
describeTransportFailure content =
  fromMaybe "Transport error" (describeStreamFailure content <|> describeNetworkConfigFailure content)

describeStreamFailure :: HttpExceptionContent -> Maybe Text
describeStreamFailure = \case
  ConnectionTimeout -> Just "Connection timed out"
  ConnectionFailure{} -> Just "Connection failed"
  NoResponseDataReceived -> Just "No response data received"
  ResponseBodyTooShort{} -> Just "Incomplete response body"
  IncompleteHeaders -> Just "Incomplete response headers"
  InvalidChunkHeaders -> Just "Malformed or truncated chunked response"
  _ -> Nothing

describeNetworkConfigFailure :: HttpExceptionContent -> Maybe Text
describeNetworkConfigFailure = \case
  ProxyConnectException{} -> Just "Proxy connection failed"
  InvalidProxyEnvironmentVariable{} -> Just "Invalid proxy configuration"
  InvalidDestinationHost{} -> Just "Invalid destination host"
  TlsNotSupported -> Just "TLS is not supported"
  _ -> Nothing

describeInternalTransportError :: SomeException -> Text
describeInternalTransportError cause
  | isSocketReset cause = "Socket connection interrupted"
  | isHostCannotConnect cause = "Connection failed"
  | Just (HandshakeFailed (Error_Misc "Network.Socket.recvBuf: resource vanished (Connection reset by peer)"))
      <- fromException cause = "TLS connection reset during handshake"
  | isTlsConnectionInterrupted cause = "TLS connection interrupted"
  | Just (_ :: TLSException) <- fromException cause = "TLS handshake or certificate error"
  | otherwise = "Internal transport error"

streamError :: Text -> Either (Text, Maybe TokenUsage) a
streamError message = Left (message, Nothing)
