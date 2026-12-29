{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Hach.ChatGPTResponsesSpec (spec) where

import Control.Exception (SomeException(..), bracket)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import qualified Data.Text as T
import Hach.ChatGPT.Responses
  ( ResponsesResult, encodeResponsesRequest, readResponsesStream
  , responsesHttpError, responsesTransportError )
import Hach.Inference (newInferenceManager)
import Hach.Inference.Retry
  ( isRetryableHttpException, withInferenceResponseCounting )
import Hach.Types
  ( AssistantResponse(..), EffortLevel(..), Message(..), TokenUsage(..)
  , ToolCall(..), ToolDef(..)
  )
import Network.HTTP.Client
  ( HttpException(..), HttpExceptionContent(..), defaultManagerSettings
  , defaultRequest, newManager, parseRequest )
import Network.HTTP.Types (status502)
import Network.Socket (SockAddr(SockAddrInet), SocketType(Stream), bind, close, socket, socketPort, tupleToHostAddress, Family(AF_INET))
import Network.TLS
  ( AlertDescription(UnknownCa), TLSException(HandshakeFailed, PostHandshake)
  , TLSError(Error_Certificate, Error_EOF, Error_Misc, Error_Protocol)
  )
import System.IO.Error (doesNotExistErrorType, mkIOError, resourceVanishedErrorType)
import Test.Hspec

spec :: Spec
spec = describe "ChatGPT plan Responses transport" $ do
  it "sends developer guidance, a namespaced Hach tool, and a correlated result" $ do
    let parameters = Aeson.object ["type" Aeson..= ("object" :: T.Text)]
        request = encodeResponsesRequest "gpt-example"
          [ SystemMsg "Work locally"
          , GoalGuidanceMsg "Keep checking"
          , GoalNoticeMsg "Check the goal"
          , UserMsg "Read the notes"
          , AssistantMsg (Just "I will check.") [ToolCall "call_42" "read_file" "{}"]
          , ToolMsg "call_42" "read_file" "contents"
          ]
          [ToolDef "read_file" "Read a file" parameters]
          (Just "required") (Just EffortHigh)
    Just request `shouldBe` Aeson.decode (mconcat
      [ "{\"model\":\"gpt-example\",\"store\":false,\"stream\":true,"
      , "\"input\":[{\"role\":\"developer\",\"content\":\"Work locally\"},"
      , "{\"role\":\"user\",\"content\":\"Keep checking\"},"
      , "{\"role\":\"user\",\"content\":\"Check the goal\\n\\nRead the notes\"},"
      , "{\"role\":\"assistant\",\"content\":\"I will check.\"},"
      , "{\"type\":\"function_call\",\"namespace\":\"hach\",\"name\":\"read_file\","
      , "\"call_id\":\"call_42\",\"arguments\":\"{}\"},"
      , "{\"type\":\"function_call_output\",\"call_id\":\"call_42\",\"output\":\"contents\"}],"
      , "\"include\":[\"reasoning.encrypted_content\"],"
      , "\"tools\":[{\"type\":\"namespace\",\"name\":\"hach\","
      , "\"description\":\"Tools executed by Hach.\",\"tools\":[{\"type\":\"function\","
      , "\"name\":\"read_file\",\"description\":\"Read a file\","
      , "\"parameters\":{\"type\":\"object\"},\"strict\":false}]}],"
      , "\"tool_choice\":\"required\",\"reasoning\":{\"effort\":\"high\"}}"
      ])

  it "omits tool settings and the output cap from an uncapped text request" $
    Just (encodeResponsesRequest "gpt-example" [UserMsg "Check the goal"] [] (Just "auto") Nothing)
      `shouldBe` Aeson.decode (mconcat
        [ "{\"model\":\"gpt-example\",\"input\":[{\"role\":\"user\","
        , "\"content\":\"Check the goal\"}],\"store\":false,\"stream\":true}"
        ])

  it "uses the completed output's text and call_id across split SSE chunks" $ do
    let stream = BS.concat
          [ ": ping\r\n\r\n"
          , "data: {\"type\":\"response.output_text.delta\",\"delta\":\"I will \"}\r\n\r\n"
          , "event: response.completed\r\n"
          , "data: {\"type\":\"response.completed\",\r\n"
          , "data: \"response\":{\"status\":\"completed\",\"output\":["
          , "{\"type\":\"message\",\"role\":\"assistant\",\"content\":["
          , "{\"type\":\"output_text\",\"text\":\"I will check.\"}]},"
          , "{\"type\":\"function_call\",\"status\":\"completed\",\"id\":\"fc_item\","
          , "\"call_id\":\"call_42\",\"namespace\":\"hach\","
          , "\"name\":\"mcp__notes__read\",\"arguments\":\"{}\"}],"
          , "\"usage\":{\"input_tokens\":7,\"output_tokens\":3,\"total_tokens\":10,"
          , "\"input_tokens_details\":{\"cached_tokens\":2}}}}\r\n\r\n"
          ]
    reply <- fixture (chunksOf 7 stream)
    reply `shouldBe` Right (AssistantResponse (Just "I will check.")
      [ToolCall "call_42" "mcp__notes__read" "{}"] (Just (TokenUsage 7 3 10 2 Nothing)))

  it "reports plan quota from an SSE failure after streaming has started" $ do
    reply <- fixture
      [ "data: {\"type\":\"response.in_progress\"}\n\n"
      , BS.concat
          [ "data: {\"type\":\"response.failed\",\"response\":{\"error\":"
          , "{\"code\":\"subscription_sharing_usage_limit_exceeded\",\"message\":\"raw provider details\"}}}\n\n"
          ]
      ]
    expectFailureContaining "sharing quota" reply
    expectFailureExcluding "raw provider details" reply

  it "retains usage when an incomplete reply cannot be used" $ do
    reply <- fixture
      [ BS.concat
          [ "data: {\"type\":\"response.incomplete\",\"response\":"
          , "{\"incomplete_details\":{\"reason\":\"max_output_tokens\"},"
          , "\"usage\":{\"input_tokens\":7,\"output_tokens\":3,\"total_tokens\":10}}}\n\n"
          ]
      ]
    reply `shouldBe` Left ("ChatGPT stopped at its output token limit.",
      Just (TokenUsage 7 3 10 0 Nothing))

  it "requires response.completed even after receiving an output item" $ do
    reply <- fixture
      [ "data: {\"type\":\"response.output_item.done\",\"item\":{\"type\":\"message\"}}\n\n"
      , "data: [DONE]\n\n"
      ]
    expectFailureContaining "ended before completion" reply

  it "reports HTTP quota separately from an ordinary rate limit" $ do
    let quota = responsesHttpError 429
          "{\"error\":{\"code\":\"subscription_sharing_usage_limit_exceeded\",\"message\":\"raw provider details\"}}"
    quota `shouldSatisfy` T.isInfixOf "sharing quota"
    quota `shouldSatisfy` (not . T.isInfixOf "raw provider details")
    responsesHttpError 429 "{}" `shouldSatisfy` T.isInfixOf "rate limited"

  describe "transport error classification and retry outcome (Issue #418)" $ do
    it "reports allowlisted category and retry exhaustion without leaking raw details" $ do
      let secretErr = userError "secret-proxy-pass@internal-host Authorization: Bearer sk-secret-123"
          msg = responsesTransportError 3 (HttpExceptionRequest defaultRequest (ConnectionFailure (SomeException secretErr)))
      msg `shouldSatisfy` T.isInfixOf "Could not complete the connection to ChatGPT."
      msg `shouldSatisfy` T.isInfixOf "Connection failed"
      msg `shouldSatisfy` T.isInfixOf "after 3 retries"
      msg `shouldNotSatisfy` T.isInfixOf "secret-proxy-pass"
      msg `shouldNotSatisfy` T.isInfixOf "sk-secret-123"

    it "distinguishes socket interruptions from unrelated resource failures" $ do
      let failure location = HttpExceptionRequest defaultRequest (InternalException (SomeException
            (mkIOError resourceVanishedErrorType location Nothing (Just "private-detail"))))
      responsesTransportError 3 (failure "Network.Socket.recvBuf") `shouldBe`
        "Could not complete the connection to ChatGPT. Socket connection interrupted (after 3 retries)."
      responsesTransportError 0 (failure "file-write") `shouldBe`
        "Could not complete the connection to ChatGPT. Internal transport error (not retried)."

    it "distinguishes TLS handshake reset from non-retryable TLS certificate failures without leaking raw details" $ do
      let resetCause = SomeException (HandshakeFailed (Error_Misc "Network.Socket.recvBuf: resource vanished (Connection reset by peer)"))
          certCause = SomeException (HandshakeFailed (Error_Certificate "CN=secret.corp.local invalid"))
          resetMsg = responsesTransportError 3 (HttpExceptionRequest defaultRequest (InternalException resetCause))
          certMsg = responsesTransportError 0 (HttpExceptionRequest defaultRequest (InternalException certCause))
      resetMsg `shouldSatisfy` T.isInfixOf "TLS connection reset during handshake"
      resetMsg `shouldSatisfy` T.isInfixOf "after 3 retries"
      certMsg `shouldSatisfy` T.isInfixOf "TLS handshake or certificate error"
      certMsg `shouldSatisfy` T.isInfixOf "not retried"
      certMsg `shouldNotSatisfy` T.isInfixOf "secret.corp.local"

    it "retries TLS EOF without retrying certificate failures" $ do
      let eofFailure = HttpExceptionRequest defaultRequest
            (InternalException (SomeException (PostHandshake Error_EOF)))
          socketFailure = HttpExceptionRequest defaultRequest
            (InternalException (SomeException (PostHandshake
              (Error_Misc "Network.Socket.sendAll: resource vanished (Broken pipe)"))))
          addressFailure = HttpExceptionRequest defaultRequest
            (InternalException (SomeException (HandshakeFailed
              (Error_Misc "Network.Socket.sendBuf: unsupported operation (Can't assign requested address)"))))
          directSocketFailure = HttpExceptionRequest defaultRequest
            (InternalException (SomeException
              (mkIOError doesNotExistErrorType "Network.Socket.connect" Nothing Nothing)))
          certFailure = HttpExceptionRequest defaultRequest
            (InternalException (SomeException (HandshakeFailed (Error_Certificate "invalid"))))
          unknownCaFailure = HttpExceptionRequest defaultRequest
            (InternalException (SomeException (HandshakeFailed
              (Error_Protocol
                "certificate has unknown CA; [UnknownCA]; subject: CN=localhost; issuer: CN=Fixture CA"
                UnknownCa))))
      isRetryableHttpException eofFailure `shouldBe` True
      isRetryableHttpException socketFailure `shouldBe` True
      isRetryableHttpException addressFailure `shouldBe` True
      isRetryableHttpException directSocketFailure `shouldBe` True
      isRetryableHttpException certFailure `shouldBe` False
      isRetryableHttpException unknownCaFailure `shouldBe` False

    it "redacts proxy host, proxy env var, and URL from non-retryable transport errors" $ do
      let proxyMsg = responsesTransportError 0
            (HttpExceptionRequest defaultRequest (ProxyConnectException "user:pass@proxy.secret" 8080 status502))
          urlMsg = responsesTransportError 0
            (InvalidUrlException "https://secret.example/v1?token=abc" "bad url")
      proxyMsg `shouldSatisfy` T.isInfixOf "Proxy connection failed"
      proxyMsg `shouldSatisfy` T.isInfixOf "not retried"
      proxyMsg `shouldNotSatisfy` T.isInfixOf "proxy.secret"
      proxyMsg `shouldNotSatisfy` T.isInfixOf "user:pass"
      urlMsg `shouldSatisfy` T.isInfixOf "Invalid request URL"
      urlMsg `shouldSatisfy` T.isInfixOf "not retried"
      urlMsg `shouldNotSatisfy` T.isInfixOf "secret.example"

    it "reports retry count accurately for retry exhaustion vs non-retryable failure" $ do
      mgr <- newManager defaultManagerSettings
      -- Allocate and immediately close an ephemeral loopback port so connect refuses deterministically.
      port <- bracket (socket AF_INET Stream 0) close $ \sock -> do
        bind sock (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
        socketPort sock
      req <- parseRequest ("http://127.0.0.1:" <> show port <> "/v1/responses")
      attemptsRef <- newIORef (0 :: Int)
      let permit = atomicModifyIORef' attemptsRef (\n -> (n + 1, True))
      exhausted <- withInferenceResponseCounting [permit, permit, permit] Nothing req mgr (const (pure ()))
      case exhausted of
        Left (err, retries) -> do
          retries `shouldBe` 3
          readIORef attemptsRef `shouldReturn` 3
          let rendered = responsesTransportError retries err
          rendered `shouldSatisfy` T.isInfixOf "Connection failed"
          rendered `shouldSatisfy` T.isInfixOf "after 3 retries"
        Right () -> expectationFailure "Expected connection refusal"

      -- Non-retryable exception (HTTPS on a plain non-TLS manager): 0 retries even with 3 permits.
      nonRetryAttempts <- newIORef (0 :: Int)
      let nonRetryPermit = atomicModifyIORef' nonRetryAttempts (\n -> (n + 1, True))
      httpsReq <- parseRequest "https://127.0.0.1:1/v1/responses"
      nonRetryable <- withInferenceResponseCounting [nonRetryPermit, nonRetryPermit, nonRetryPermit] Nothing httpsReq mgr (const (pure ()))
      case nonRetryable of
        Left (err, retries) -> do
          retries `shouldBe` 0
          readIORef nonRetryAttempts `shouldReturn` 0
          let rendered = responsesTransportError retries err
          rendered `shouldSatisfy` T.isInfixOf "TLS is not supported"
          rendered `shouldSatisfy` T.isInfixOf "not retried"
        Right () -> expectationFailure "Expected TlsNotSupported"

    it "retries connection failures wrapped by the TLS manager" $ do
      mgr <- newInferenceManager
      port <- bracket (socket AF_INET Stream 0) close $ \sock -> do
        bind sock (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
        socketPort sock
      req <- parseRequest ("https://127.0.0.1:" <> show port <> "/v1/responses")
      attemptsRef <- newIORef (0 :: Int)
      let permit = atomicModifyIORef' attemptsRef (\n -> (n + 1, True))
      result <- withInferenceResponseCounting [permit, permit, permit] Nothing req mgr (const (pure ()))
      case result of
        Left (err, retries) -> do
          retries `shouldBe` 3
          readIORef attemptsRef `shouldReturn` 3
          responsesTransportError retries err `shouldSatisfy` T.isInfixOf "Connection failed"
        Right () -> expectationFailure "Expected TLS connection failure"

fixture :: [BS.ByteString] -> IO ResponsesResult
fixture parts = do
  chunks <- newIORef parts
  readResponsesStream $ atomicModifyIORef' chunks $ \remaining -> case remaining of
    [] -> ([], BS.empty)
    part : rest -> (rest, part)

chunksOf :: Int -> BS.ByteString -> [BS.ByteString]
chunksOf size bytes
  | BS.null bytes = []
  | otherwise = chunk : chunksOf size rest
  where
    (chunk, rest) = BS.splitAt size bytes

expectFailureContaining :: T.Text -> ResponsesResult -> Expectation
expectFailureContaining text result = case result of
  Left (actual, _) -> actual `shouldSatisfy` T.isInfixOf text
  Right reply -> expectationFailure ("Expected a transport failure, got " <> show reply)

expectFailureExcluding :: T.Text -> ResponsesResult -> Expectation
expectFailureExcluding text result = case result of
  Left (actual, _) -> actual `shouldSatisfy` (not . T.isInfixOf text)
  Right reply -> expectationFailure ("Expected a transport failure, got " <> show reply)
