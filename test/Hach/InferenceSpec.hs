{-# LANGUAGE OverloadedStrings #-}

module Hach.InferenceSpec (spec) where

import Hach.Inference
import qualified Hach.InferenceFixture as Fixture
import Hach.Types
import Control.Exception (bracket)
import Control.Monad (void)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Network.HTTP.Client as HTTP
import System.Directory (listDirectory)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode(..))
import System.FilePath ((</>), takeDirectory)
import System.IO.Error (tryIOError)
import System.Posix.IO (OpenMode(ReadOnly), closeFd, defaultFileFlags, openFd)
import qualified System.Posix.IO.ByteString as Posix
import System.Posix.Process (ProcessStatus(Exited), exitImmediately, forkProcess, getProcessStatus)
import System.Posix.Resource (Resource(ResourceFileSize), ResourceLimit(ResourceLimit), ResourceLimits(..), getResourceLimit, setResourceLimit)
import System.Posix.Signals (Handler(Ignore), installHandler, sigXFSZ)
import Test.Hspec

spec :: Spec
spec = do
  describe "OpenRouter cache replacement" $ do
    it "keeps an already-open reader on the old complete snapshot" $
      Fixture.withSandbox $ \ws -> do
        let path = ws </> "openrouter-models.json"
            old = Map.singleton "fixture/old" 4096
            new = Map.singleton "fixture/new" 8192
        saveOpenRouterModelsCache path old
        bracket (openFd path ReadOnly defaultFileFlags) closeFd $ \reader -> do
          saveOpenRouterModelsCache path new
          snapshot <- Posix.fdRead reader 1024
          Aeson.decodeStrict snapshot `shouldBe` Just old
        loadOpenRouterModelsCache path `shouldReturn` Just new

    it "falls back to the previous cache after a replacement write fails" $
      Fixture.withSandbox $ \ws -> do
        let path = ws </> "openrouter-models.json"
            old = Map.singleton "fixture/old" 4096
            new = Map.singleton ("fixture/" <> T.replicate 256 "x") 8192
        saveOpenRouterModelsCache path old
        writer <- forkProcess $ do
          void (installHandler sigXFSZ Ignore Nothing)
          limits <- getResourceLimit ResourceFileSize
          setResourceLimit ResourceFileSize limits { softLimit = ResourceLimit 64 }
          result <- tryIOError (saveOpenRouterModelsCache path new)
          exitImmediately (either (const ExitSuccess) (const (ExitFailure 1)) result)
        getProcessStatus True False writer `shouldReturn` Just (Exited ExitSuccess)
        listDirectory ws `shouldReturn` ["openrouter-models.json"]
        bracket (lookupEnv "HACH_CACHE_DIR") (maybe (unsetEnv "HACH_CACHE_DIR") (setEnv "HACH_CACHE_DIR")) $ \_ -> do
          setEnv "HACH_CACHE_DIR" (takeDirectory path)
          Fixture.withInferenceFixture [Fixture.reply 503 "{}"] $ \fixture -> do
            let settings = HTTP.defaultManagerSettings
                  { HTTP.managerModifyRequest = \req -> pure req
                      { HTTP.host = "127.0.0.1", HTTP.port = Fixture.fixturePort fixture, HTTP.secure = False }
                  }
            manager <- HTTP.newManager (HTTP.managerSetProxy HTTP.noProxy settings)
            fetchOpenRouterModels manager (openRouterConnection "fixture-key") `shouldReturn` Just old
            map Fixture.crPath <$> Fixture.fixtureRequests fixture `shouldReturn` ["/api/v1/models"]

  describe "parseChatResponse" $ do
    it "parses standard text assistant completion" $ do
      let rawJson = "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"Hello there!\"}}]}"
      case parseChatResponse rawJson of
        Left err -> expectationFailure ("Failed to parse response: " <> show err)
        Right resp -> do
          respContent resp `shouldBe` Just "Hello there!"
          respToolCalls resp `shouldBe` []

    it "parses tool call response envelope" $ do
      let rawJson = LBS.concat
            [ "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":null,"
            , "\"tool_calls\":[{\"id\":\"call_abc\",\"type\":\"function\","
            , "\"function\":{\"name\":\"read_file\",\"arguments\":\"{\\\"path\\\":\\\"Main.hs\\\"}\"}}]}}]}"
            ]
      case parseChatResponse rawJson of
        Left err -> expectationFailure ("Failed to parse response: " <> show err)
        Right resp -> do
          respContent resp `shouldBe` Nothing
          case respToolCalls resp of
            (tc : _) -> do
              callId tc `shouldBe` "call_abc"
              functionName tc `shouldBe` "read_file"
              callArgsRaw tc `shouldBe` "{\"path\":\"Main.hs\"}"
            [] -> expectationFailure "Expected at least one tool call"

    it "parses object-typed tool arguments into callArgsRaw JSON" $ do
      let rawJson = LBS.concat
            [ "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":null,"
            , "\"tool_calls\":[{\"id\":\"call_abc\",\"type\":\"function\","
            , "\"function\":{\"name\":\"read_file\",\"arguments\":{\"path\":\"Main.hs\"}}}]}}]}"
            ]
      case parseChatResponse rawJson of
        Left err -> expectationFailure ("Failed to parse object-typed arguments: " <> show err)
        Right resp -> do
          respContent resp `shouldBe` Nothing
          case respToolCalls resp of
            (tc : _) -> do
              callId tc `shouldBe` "call_abc"
              functionName tc `shouldBe` "read_file"
              callArgsRaw tc `shouldBe` "{\"path\":\"Main.hs\"}"
            [] -> expectationFailure "Expected at least one tool call"

    it "parses array-typed tool arguments into callArgsRaw JSON" $ do
      let rawJson = LBS.concat
            [ "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":null,"
            , "\"tool_calls\":[{\"id\":\"call_arr\",\"type\":\"function\","
            , "\"function\":{\"name\":\"read_file\",\"arguments\":[\"Main.hs\"]}}]}}]}"
            ]
      case parseChatResponse rawJson of
        Left err -> expectationFailure ("Failed to parse array-typed arguments: " <> show err)
        Right resp ->
          case respToolCalls resp of
            (tc : _) -> callArgsRaw tc `shouldBe` "[\"Main.hs\"]"
            [] -> expectationFailure "Expected at least one tool call"

    it "parses array content by concatenating text parts" $ do
      let rawJson = "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"Hello\"}]}}]}"
      case parseChatResponse rawJson of
        Left err -> expectationFailure ("Failed to parse array content: " <> show err)
        Right resp -> do
          respContent resp `shouldBe` Just "Hello"
          respToolCalls resp `shouldBe` []

    it "concatenates multiple array content text parts" $ do
      let rawJson = LBS.concat
            [ "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":["
            , "{\"type\":\"text\",\"text\":\"Hel\"},"
            , "{\"type\":\"text\",\"text\":\"lo\"}"
            , "]}}]}"
            ]
      case parseChatResponse rawJson of
        Left err -> expectationFailure ("Failed to parse multi-part array content: " <> show err)
        Right resp ->
          respContent resp `shouldBe` Just "Hello"

    it "extracts error message from API error envelope" $ do
      let rawJson = "{\"error\":{\"message\":\"Invalid API key provided\",\"code\":401}}"
      case parseChatResponse rawJson of
        Left err -> err `shouldBe` "OpenRouter API error: Invalid API key provided"
        Right _  -> expectationFailure "Expected parseChatResponse to fail on API error"

    it "extracts error details when error envelope lacks message field" $ do
      let rawJson1 = "{\"error\":{\"code\":429,\"metadata\":{\"raw\":\"Rate limit exceeded\"}}}"
      case parseChatResponse rawJson1 of
        Left err -> ("OpenRouter API error:" `T.isPrefixOf` err) `shouldBe` True
        Right _  -> expectationFailure "Expected parseChatResponse to fail on API error"

      let rawJson2 = "{\"error\":{\"code\":503,\"detail\":\"Service unavailable\"}}"
      case parseChatResponse rawJson2 of
        Left err -> err `shouldBe` "OpenRouter API error: Service unavailable"
        Right _  -> expectationFailure "Expected parseChatResponse to fail on API error"

    it "surfaces metadata.raw when the provider message is generic" $ do
      let rawJson = LBS.concat
            [ "{\"error\":{\"message\":\"Provider returned error\",\"code\":400,"
            , "\"metadata\":{\"raw\":\"{\\n  \\\"error\\\": {\\n    \\\"message\\\":"
            , " \\\"No tool output found for function call call_abc.\\\"\\n  }\\n}\"}}}"
            ]
      case parseChatResponse rawJson of
        Left err -> do
          ("OpenRouter API error:" `T.isPrefixOf` err) `shouldBe` True
          T.isInfixOf "No tool output found" err `shouldBe` True
        Right _ -> expectationFailure "Expected parseChatResponse to fail on API error"


    it "parses token usage metadata from response envelope" $ do
      let rawJson = LBS.concat
            [ "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"Hello there!\"}}],"
            , "\"usage\":{\"prompt_tokens\":42,\"completion_tokens\":18,\"total_tokens\":60}}"
            ]
      case parseChatResponse rawJson of
        Left err -> expectationFailure ("Failed to parse response: " <> show err)
        Right resp -> do
          respContent resp `shouldBe` Just "Hello there!"
          respUsage resp `shouldBe` Just (mkTokenUsage 42 18 60)

    it "parses cached tokens and total_cost when present" $ do
      let rawJson = LBS.concat
            [ "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"Cache hit!\"}}],"
            , "\"usage\":{\"prompt_tokens\":100,\"completion_tokens\":20,\"total_tokens\":120,"
            , "\"prompt_tokens_details\":{\"cached_tokens\":80},\"total_cost\":0.0015}}"
            ]
      case parseChatResponse rawJson of
        Left err -> expectationFailure ("Failed to parse response: " <> show err)
        Right resp ->
          respUsage resp `shouldBe` Just (TokenUsage 100 20 120 80 (Just 0.0015))

    it "parses cache_read_input_tokens and direct cost when present" $ do
      let rawJson = LBS.concat
            [ "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"Anthropic cache!\"}}],"
            , "\"usage\":{\"prompt_tokens\":200,\"completion_tokens\":50,\"total_tokens\":250,"
            , "\"cache_read_input_tokens\":150,\"cost\":0.003}}"
            ]
      case parseChatResponse rawJson of
        Left err -> expectationFailure ("Failed to parse response: " <> show err)
        Right resp ->
          respUsage resp `shouldBe` Just (TokenUsage 200 50 250 150 (Just 0.003))

    it "parses actual cost from cost_details.upstream_inference_cost when cost is absent" $ do
      let rawJson = LBS.concat
            [ "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"BYOK cost!\"}}],"
            , "\"usage\":{\"prompt_tokens\":100,\"completion_tokens\":25,\"total_tokens\":125,"
            , "\"cost_details\":{\"upstream_inference_cost\":0.00045}}}"
            ]
      case parseChatResponse rawJson of
        Left err -> expectationFailure ("Failed to parse response: " <> show err)
        Right resp ->
          respUsage resp `shouldBe` Just (TokenUsage 100 25 125 0 (Just 0.00045))

    it "parses actual cost from prompt and completion cost_details when cost is absent" $ do
      let rawJson = LBS.concat
            [ "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"Detailed cost!\"}}],"
            , "\"usage\":{\"prompt_tokens\":100,\"completion_tokens\":25,\"total_tokens\":125,"
            , "\"cost_details\":{\"upstream_inference_prompt_cost\":0.0003,\"upstream_inference_completions_cost\":0.00015}}}"
            ]
      case parseChatResponse rawJson of
        Left err -> expectationFailure ("Failed to parse response: " <> show err)
        Right resp ->
          respUsage resp `shouldBe` Just (TokenUsage 100 25 125 0 (Just 0.00045))

    it "parses root-level cost when usage object has no cost" $ do
      let rawJson = LBS.concat
            [ "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"Root cost!\"}}],"
            , "\"usage\":{\"prompt_tokens\":50,\"completion_tokens\":10,\"total_tokens\":60},"
            , "\"cost\":0.00075}"
            ]
      case parseChatResponse rawJson of
        Left err -> expectationFailure ("Failed to parse response: " <> show err)
        Right resp ->
          respUsage resp `shouldBe` Just (TokenUsage 50 10 60 0 (Just 0.00075))

    it "parses root-level total_cost when usage object has no cost" $ do
      let rawJson = LBS.concat
            [ "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"Root total cost!\"}}],"
            , "\"usage\":{\"prompt_tokens\":50,\"completion_tokens\":10,\"total_tokens\":60},"
            , "\"total_cost\":0.0009}"
            ]
      case parseChatResponse rawJson of
        Left err -> expectationFailure ("Failed to parse response: " <> show err)
        Right resp ->
          respUsage resp `shouldBe` Just (TokenUsage 50 10 60 0 (Just 0.0009))

    it "sets respUsage to Nothing when usage field is absent" $ do
      let rawJson = "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"Hello there!\"}}]}"
      case parseChatResponse rawJson of
        Left err -> expectationFailure ("Failed to parse response: " <> show err)
        Right resp -> do
          respUsage resp `shouldBe` Nothing

    it "rejects empty JSON object as empty success" $ do
      case parseChatResponse "{}" of
        Left _  -> pure ()
        Right r -> expectationFailure ("Expected Left for empty JSON, got Right " <> show r)

    it "rejects arbitrary non-envelope JSON as empty success" $ do
      case parseChatResponse "{\"foo\":\"bar\"}" of
        Left _  -> pure ()
        Right r -> expectationFailure ("Expected Left for non-envelope JSON, got Right " <> show r)

  describe "ChatRequest serialization" $ do
    it "keeps the source of goal guidance in sessions and sends it as a user message" $ do
      let text = "Goal not yet met."
          assistant = AssistantMsg (Just "Working.") []
          history = [UserMsg text, assistant, GoalGuidanceMsg text]
          req = ChatRequest "test-model" history [] Nothing Nothing
      Aeson.decode (Aeson.encode history) `shouldBe` Just history
      case Aeson.toJSON req of
        Aeson.Object o ->
          KeyMap.lookup "messages" o `shouldBe` Just (Aeson.toJSON [UserMsg text, assistant, UserMsg text])
        _ -> expectationFailure "Expected Object"

    it "omits tools when list is empty" $ do
      let req = ChatRequest "test-model" [UserMsg "Hello"] [] Nothing Nothing
          jsonVal = Aeson.toJSON req
      case jsonVal of
        Aeson.Object o ->
          case KeyMap.lookup "tools" o of
            Just _  -> expectationFailure "tools should be omitted when empty"
            Nothing -> pure ()
        _ -> expectationFailure "Expected Object"

    it "includes reasoning.effort when high effort is configured" $ do
      let req = ChatRequest "openai/gpt-5.6-luna" [UserMsg "hello"] [] Nothing (Just EffortHigh)
          jsonVal = Aeson.toJSON req
      case jsonVal of
        Aeson.Object o ->
          case KeyMap.lookup "reasoning" o of
            Just (Aeson.Object r) ->
              KeyMap.lookup "effort" r `shouldBe` Just (Aeson.String "high")
            other -> expectationFailure
              ("expected reasoning.effort=high, got " <> show other)
        _ -> expectationFailure "Expected Object"

    it "omits reasoning when effort is unset" $ do
      let req = ChatRequest "openai/gpt-5.6-luna" [UserMsg "hello"] [] Nothing Nothing
          jsonVal = Aeson.toJSON req
      case jsonVal of
        Aeson.Object o ->
          KeyMap.lookup "reasoning" o `shouldBe` Nothing
        _ -> expectationFailure "Expected Object"

    it "emits reasoning.effort none rather than omitting the field" $ do
      let req = ChatRequest "openai/gpt-5.6-luna" [UserMsg "hello"] [] Nothing (Just EffortNone)
          jsonVal = Aeson.toJSON req
      case jsonVal of
        Aeson.Object o ->
          case KeyMap.lookup "reasoning" o of
            Just (Aeson.Object r) ->
              KeyMap.lookup "effort" r `shouldBe` Just (Aeson.String "none")
            other -> expectationFailure
              ("expected reasoning.effort=none, got " <> show other)
        _ -> expectationFailure "Expected Object"
