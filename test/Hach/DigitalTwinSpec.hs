{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Hach.DigitalTwinSpec (spec) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.Async (link, wait, withAsync)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO, writeTVar)
import Control.Exception (finally, try)
import Control.Monad (forM_, void, (>=>))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as LBS
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import Hach.Antigravity.ACP
  ( AcpClient (..)
  , acpInitialize
  , acpNewSession
  , acpPrompt
  , startAcpClientWithHandles
  , stopAcpClient
  )
import Hach.Antigravity.Protocol
  ( AcpIncoming (..)
  , AcpInitResult (..)
  , AcpPermissionOutcome (..)
  , AcpPermissionRequest (..)
  , AcpPromptResult (..)
  , AcpPromptUsage (..)
  , AcpSessionResult (..)
  , AcpSessionUpdate (..)
  , JsonRpcId (..)
  , encodeInitialize
  , encodePermissionSelected
  , encodeSessionNew
  , encodeSessionPrompt
  , parseAcpMessage
  , selectPermissionOption
  )
import Hach.ChatGPT.Responses
  ( encodeResponsesRequest
  , readResponsesStream
  )
import Hach.Core (AgentAlgebra (interpConsultCritic), agentLoop, foldAgentProgram, goalLoopFrom)
import Hach.Critic (CriticEffortSource (..), CriticPlan (..), criticSystemPrompt)
import Hach.Inference
  ( InferenceConnection (icEndpoint)
  , InferenceInterface (..)
  , ModelInfo (..)
  , mkInferenceConnection
  , newInferenceManager
  , openAIBaseUrl
  , providerCapabilities
  )
import Hach.TUI.App
  ( TuiRuntimeHooks (..)
  , TuiSessionSlot (..)
  , changeEffort
  , currentRuntimeEnv
  , defaultTuiRuntimeHooks
  , newHachRoute
  , newTuiRuntime
  , rotateTuiSession
  , runAgentWorkerWithCriticHistory
  , saveTuiSessionSlot
  , shouldPersistTransition
  , switchModel
  , validateCriticAgainstCatalog
  )
import Hach.TUI.Models (ModelTarget (..), loadedProviderModels)
import Hach.TUI.State (updateTui)
import Hach.TUI.Types
  ( TranscriptItem (..)
  , TuiAction (..)
  , TuiEvent (..)
  , TuiState (..)
  , WorkerEvent (..)
  , initialTuiState
  , transcriptItems
  )
import Hach.Inference.Retry (withInferenceResponseCounting)
import Hach.InferenceFixture
  ( CapturedRequest (..)
  , FixtureReply (..)
  , completion
  , completionWith
  , fixtureBaseUrl
  , fixtureRequests
  , fixtureRoot
  , jsonAt
  , reply
  , requestHeader
  , requestJson
  , toolCall
  , toolCallCompletion
  , usage
  , withInferenceFixture
  , withSandbox
  , writeWorkspaceFile
  )
import Hach.UsageTelemetry
  ( RequestCategory (..)
  , UsageTelemetryRecord (..)
  , newUsageTelemetrySink
  )
import Hach.Interpreter.IO
  ( IOEnv (..)
  , IOEnvPermissions (..)
  , defaultIOEnvPermissions
  , ioAlgebra
  , ioAlgebraWithLog
  , newIOEnvWithPermissions
  )
import Hach.Interpreter.Pure (MockEnv (..), emptyMockEnv, runPure)
import Hach.Sessions
  ( SessionTarget (..)
  , loadWorkspaceSession
  , resolveSessionLoad
  , saveRunSession
  )
import Hach.Tools (allToolDefs)
import Hach.Types
  ( AgentConfig (..)
  , AgentEvent (..)
  , AgentResult (..)
  , AssistantResponse (..)
  , CriticResult (..)
  , EffortLevel (..)
  , GoalEvaluation (..)
  , GoalState (..)
  , GoalStatus (..)
  , GoalVerdict (..)
  , Message (..)
  , PermissionMode (..)
  , SessionInfo (..)
  , SessionTokenUsage (..)
  , TokenUsage (..)
  , ToolCall (..)
  , ToolOutcome (..)
  , ToolProfile (..)
  , ToolResult (..)
  , initialGoalState
  )
import Network.HTTP.Client
  ( BodyReader
  , Request (..)
  , RequestBody (..)
  , parseRequest
  , responseBody
  , responseStatus
  )
import Network.HTTP.Types (statusCode)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO (BufferMode (LineBuffering), Handle, hClose, hFlush, hSetBinaryMode, hSetBuffering)
import System.IO.Error (isEOFError)
import System.Process (createPipe)
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = describe "Digital twin end-to-end verification" $ do
  openAiHttpTwinSpec
  chatGptSseTwinSpec
  acpProtocolTwinSpec
  pureWorldTwinSpec
  criticTwinSpec

hasReadToolMessage :: T.Text -> T.Text -> Aeson.Value -> Bool
hasReadToolMessage expectedCallId expectedSnippet (Aeson.Object reqObj) =
  case KM.lookup "messages" reqObj of
    Just (Aeson.Array msgs) -> any matchesToolMsg (V.toList msgs)
    _ -> False
  where
    matchesToolMsg (Aeson.Object msgObj) =
      KM.lookup "role" msgObj == Just (Aeson.String "tool")
        && KM.lookup "tool_call_id" msgObj == Just (Aeson.String expectedCallId)
        && case KM.lookup "content" msgObj of
          Just (Aeson.String body) -> expectedSnippet `T.isInfixOf` body
          _ -> False
    matchesToolMsg _ = False
hasReadToolMessage _ _ _ = False

openAiHttpTwinSpec :: Spec
openAiHttpTwinSpec = describe "OpenAI-compatible HTTP digital twin" $ do
  it "executes a multi-turn tool workflow and verifies wire payloads and disk effects" $
    withSandbox $ \workspace -> do
      writeWorkspaceFile workspace "notes.txt" "initial-secret-line\n"
      let script =
            [ toolCallCompletion
                [toolCall "call_read" "read_file" (Aeson.object ["path" Aeson..= ("notes.txt" :: T.Text)])]
                (Just (usage 20 10 Nothing))
            , toolCallCompletion
                [toolCall "call_write" "write_file" (Aeson.object ["path" Aeson..= ("summary.txt" :: T.Text), "content" Aeson..= ("checked: initial-secret-line\n" :: T.Text)])]
                (Just (usage 40 15 Nothing))
            , completion "Updated summary.txt from notes.txt."
            ]
      withInferenceFixture script $ \fx -> do
        conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx) (Just "twin-key"))
        let perms = defaultIOEnvPermissions {iopInitialMode = ModeAcceptEdits}
        env0 <- newIOEnvWithPermissions perms conn "twin-model" workspace False
        let env = env0 {ioEffortLevel = Just EffortLow}
            cfg =
              AgentConfig
                { cfgModel = "twin-model"
                , cfgSystemPrompt = Just "Act precisely."
                , cfgMaxTurns = Just 8
                , cfgMaxBudgetUsd = Nothing
                , cfgAutoCompactLimit = Nothing
                }
        (res, _history, _spent) <-
          foldAgentProgram (ioAlgebra env) (agentLoop cfg allToolDefs [UserMsg "Read notes.txt and summarize into summary.txt"])
        res `shouldBe` AgentCompleted "Updated summary.txt from notes.txt."
        summaryExists <- doesFileExist (workspace </> "summary.txt")
        summaryExists `shouldBe` True
        summaryBody <- readFile (workspace </> "summary.txt")
        summaryBody `shouldBe` "checked: initial-secret-line\n"
        reqs <- fixtureRequests fx
        length reqs `shouldBe` 3
        map crPath reqs `shouldSatisfy` all ("/chat/completions" `BS.isSuffixOf`)
        case reqs of
          [_, secondReq, _] ->
            case requestJson secondReq of
              Just reqVal ->
                reqVal `shouldSatisfy` hasReadToolMessage "call_read" "initial-secret-line"
              Nothing -> expectationFailure "Expected JSON body on second HTTP request"
          _ -> expectationFailure ("Expected 3 captured requests, got " <> show (length reqs))

mkChunkedReader :: Int -> BS.ByteString -> IO BodyReader
mkChunkedReader chunkSize payload = do
  ref <- newIORef (splitChunks chunkSize payload)
  pure $ atomicModifyIORef' ref $ \case
    [] -> ([], BS.empty)
    c : cs -> (cs, c)
  where
    splitChunks n bs
      | BS.null bs = []
      | otherwise =
          let (h, t) = BS.splitAt n bs
           in h : splitChunks n t

chatGptSseTwinSpec :: Spec
chatGptSseTwinSpec = describe "ChatGPT Responses SSE digital twin" $ do
  it "streams chunked SSE frames directly and over loopback HTTP and assembles text, tool calls, and usage" $ do
    let sseBytes =
          BS.concat
            [ "event: response.output_text.delta\r\n"
            , "data: {\"type\":\"response.output_text.delta\",\"delta\":\"Checking \"}\r\n\r\n"
            , "event: response.completed\r\n"
            , "data: {\"type\":\"response.completed\",\"response\":{\"status\":\"completed\",\"output\":[\r\n"
            , "data: {\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"Checking \"},{\"type\":\"output_text\",\"text\":\"workspace.\"}]},\r\n"
            , "data: {\"type\":\"function_call\",\"status\":\"completed\",\"id\":\"fc_1\",\"call_id\":\"call_twin\",\"namespace\":\"hach\",\"name\":\"read_file\",\"arguments\":\"{\\\"path\\\":\\\"README.md\\\"}\"}\r\n"
            , "data: ],\"usage\":{\"input_tokens\":14,\"output_tokens\":6,\"total_tokens\":20,\"input_tokens_details\":{\"cached_tokens\":4}}}}\r\n\r\n"
            ]
        expectedReply =
          AssistantResponse
            (Just "Checking workspace.")
            [ToolCall "call_twin" "read_file" "{\"path\":\"README.md\"}"]
            (Just (TokenUsage 14 6 20 4 Nothing))
    chunkReader <- mkChunkedReader 7 sseBytes
    directRes <- readResponsesStream chunkReader
    directRes `shouldBe` Right expectedReply

    let script = [Reply 200 [("Content-Type", "text/event-stream")] (LBS.fromStrict sseBytes)]
    withInferenceFixture script $ \fx -> do
      mgr <- newInferenceManager
      req0 <- parseRequest (T.unpack (fixtureRoot fx <> "/v1/responses"))
      let bodyVal = encodeResponsesRequest "gpt-5" [SystemMsg "Work cleanly", UserMsg "Inspect README"] [] Nothing (Just EffortMedium)
          req = req0 {method = "POST", requestBody = RequestBodyLBS (Aeson.encode bodyVal)}
      res <-
        withInferenceResponseCounting
          [pure True]
          Nothing
          req
          mgr
          (\resp ->
             if statusCode (responseStatus resp) == 200
               then readResponsesStream (responseBody resp)
               else pure (Left ("HTTP error", Nothing)))
      case res of
        Right parsed -> parsed `shouldBe` Right expectedReply
        Left (err, _) -> expectationFailure ("Unexpected transport failure: " <> show err)
      reqs <- fixtureRequests fx
      length reqs `shouldBe` 1

  it "surfaces terminal mid-stream SSE quota failure with exact wording without retrying" $ do
    let quotaFailBytes =
          BS.concat
            [ "data: {\"type\":\"response.in_progress\"}\n\n"
            , "data: {\"type\":\"response.failed\",\"response\":{\"error\":{\"code\":\"subscription_sharing_usage_limit_exceeded\",\"message\":\"quota reached\"}}}\n\n"
            ]
        expectedQuotaMsg = "Your ChatGPT sharing quota has been reached. Check ChatGPT Settings → Usage."
    withInferenceFixture [Reply 200 [("Content-Type", "text/event-stream")] (LBS.fromStrict quotaFailBytes)] $ \fx -> do
      mgr <- newInferenceManager
      req0 <- parseRequest (T.unpack (fixtureRoot fx <> "/v1/responses"))
      let req = req0 {method = "POST"}
      res <-
        withInferenceResponseCounting
          [pure True]
          Nothing
          req
          mgr
          (readResponsesStream . responseBody)
      case res of
        Right (Left (msg, mUsage)) -> do
          msg `shouldBe` expectedQuotaMsg
          mUsage `shouldBe` Nothing
        other -> expectationFailure ("Expected SSE quota failure, got " <> show other)
      reqs <- fixtureRequests fx
      length reqs `shouldBe` 1

    let genericQuotaBytes =
          BS.concat
            [ "data: {\"type\":\"response.in_progress\"}\n\n"
            , "data: {\"type\":\"response.failed\",\"response\":{\"error\":{\"code\":\"insufficient_quota\",\"message\":\"quota reached\"}}}\n\n"
            ]
    genericReader <- mkChunkedReader 11 genericQuotaBytes
    genericRes <- readResponsesStream genericReader
    genericRes `shouldBe` Left ("ChatGPT could not complete the request.", Nothing)

withAcpPipePeer :: (AcpClient -> Handle -> Handle -> IO a) -> IO a
withAcpPipePeer action = do
  (serverIn, clientIn) <- createPipe
  (clientOut, serverOut) <- createPipe
  hSetBinaryMode serverIn True
  hSetBinaryMode serverOut True
  hSetBuffering serverOut LineBuffering
  client <- startAcpClientWithHandles clientIn clientOut
  action client serverIn serverOut
    `finally` (stopAcpClient client >> hCloseSafe serverIn >> hCloseSafe serverOut)
  where
    hCloseSafe h = void (try (hClose h) :: IO (Either IOError ()))

sendPipeJson :: Handle -> Aeson.Value -> IO ()
sendPipeJson h v = do
  BS.hPut h (LBS.toStrict (Aeson.encode v) <> "\n")
  hFlush h

readPipeJsonObj :: Handle -> IO Aeson.Object
readPipeJsonObj h = do
  res <- try (BC.hGetLine h) :: IO (Either IOError BS.ByteString)
  case res of
    Left e | isEOFError e -> fail "Unexpected EOF on ACP pipe"
           | otherwise -> fail ("ACP pipe read failed: " <> show e)
    Right line -> case Aeson.eitherDecodeStrict line of
      Right (Aeson.Object o) -> pure o
      other -> fail ("Expected JSON object on ACP pipe, got " <> show other <> " from " <> T.unpack (TE.decodeUtf8 line))

extractInitializeVersion :: Aeson.Value -> Maybe T.Text
extractInitializeVersion (Aeson.Object top) = do
  Aeson.Object params <- KM.lookup "params" top
  Aeson.Object info <- KM.lookup "clientInfo" params
  Aeson.String ver <- KM.lookup "version" info
  pure ver
extractInitializeVersion _ = Nothing

acpProtocolTwinSpec :: Spec
acpProtocolTwinSpec = describe "Antigravity ACP wire digital twin" $ do
  it "encodes initialize, session/new, session/prompt, and permission frames matching independent wire JSON" $ do
    let initVal = encodeInitialize (RpcInt 1)
    ver <- case extractInitializeVersion initVal of
      Just v | not (T.null v) && T.any (== '.') v -> pure v
      other -> fail ("Expected semver clientInfo.version in initialize frame, got " <> show other)
    initVal
      `shouldBe` Aeson.object
        [ "jsonrpc" Aeson..= ("2.0" :: T.Text)
        , "id" Aeson..= (1 :: Int)
        , "method" Aeson..= ("initialize" :: T.Text)
        , "params"
            Aeson..= Aeson.object
              [ "protocolVersion" Aeson..= (1 :: Int)
              , "clientCapabilities" Aeson..= Aeson.object []
              , "clientInfo"
                  Aeson..= Aeson.object
                    [ "name" Aeson..= ("hach" :: T.Text)
                    , "version" Aeson..= ver
                    ]
              ]
        ]

    encodeSessionNew (RpcInt 2) "/tmp/workspace"
      `shouldBe` Aeson.object
        [ "jsonrpc" Aeson..= ("2.0" :: T.Text)
        , "id" Aeson..= (2 :: Int)
        , "method" Aeson..= ("session/new" :: T.Text)
        , "params"
            Aeson..= Aeson.object
              [ "cwd" Aeson..= ("/tmp/workspace" :: T.Text)
              , "mcpServers" Aeson..= ([] :: [Aeson.Value])
              ]
        ]

    encodeSessionPrompt (RpcInt 3) "sess-twin" "Run checks"
      `shouldBe` Aeson.object
        [ "jsonrpc" Aeson..= ("2.0" :: T.Text)
        , "id" Aeson..= (3 :: Int)
        , "method" Aeson..= ("session/prompt" :: T.Text)
        , "params"
            Aeson..= Aeson.object
              [ "sessionId" Aeson..= ("sess-twin" :: T.Text)
              , "prompt" Aeson..= [Aeson.object ["type" Aeson..= ("text" :: T.Text), "text" Aeson..= ("Run checks" :: T.Text)]]
              ]
        ]

    encodePermissionSelected (RpcInt 9) "opt-allow-once"
      `shouldBe` Aeson.object
        [ "jsonrpc" Aeson..= ("2.0" :: T.Text)
        , "id" Aeson..= (9 :: Int)
        , "result"
            Aeson..= Aeson.object
              [ "outcome"
                  Aeson..= Aeson.object
                    [ "outcome" Aeson..= ("selected" :: T.Text)
                    , "optionId" Aeson..= ("opt-allow-once" :: T.Text)
                    ]
              ]
        ]

    let permReqJson =
          BS.concat
            [ "{\"jsonrpc\":\"2.0\",\"id\":9,\"method\":\"session/request_permission\","
            , "\"params\":{\"sessionId\":\"sess-twin\","
            , "\"toolCall\":{\"toolCallId\":\"tc-9\",\"title\":\"Write file\",\"kind\":\"edit\"},"
            , "\"options\":[{\"optionId\":\"opt-allow-once\",\"name\":\"Allow once\",\"kind\":\"allow_once\"},"
            , "{\"optionId\":\"opt-reject\",\"name\":\"Reject\",\"kind\":\"reject_once\"}]}}"
            ]
    case parseAcpMessage permReqJson of
      Right (AcpIncomingPermission (RpcInt 9) req) -> do
        selectPermissionOption True (aprOptions req) `shouldBe` Just "opt-allow-once"
        selectPermissionOption False (aprOptions req) `shouldBe` Just "opt-reject"
      other -> expectationFailure ("Expected permission request, got " <> show other)

  it "runs initialize, session/new, session/prompt, update chunks, and permission selection over a live pipe peer" $ do
    mResult <- timeout 5000000 $
      withAcpPipePeer $ \client serverIn serverOut -> do
        updatesVar <- newTVarIO ([] :: [AcpSessionUpdate])
        permSeen <- newEmptyMVar
        atomically $ do
          writeTVar (acOnUpdate client) (\_ upd -> atomically (modifyTVar' updatesVar (upd :)))
          writeTVar (acOnPermission client) $ \req -> do
            putMVar permSeen req
            pure (maybe AcpOutcomeCancelled AcpOutcomeSelected (selectPermissionOption True (aprOptions req)))

        withAsync
          ( do
          initObj <- readPipeJsonObj serverIn
          KM.lookup "method" initObj `shouldBe` Just (Aeson.String "initialize")
          rid1 <- maybe (fail "Missing initialize id") pure (KM.lookup "id" initObj)
          sendPipeJson serverOut $
            Aeson.object
              [ "jsonrpc" Aeson..= ("2.0" :: T.Text)
              , "id" Aeson..= rid1
              , "result"
                  Aeson..= Aeson.object
                    [ "protocolVersion" Aeson..= (1 :: Int)
                    , "agentCapabilities" Aeson..= Aeson.object ["loadSession" Aeson..= True]
                    ]
              ]

          newObj <- readPipeJsonObj serverIn
          KM.lookup "method" newObj `shouldBe` Just (Aeson.String "session/new")
          rid2 <- maybe (fail "Missing session/new id") pure (KM.lookup "id" newObj)
          sendPipeJson serverOut $
            Aeson.object
              [ "jsonrpc" Aeson..= ("2.0" :: T.Text)
              , "id" Aeson..= rid2
              , "result"
                  Aeson..= Aeson.object
                    [ "sessionId" Aeson..= ("sess-twin" :: T.Text)
                    , "models" Aeson..= Aeson.object ["availableModels" Aeson..= ([] :: [Aeson.Value])]
                    ]
              ]

          promptObj <- readPipeJsonObj serverIn
          KM.lookup "method" promptObj `shouldBe` Just (Aeson.String "session/prompt")
          rid3 <- maybe (fail "Missing session/prompt id") pure (KM.lookup "id" promptObj)

          sendPipeJson serverOut $
            Aeson.object
              [ "jsonrpc" Aeson..= ("2.0" :: T.Text)
              , "method" Aeson..= ("session/update" :: T.Text)
              , "params"
                  Aeson..= Aeson.object
                    [ "sessionId" Aeson..= ("sess-twin" :: T.Text)
                    , "update"
                        Aeson..= Aeson.object
                          [ "sessionUpdate" Aeson..= ("agent_message_chunk" :: T.Text)
                          , "content" Aeson..= Aeson.object ["type" Aeson..= ("text" :: T.Text), "text" Aeson..= ("Twin chunk " :: T.Text)]
                          ]
                    ]
              ]

          sendPipeJson serverOut $
            Aeson.object
              [ "jsonrpc" Aeson..= ("2.0" :: T.Text)
              , "id" Aeson..= (9 :: Int)
              , "method" Aeson..= ("session/request_permission" :: T.Text)
              , "params"
                  Aeson..= Aeson.object
                    [ "sessionId" Aeson..= ("sess-twin" :: T.Text)
                    , "toolCall"
                        Aeson..= Aeson.object
                          [ "toolCallId" Aeson..= ("tc-9" :: T.Text)
                          , "title" Aeson..= ("Write file" :: T.Text)
                          , "kind" Aeson..= ("edit" :: T.Text)
                          ]
                    , "options"
                        Aeson..= [ Aeson.object ["optionId" Aeson..= ("opt-allow-once" :: T.Text), "name" Aeson..= ("Allow once" :: T.Text), "kind" Aeson..= ("allow_once" :: T.Text)]
                                 , Aeson.object ["optionId" Aeson..= ("opt-reject" :: T.Text), "name" Aeson..= ("Reject" :: T.Text), "kind" Aeson..= ("reject_once" :: T.Text)]
                                 ]
                    ]
              ]

          permReply <- readPipeJsonObj serverIn
          Aeson.Object permReply
            `shouldBe` Aeson.object
              [ "jsonrpc" Aeson..= ("2.0" :: T.Text)
              , "id" Aeson..= (9 :: Int)
              , "result"
                  Aeson..= Aeson.object
                    [ "outcome"
                        Aeson..= Aeson.object
                          [ "outcome" Aeson..= ("selected" :: T.Text)
                          , "optionId" Aeson..= ("opt-allow-once" :: T.Text)
                          ]
                    ]
              ]

          sendPipeJson serverOut $
            Aeson.object
              [ "jsonrpc" Aeson..= ("2.0" :: T.Text)
              , "method" Aeson..= ("session/update" :: T.Text)
              , "params"
                  Aeson..= Aeson.object
                    [ "sessionId" Aeson..= ("sess-twin" :: T.Text)
                    , "update"
                        Aeson..= Aeson.object
                          [ "sessionUpdate" Aeson..= ("agent_message_chunk" :: T.Text)
                          , "content" Aeson..= Aeson.object ["type" Aeson..= ("text" :: T.Text), "text" Aeson..= ("complete." :: T.Text)]
                          ]
                    ]
              ]

          sendPipeJson serverOut $
            Aeson.object
              [ "jsonrpc" Aeson..= ("2.0" :: T.Text)
              , "id" Aeson..= rid3
              , "result"
                  Aeson..= Aeson.object
                    [ "stopReason" Aeson..= ("end_turn" :: T.Text)
                    , "usage"
                        Aeson..= Aeson.object
                          [ "inputTokens" Aeson..= (12 :: Int)
                          , "outputTokens" Aeson..= (8 :: Int)
                          , "totalTokens" Aeson..= (20 :: Int)
                          ]
                    ]
              ]
          )
          $ \server -> do
          link server

          initRes <- acpInitialize client
          case initRes of
            Right info -> airProtocolVersion info `shouldBe` 1
            Left err -> expectationFailure ("acpInitialize failed: " <> show err)

          sessRes <- acpNewSession client "/tmp/workspace"
          case sessRes of
            Right sess -> asrSessionId sess `shouldBe` "sess-twin"
            Left err -> expectationFailure ("acpNewSession failed: " <> show err)

          promptRes <- acpPrompt client "sess-twin" "Run checks"
          permReq <- takeMVar permSeen
          aprSessionId permReq `shouldBe` "sess-twin"
          wait server

          case promptRes of
            Right res -> do
              aprStopReason res `shouldBe` "end_turn"
              aprUsage res `shouldBe` Just (AcpPromptUsage 12 8 0 0 0 20)
            Left err -> expectationFailure ("acpPrompt failed: " <> show err)

          updates <- reverse <$> readTVarIO updatesVar
          updates `shouldBe` [AcpAgentMessageChunk "Twin chunk ", AcpAgentMessageChunk "complete."]

    mResult `shouldBe` Just ()

data LifecycleStep
  = StepGoalUpdated
  | StepToolCall !T.Text
  | StepToolResult !T.Text !ToolResult
  | StepGoalEvaluated !GoalVerdict
  | StepGoalAchieved !T.Text
  | StepDone !T.Text
  deriving (Show, Eq)

extractLifecycleSteps :: [AgentEvent] -> [LifecycleStep]
extractLifecycleSteps = concatMap project
  where
    project = \case
      EvGoalUpdated _ -> [StepGoalUpdated]
      EvToolCall name _ -> [StepToolCall name]
      EvToolResult name res -> [StepToolResult name res]
      EvGoalEvaluated verdict _ -> [StepGoalEvaluated verdict]
      EvGoalAchieved cond -> [StepGoalAchieved cond]
      EvDone ans -> [StepDone ans]
      _ -> []

hasReadFileEvidence :: T.Text -> [Message] -> Bool
hasReadFileEvidence needle = any $ \case
  ToolMsg _ "read_file" body -> needle `T.isInfixOf` body
  _ -> False

pureWorldTwinSpec :: Spec
pureWorldTwinSpec = describe "Pure agent algebra digital twin" $ do
  it "converges a /goal loop across a tool turn, evidence-gated evaluation, and achieved lifecycle" $ do
    let mockEnv =
          emptyMockEnv
            { mockLLMSteps =
                [ \_ _ -> Right (AssistantResponse (Just "Working on step 1") [ToolCall "t1" "read_file" "{\"path\":\"a.txt\"}"] (Just (TokenUsage 10 5 15 0 Nothing)))
                , \_ _ -> Right (AssistantResponse (Just "Step 1 complete") [] (Just (TokenUsage 12 6 18 0 Nothing)))
                , \_ _ -> Right (AssistantResponse (Just "All criteria satisfied") [] (Just (TokenUsage 14 7 21 0 Nothing)))
                ]
            , mockFiles = Map.fromList [("a.txt", "contents of a.txt")]
            , mockGoalEvaluations =
                [ \_ _ -> GoalEvaluation GoalNotYetMet "Still missing final verification" Nothing
                , \_ evidence ->
                    if hasReadFileEvidence "contents of a.txt" evidence
                      then GoalEvaluation GoalMet "Verified all checks pass" Nothing
                      else GoalEvaluation GoalImpossible "missing tool evidence" Nothing
                ]
            }
        cfg =
          AgentConfig
            { cfgModel = "pure-twin"
            , cfgSystemPrompt = Just "Pure twin"
            , cfgMaxTurns = Just 6
            , cfgMaxBudgetUsd = Nothing
            , cfgAutoCompactLimit = Nothing
            }
        goal0 = initialGoalState "All checks green"
        ((_, _, goalFinal, _), finalEnv) = runPure mockEnv (goalLoopFrom cfg allToolDefs goal0 3 [UserMsg "Run goal"])
    gsStatus goalFinal `shouldBe` GoalAchieved
    gsLastReason goalFinal `shouldBe` Just "Verified all checks pass"
    extractLifecycleSteps (mockEvents finalEnv)
      `shouldBe` [ StepGoalUpdated
                 , StepToolCall "read_file"
                 , StepToolResult "read_file" (ToolSuccess "contents of a.txt")
                 , StepGoalUpdated
                 , StepDone "Step 1 complete"
                 , StepGoalEvaluated GoalNotYetMet
                 , StepGoalUpdated
                 , StepDone "All criteria satisfied"
                 , StepGoalEvaluated GoalMet
                 , StepGoalAchieved "All checks green"
                 , StepGoalUpdated
                 ]

extractMessageContents :: Aeson.Value -> [(T.Text, T.Text)]
extractMessageContents (Aeson.Object reqObj) =
  case KM.lookup "messages" reqObj of
    Just (Aeson.Array msgs) -> concatMap one (V.toList msgs)
    _ -> []
  where
    one (Aeson.Object m) =
      case (KM.lookup "role" m, KM.lookup "content" m) of
        (Just (Aeson.String r), Just (Aeson.String c)) -> [(r, c)]
        _ -> []
    one _ = []
extractMessageContents _ = []

criticTwinSpec :: Spec
criticTwinSpec = describe "Critic digital twins" $ do
  it "executes a dual-server cross-provider critic flow with credential isolation, wire checks, framing, and telemetry" $
    withSandbox $ \workspace -> do
      let primaryScript =
            [ toolCallCompletion
                [toolCall "call_critic" "critic" (Aeson.object ["focus" Aeson..= ("check error handling" :: T.Text)])]
                (Just (usage 100 20 (Just 0.01)))
            , completionWith
                "Addressed the critic's error-handling finding."
                (Just (usage 150 30 (Just 0.02)))
            ]
          criticScript =
            [ completionWith
                "Unchecked empty-list head call in parser.hs."
                (Just (usage 80 40 (Just 0.05)))
            ]
          telemetryPath = workspace </> "usage.jsonl"
      withInferenceFixture primaryScript $ \primaryFx ->
        withInferenceFixture criticScript $ \criticFx -> do
          primaryConn <- either fail pure (mkInferenceConnection InterfaceOpenRouter (fixtureBaseUrl primaryFx) (Just "primary-secret-key"))
          criticConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl criticFx) (Just "critic-secret-key"))
          sink <- newUsageTelemetrySink telemetryPath
          env0 <- newIOEnvWithPermissions defaultIOEnvPermissions primaryConn "primary/model-a" workspace False
          let env = env0
                { ioEffortLevel = Just EffortLow
                , ioCriticPlan = CriticExplicitTarget criticConn "critic-model-b" (Just EffortHigh) EffortExplicit Nothing
                , ioUsageTelemetry = Just sink
                }
              cfg =
                AgentConfig
                  { cfgModel = "primary/model-a"
                  , cfgSystemPrompt = Just "Work carefully."
                  , cfgMaxTurns = Just 6
                  , cfgMaxBudgetUsd = Nothing
                  , cfgAutoCompactLimit = Nothing
                  }
              initialHistory =
                [ UserMsg "Audit parser.hs for partial functions"
                , AssistantMsg (Just "Read parser.hs and spotted head usage.") []
                , UserMsg "Please consult the critic before finalizing."
                ]
          (res, _history, _spent) <-
            foldAgentProgram (ioAlgebra env) (agentLoop cfg allToolDefs initialHistory)
          res `shouldBe` AgentCompleted "Addressed the critic's error-handling finding."

          criticReqs <- fixtureRequests criticFx
          length criticReqs `shouldBe` 1
          case criticReqs of
            [cReq] -> do
              requestHeader "authorization" cReq `shouldBe` Just "Bearer critic-secret-key"
              requestHeader "authorization" cReq `shouldNotBe` Just "Bearer primary-secret-key"
              case requestJson cReq of
                Nothing -> expectationFailure "Expected JSON body on Critic request"
                Just cVal -> do
                  jsonAt ["tools"] cVal `shouldBe` Nothing
                  jsonAt ["tool_choice"] cVal `shouldBe` Nothing
                  jsonAt ["model"] cVal `shouldBe` Just (Aeson.String "critic-model-b")
                  jsonAt ["reasoning_effort"] cVal `shouldBe` Just (Aeson.String "high")
                  let msgs = extractMessageContents cVal
                  lookup "system" msgs `shouldBe` Just criticSystemPrompt
                  case lookup "user" msgs of
                    Nothing -> expectationFailure "Expected user message in Critic request"
                    Just userPrompt -> do
                      userPrompt `shouldSatisfy` ("Audit parser.hs for partial functions" `T.isInfixOf`)
                      userPrompt `shouldSatisfy` ("Read parser.hs and spotted head usage." `T.isInfixOf`)
                      userPrompt `shouldSatisfy` ("<focus>\ncheck error handling\n</focus>" `T.isInfixOf`)
            _ -> expectationFailure ("Expected 1 critic request, got " <> show (length criticReqs))

          primaryReqs <- fixtureRequests primaryFx
          length primaryReqs `shouldBe` 2
          case primaryReqs of
            [pReq1, pReq2] -> do
              requestHeader "authorization" pReq1 `shouldBe` Just "Bearer primary-secret-key"
              case requestJson pReq2 of
                Nothing -> expectationFailure "Expected JSON body on primary turn 2"
                Just pVal2 -> do
                  pVal2 `shouldSatisfy` hasReadToolMessage "call_critic" "[Critic (openai-compatible/critic-model-b)]"
                  pVal2 `shouldSatisfy` hasReadToolMessage "call_critic" "independent Critic, not the user"
                  pVal2 `shouldSatisfy` hasReadToolMessage "call_critic" "Unchecked empty-list head call in parser.hs."
            _ -> expectationFailure ("Expected 2 primary requests, got " <> show (length primaryReqs))

          rawLines <- filter (not . BS.null) . BC.lines <$> BS.readFile telemetryPath
          recs <- traverse (either fail pure . Aeson.eitherDecodeStrict) rawLines :: IO [UsageTelemetryRecord]
          length recs `shouldBe` 3
          let summaries =
                [ (utrSequence r, utrCategory r, utrProvider r, utrModel r, utrPromptTokens r, utrCompletionTokens r, utrCostUsd r)
                | r@TelemetryRequest{} <- recs
                ]
          summaries
            `shouldBe`
              [ (1, CategoryMain, "openrouter", "primary/model-a", 100, 20, Just 0.01)
              , (2, CategoryCritic, "openai-compatible", "critic-model-b", 80, 40, Just 0.05)
              , (3, CategoryMain, "openrouter", "primary/model-a", 150, 30, Just 0.02)
              ]

  it "enforces --max-budget-usd across combined primary and critic spend before turn 2" $
    withSandbox $ \workspace -> do
      let primaryScript =
            [ toolCallCompletion
                [toolCall "call_critic" "critic" (Aeson.object [])]
                (Just (usage 200 50 (Just 0.40)))
            , completion "Should never run turn 2"
            ]
          criticScript =
            [ completionWith "Expensive review." (Just (usage 300 100 (Just 0.70)))
            ]
      withInferenceFixture primaryScript $ \primaryFx ->
        withInferenceFixture criticScript $ \criticFx -> do
          primaryConn <- either fail pure (mkInferenceConnection InterfaceOpenRouter (fixtureBaseUrl primaryFx) (Just "primary-key"))
          criticConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl criticFx) (Just "critic-key"))
          env0 <- newIOEnvWithPermissions defaultIOEnvPermissions primaryConn "primary/m" workspace False
          let env = env0 {ioCriticPlan = CriticExplicitTarget criticConn "critic-m" Nothing EffortDefaulted Nothing}
              cfg =
                AgentConfig
                  { cfgModel = "primary/m"
                  , cfgSystemPrompt = Just "Stay within budget."
                  , cfgMaxTurns = Just 6
                  , cfgMaxBudgetUsd = Just 1.00
                  , cfgAutoCompactLimit = Nothing
                  }
          (res, _history, spent) <-
            foldAgentProgram (ioAlgebra env) (agentLoop cfg allToolDefs [UserMsg "Consult critic"])
          case res of
            AgentBudgetExceeded s lim -> do
              abs (s - 1.10) `shouldSatisfy` (< 1e-6)
              lim `shouldBe` 1.00
            other -> expectationFailure ("Expected AgentBudgetExceeded, got " <> show other)
          spent `shouldSatisfy` (\s -> abs (s - 1.10) < 1e-6)
          length <$> fixtureRequests primaryFx `shouldReturn` 1
          length <$> fixtureRequests criticFx `shouldReturn` 1

  it "blocks Critic HTTP request before sending when primary turn already reached budget" $
    withSandbox $ \workspace -> do
      let primaryScript =
            [ toolCallCompletion
                [toolCall "call_critic" "critic" (Aeson.object [])]
                (Just (usage 200 50 (Just 1.00)))
            , completion "Should never run turn 2"
            ]
          criticScript =
            [ completionWith "Should never be requested." (Just (usage 100 50 (Just 0.10)))
            ]
      withInferenceFixture primaryScript $ \primaryFx ->
        withInferenceFixture criticScript $ \criticFx -> do
          primaryConn <- either fail pure (mkInferenceConnection InterfaceOpenRouter (fixtureBaseUrl primaryFx) (Just "primary-key"))
          criticConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl criticFx) (Just "critic-key"))
          env0 <- newIOEnvWithPermissions defaultIOEnvPermissions primaryConn "primary/m" workspace False
          let env = env0 {ioCriticPlan = CriticExplicitTarget criticConn "critic-m" Nothing EffortDefaulted Nothing}
              cfg =
                AgentConfig
                  { cfgModel = "primary/m"
                  , cfgSystemPrompt = Just "Stay within budget."
                  , cfgMaxTurns = Just 6
                  , cfgMaxBudgetUsd = Just 1.00
                  , cfgAutoCompactLimit = Nothing
                  }
          (res, history, spent) <-
            foldAgentProgram (ioAlgebra env) (agentLoop cfg allToolDefs [UserMsg "Consult critic"])
          case res of
            AgentBudgetExceeded s lim -> do
              abs (s - 1.00) `shouldSatisfy` (< 1e-6)
              lim `shouldBe` 1.00
            other -> expectationFailure ("Expected AgentBudgetExceeded, got " <> show other)
          spent `shouldSatisfy` (\s -> abs (s - 1.00) < 1e-6)
          length <$> fixtureRequests primaryFx `shouldReturn` 1
          length <$> fixtureRequests criticFx `shouldReturn` 0
          any (\case ToolOutcomeMsg ToolOutcomeError "call_critic" "critic" body -> "Budget exceeded before Critic consultation" `T.isInfixOf` body; _ -> False) history
            `shouldBe` True

  it "blocks second Critic HTTP request in the same turn when first Critic hits budget" $
    withSandbox $ \workspace -> do
      let primaryScript =
            [ toolCallCompletion
                [ toolCall "call_critic_1" "critic" (Aeson.object ["focus" Aeson..= ("first" :: T.Text)])
                , toolCall "call_critic_2" "critic" (Aeson.object ["focus" Aeson..= ("second" :: T.Text)])
                ]
                (Just (usage 200 50 (Just 0.40)))
            , completion "Should never run turn 2"
            ]
          criticScript =
            [ completionWith "First review pushes spend to cap." (Just (usage 200 100 (Just 0.60)))
            , completionWith "Second review must never run." (Just (usage 100 50 (Just 0.10)))
            ]
      withInferenceFixture primaryScript $ \primaryFx ->
        withInferenceFixture criticScript $ \criticFx -> do
          primaryConn <- either fail pure (mkInferenceConnection InterfaceOpenRouter (fixtureBaseUrl primaryFx) (Just "primary-key"))
          criticConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl criticFx) (Just "critic-key"))
          env0 <- newIOEnvWithPermissions defaultIOEnvPermissions primaryConn "primary/m" workspace False
          let env = env0 {ioCriticPlan = CriticExplicitTarget criticConn "critic-m" Nothing EffortDefaulted Nothing}
              cfg =
                AgentConfig
                  { cfgModel = "primary/m"
                  , cfgSystemPrompt = Just "Stay within budget."
                  , cfgMaxTurns = Just 6
                  , cfgMaxBudgetUsd = Just 1.00
                  , cfgAutoCompactLimit = Nothing
                  }
          (res, history, spent) <-
            foldAgentProgram (ioAlgebra env) (agentLoop cfg allToolDefs [UserMsg "Consult critic twice"])
          case res of
            AgentBudgetExceeded s lim -> do
              abs (s - 1.00) `shouldSatisfy` (< 1e-6)
              lim `shouldBe` 1.00
            other -> expectationFailure ("Expected AgentBudgetExceeded, got " <> show other)
          spent `shouldSatisfy` (\s -> abs (s - 1.00) < 1e-6)
          length <$> fixtureRequests primaryFx `shouldReturn` 1
          length <$> fixtureRequests criticFx `shouldReturn` 1
          any (\case ToolMsg "call_critic_1" "critic" body -> "First review pushes spend to cap." `T.isInfixOf` body; _ -> False) history
            `shouldBe` True
          any (\case ToolOutcomeMsg ToolOutcomeError "call_critic_2" "critic" body -> "Budget exceeded before Critic consultation" `T.isInfixOf` body; _ -> False) history
            `shouldBe` True

  it "fails closed on critic HTTP 500 without ever falling back to the primary server" $
    withSandbox $ \workspace -> do
      let primaryScript =
            [ toolCallCompletion
                [toolCall "call_critic" "critic" (Aeson.object ["focus" Aeson..= ("check safety" :: T.Text)])]
                Nothing
            , completion "Handled critic unavailability."
            ]
          criticScript = [reply 500 "critic upstream failure"]
      withInferenceFixture primaryScript $ \primaryFx ->
        withInferenceFixture criticScript $ \criticFx -> do
          primaryConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl primaryFx) (Just "primary-key"))
          criticConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl criticFx) (Just "critic-key"))
          env0 <- newIOEnvWithPermissions defaultIOEnvPermissions primaryConn "primary-m" workspace False
          let env = env0 {ioCriticPlan = CriticExplicitTarget criticConn "critic-m" Nothing EffortDefaulted Nothing}
              cfg =
                AgentConfig
                  { cfgModel = "primary-m"
                  , cfgSystemPrompt = Just "Primary system."
                  , cfgMaxTurns = Just 6
                  , cfgMaxBudgetUsd = Nothing
                  , cfgAutoCompactLimit = Nothing
                  }
          (res, _history, _spent) <-
            foldAgentProgram (ioAlgebra env) (agentLoop cfg allToolDefs [UserMsg "Ask critic"])
          res `shouldBe` AgentCompleted "Handled critic unavailability."
          primaryReqs <- fixtureRequests primaryFx
          length primaryReqs `shouldBe` 2
          not (any (BS.isInfixOf (TE.encodeUtf8 criticSystemPrompt) . crBody) primaryReqs) `shouldBe` True
          case primaryReqs of
            [_, secondReq] ->
              case requestJson secondReq of
                Just pVal2 -> do
                  pVal2 `shouldSatisfy` hasReadToolMessage "call_critic" "Error:"
                  pVal2 `shouldSatisfy` hasReadToolMessage "call_critic" "500"
                Nothing -> expectationFailure "Expected JSON body on primary turn 2"
            _ -> expectationFailure ("Expected 2 primary requests, got " <> show (length primaryReqs))

  it "follows live TUI /model and /effort switches when inheriting and stays pinned when explicit" $
    withSandbox $ \workspace -> do
      let mkCatalog endpoint =
            loadedProviderModels
              [ ModelInfo "model-a" Nothing Nothing (Just [EffortLow, EffortMedium, EffortHigh])
              , ModelInfo "model-b" Nothing Nothing (Just [EffortLow, EffortMedium, EffortHigh])
              ]
              True
              endpoint
          caps = providerCapabilities InterfaceOpenAICompatible
          mkState endpoint model eff =
            (initialTuiState model (Just 4))
              { tsProvider = InterfaceOpenAICompatible
              , tsProviderCaps = caps
              , tsEffort = eff
              , tsModelCatalogs = Map.singleton InterfaceOpenAICompatible (mkCatalog endpoint)
              }
          applyTuiSwitches _ state env targetModel targetEffort = do
            runtime <- newTuiRuntime env "Sys" defaultTuiRuntimeHooks
            let (stAfterModelCmd, modelActions) = updateTui (EvSubmit ("/model " <> targetModel)) state
            modelActions `shouldBe` [ActionSelectModel (ModelTarget InterfaceOpenAICompatible targetModel)]
            stAfterModel <- switchModel runtime stAfterModelCmd (ModelTarget InterfaceOpenAICompatible targetModel)
            envAfterModel <- currentRuntimeEnv runtime
            tsModelName stAfterModel `shouldBe` targetModel
            tsEffort stAfterModel `shouldBe` Nothing
            ioEffortLevel envAfterModel `shouldBe` Nothing
            let (stAfterEffortCmd, effortActions) = updateTui (EvSubmit ("/effort " <> targetEffort)) stAfterModel
            effortActions `shouldBe` [ActionEffort (Just targetEffort)]
            stAfterEffort <- changeEffort runtime stAfterEffortCmd (Just targetEffort)
            envAfterEffort <- currentRuntimeEnv runtime
            pure (envAfterEffort, stAfterEffort)
          inheritScript =
            [ toolCallCompletion [toolCall "c1" "critic" (Aeson.object [])] Nothing
            , completion "Critique A"
            , completion "Done A"
            , toolCallCompletion [toolCall "c2" "critic" (Aeson.object [])] Nothing
            , completion "Critique B"
            , completion "Done B"
            ]
      withInferenceFixture inheritScript $ \fx -> do
        conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx) (Just "key-inherit"))
        env0 <- newIOEnvWithPermissions defaultIOEnvPermissions conn "model-a" workspace False
        let catalog = mkCatalog (icEndpoint conn)
            envA = env0 {ioEffortLevel = Just EffortLow, ioCriticPlan = CriticInheritPrimary Nothing Nothing}
            stA = mkState (icEndpoint conn) "model-a" (Just EffortLow)
        (resA, _, _) <- foldAgentProgram (ioAlgebra envA) (agentLoop (AgentConfig (ioModel envA) (Just "Sys") (Just 4) Nothing Nothing) allToolDefs [UserMsg "Turn A"])
        resA `shouldBe` AgentCompleted "Done A"

        (envB, stB) <- applyTuiSwitches catalog stA envA "model-b" "high"
        tsModelName stB `shouldBe` "model-b"
        tsEffort stB `shouldBe` Just EffortHigh
        (resB, _, _) <- foldAgentProgram (ioAlgebra envB) (agentLoop (AgentConfig (ioModel envB) (Just "Sys") (Just 4) Nothing Nothing) allToolDefs [UserMsg "Turn B"])
        resB `shouldBe` AgentCompleted "Done B"

        reqs <- fixtureRequests fx
        length reqs `shouldBe` 6
        case reqs of
          [_, criticA, _, _, criticB, _] -> do
            (requestJson criticA >>= jsonAt ["model"]) `shouldBe` Just (Aeson.String "model-a")
            (requestJson criticA >>= jsonAt ["reasoning_effort"]) `shouldBe` Just (Aeson.String "low")
            (requestJson criticB >>= jsonAt ["model"]) `shouldBe` Just (Aeson.String "model-b")
            (requestJson criticB >>= jsonAt ["reasoning_effort"]) `shouldBe` Just (Aeson.String "high")
          _ -> expectationFailure ("Expected 6 requests on inheriting server, got " <> show (length reqs))

      let pinnedPrimaryScript =
            [ toolCallCompletion [toolCall "p1" "critic" (Aeson.object [])] Nothing
            , completion "Primary 1 done"
            , toolCallCompletion [toolCall "p2" "critic" (Aeson.object [])] Nothing
            , completion "Primary 2 done"
            ]
      withInferenceFixture pinnedPrimaryScript $ \primaryFx ->
        withInferenceFixture [completion "Pinned critique 1", completion "Pinned critique 2"] $ \pinnedFx -> do
          primaryConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl primaryFx) (Just "p-key"))
          pinnedConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl pinnedFx) (Just "pinned-key"))
          env10 <- newIOEnvWithPermissions defaultIOEnvPermissions primaryConn "model-a" workspace False
          let pinnedCatalog = mkCatalog (icEndpoint primaryConn)
              pinnedPlan = CriticExplicitTarget pinnedConn "pinned-critic" (Just EffortMedium) EffortExplicit Nothing
              env1 = env10 {ioEffortLevel = Just EffortLow, ioCriticPlan = pinnedPlan}
              st1 = mkState (icEndpoint primaryConn) "model-a" (Just EffortLow)
          (r1, _, _) <- foldAgentProgram (ioAlgebra env1) (agentLoop (AgentConfig (ioModel env1) (Just "Sys") (Just 4) Nothing Nothing) allToolDefs [UserMsg "First"])
          (env2, st2) <- applyTuiSwitches pinnedCatalog st1 env1 "model-b" "high"
          tsModelName st2 `shouldBe` "model-b"
          tsEffort st2 `shouldBe` Just EffortHigh
          (r2, _, _) <- foldAgentProgram (ioAlgebra env2) (agentLoop (AgentConfig (ioModel env2) (Just "Sys") (Just 4) Nothing Nothing) allToolDefs [UserMsg "Second"])
          r1 `shouldBe` AgentCompleted "Primary 1 done"
          r2 `shouldBe` AgentCompleted "Primary 2 done"
          pinnedReqs <- fixtureRequests pinnedFx
          length pinnedReqs `shouldBe` 2
          map (requestJson >=> jsonAt ["model"]) pinnedReqs `shouldBe` replicate 2 (Just (Aeson.String "pinned-critic"))
          map (requestJson >=> jsonAt ["reasoning_effort"]) pinnedReqs `shouldBe` replicate 2 (Just (Aeson.String "medium"))

  it "enforces exact decimal USD budget ($0.70 + $0.10 against $0.80) with zero extra Critic wire requests" $
    withSandbox $ \workspace -> do
      let primaryScript =
            [ toolCallCompletion
                [ toolCall "call_dec_1" "critic" (Aeson.object ["focus" Aeson..= ("first" :: T.Text)])
                , toolCall "call_dec_2" "critic" (Aeson.object ["focus" Aeson..= ("second" :: T.Text)])
                ]
                (Just (usage 100 50 (Just 0.70)))
            , completion "Should never run turn 2"
            ]
          criticScript =
            [ completionWith "First review reaches exact $0.80 cap." (Just (usage 50 25 (Just 0.10)))
            , completionWith "Second review must never hit the wire." (Just (usage 50 25 (Just 0.10)))
            ]
      withInferenceFixture primaryScript $ \primaryFx ->
        withInferenceFixture criticScript $ \criticFx -> do
          primaryConn <- either fail pure (mkInferenceConnection InterfaceOpenRouter (fixtureBaseUrl primaryFx) (Just "primary-key"))
          criticConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl criticFx) (Just "critic-key"))
          env0 <- newIOEnvWithPermissions defaultIOEnvPermissions primaryConn "primary/m" workspace False
          let env = env0 {ioCriticPlan = CriticExplicitTarget criticConn "critic-m" Nothing EffortDefaulted Nothing}
              cfg =
                AgentConfig
                  { cfgModel = "primary/m"
                  , cfgSystemPrompt = Just "Exact decimal cap."
                  , cfgMaxTurns = Just 6
                  , cfgMaxBudgetUsd = Just 0.80
                  , cfgAutoCompactLimit = Nothing
                  }
          (res, history, spent) <-
            foldAgentProgram (ioAlgebra env) (agentLoop cfg allToolDefs [UserMsg "Check $0.80 decimal boundary"])
          case res of
            AgentBudgetExceeded s lim -> do
              abs (s - 0.80) `shouldSatisfy` (< 1e-9)
              lim `shouldBe` 0.80
            other -> expectationFailure ("Expected AgentBudgetExceeded at exact $0.80, got " <> show other)
          abs (spent - 0.80) `shouldSatisfy` (< 1e-9)
          length <$> fixtureRequests primaryFx `shouldReturn` 1
          length <$> fixtureRequests criticFx `shouldReturn` 1
          any (\case ToolMsg "call_dec_1" "critic" body -> "First review reaches exact $0.80 cap." `T.isInfixOf` body; _ -> False) history
            `shouldBe` True
          any (\case ToolOutcomeMsg ToolOutcomeError "call_dec_2" "critic" body -> "Budget exceeded before Critic consultation" `T.isInfixOf` body; _ -> False) history
            `shouldBe` True

  it "validates ChatGPT catalog compatibility on TUI switch and routes inheriting Critic across live provider switch" $
    withSandbox $ \workspace -> do
      chatGptConn <- either fail pure (mkInferenceConnection InterfaceChatGPT openAIBaseUrl Nothing)
      let chatGptCatalog =
            loadedProviderModels
              [ ModelInfo "gpt-5" Nothing Nothing (Just [EffortLow, EffortMedium, EffortHigh])
              , ModelInfo "gpt-5-mini" Nothing Nothing (Just [EffortLow, EffortMedium])
              ]
              True
              (icEndpoint chatGptConn)
      validateCriticAgainstCatalog InterfaceChatGPT chatGptConn "gpt-5" (CriticInheritPrimary (Just "missing-model") Nothing) chatGptCatalog
        `shouldBe` Left "Critic model override is not available for this ChatGPT plan."
      validateCriticAgainstCatalog InterfaceChatGPT chatGptConn "gpt-5" (CriticInheritPrimary (Just "gpt-5-mini") (Just (Just EffortXHigh))) chatGptCatalog
        `shouldSatisfy` either ("xhigh" `T.isInfixOf`) (const False)
      validateCriticAgainstCatalog InterfaceChatGPT chatGptConn "gpt-5" (CriticInheritPrimary (Just "gpt-5-mini") (Just (Just EffortMedium))) chatGptCatalog
        `shouldBe` Right ()
      validateCriticAgainstCatalog InterfaceChatGPT chatGptConn "gpt-5" (CriticInheritPrimary (Just "gpt-5-mini") Nothing) chatGptCatalog
        `shouldBe` Right ()
      validateCriticAgainstCatalog InterfaceChatGPT chatGptConn "gpt-5" (CriticInheritPrimary (Just "gpt-5-mini") (Just (Just EffortHigh))) chatGptCatalog
        `shouldBe` Left "Critic model gpt-5-mini does not support effort high."

      let compatScript =
            [ toolCallCompletion [toolCall "c_compat" "critic" (Aeson.object [])] Nothing
            , completion "Compat critic review"
            , completion "Compat done"
            ]
          orScript =
            [ reply 200 "{\"data\":[{\"id\":\"openrouter/model\"}]}"
            , toolCallCompletion [toolCall "c_or" "critic" (Aeson.object [])] Nothing
            , completion "OpenRouter critic review"
            , completion "OpenRouter done"
            ]
      withInferenceFixture compatScript $ \compatFx ->
        withInferenceFixture orScript $ \orFx -> do
          compatConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl compatFx) (Just "compat-key"))
          orConn <- either fail pure (mkInferenceConnection InterfaceOpenRouter (fixtureBaseUrl orFx) (Just "or-key"))
          envCompat0 <- newIOEnvWithPermissions defaultIOEnvPermissions compatConn "compat-model" workspace False
          envOr0 <- newIOEnvWithPermissions defaultIOEnvPermissions orConn "openrouter/model" workspace False
          let inheritPlan = CriticInheritPrimary Nothing Nothing
              envCompat = envCompat0 {ioEffortLevel = Just EffortLow, ioCriticPlan = inheritPlan}
              st0 =
                (initialTuiState "compat-model" (Just 4))
                  { tsProvider = InterfaceOpenAICompatible
                  , tsProviderCaps = providerCapabilities InterfaceOpenAICompatible
                  , tsEffort = Just EffortLow
                  }
          (r1, _, _) <- foldAgentProgram (ioAlgebra envCompat)
            (agentLoop (AgentConfig (ioModel envCompat) (Just "Sys") (Just 4) Nothing Nothing) allToolDefs [UserMsg "Before switch"])
          r1 `shouldBe` AgentCompleted "Compat done"

          let orCatalog = loadedProviderModels [ModelInfo "openrouter/model" Nothing Nothing Nothing] True (icEndpoint orConn)
          validateCriticAgainstCatalog InterfaceOpenRouter orConn "openrouter/model" inheritPlan orCatalog `shouldBe` Right ()
          runtime <- newTuiRuntime envCompat "Sys" defaultTuiRuntimeHooks
            { trhResolveTarget = Just $ \_ -> pure (Right (envOr0 {ioCriticPlan = inheritPlan}))
            }
          stSwitched <- switchModel runtime st0 { tsModelCatalogs = Map.singleton InterfaceOpenRouter orCatalog }
            (ModelTarget InterfaceOpenRouter "openrouter/model")
          envOr <- currentRuntimeEnv runtime
          tsProvider stSwitched `shouldBe` InterfaceOpenRouter
          tsModelName stSwitched `shouldBe` "openrouter/model"
          (r2, _, _) <- foldAgentProgram (ioAlgebra envOr)
            (agentLoop (AgentConfig (ioModel envOr) (Just "Sys") (Just 4) Nothing Nothing) allToolDefs [UserMsg "After switch"])
          r2 `shouldBe` AgentCompleted "OpenRouter done"

          compatReqs <- fixtureRequests compatFx
          orReqs <- fixtureRequests orFx
          length compatReqs `shouldBe` 3
          let orChatReqs = filter (\req -> "/chat/completions" `BC.isSuffixOf` crPath req) orReqs
          length orChatReqs `shouldBe` 3
          case (compatReqs, orChatReqs) of
            ([_, compatCritic, _], [_, orCritic, _]) -> do
              requestHeader "authorization" compatCritic `shouldBe` Just "Bearer compat-key"
              requestHeader "authorization" orCritic `shouldBe` Just "Bearer or-key"
              (requestJson orCritic >>= jsonAt ["model"]) `shouldBe` Just (Aeson.String "openrouter/model")
            _ -> expectationFailure "Expected 3 chat requests on each provider fixture"

  it "preserves uncompacted history across multiple TUI submissions and honors ctContextWindow over loopback HTTP" $
    withSandbox $ \workspace -> do
      let earlyMarker = "SUBMISSION-1-UNIQUE-EVIDENCE-99"
          bigEarly = T.replicate 2000 "x" <> earlyMarker <> T.replicate 2000 "y"
          files =
            [ ("early.txt", bigEarly)
            , ("f2.txt", "file-2")
            , ("f3.txt", "file-3")
            , ("f4.txt", "file-4")
            , ("f5.txt", "file-5")
            , ("f6.txt", "file-6")
            ]
      mapM_ (\(name, content) -> writeWorkspaceFile workspace name content) files
      let readStep cid name =
            toolCallCompletion
              [toolCall cid "read_file" (Aeson.object ["path" Aeson..= (name :: T.Text)])]
              (Just (usage 900 200 Nothing))
          sub1Script =
            [ readStep "r1" "early.txt"
            , readStep "r2" "f2.txt"
            , readStep "r3" "f3.txt"
            , readStep "r4" "f4.txt"
            , readStep "r5" "f5.txt"
            , readStep "r6" "f6.txt"
            , completion "Submission 1 done"
            ]
          sub2Script =
            [ toolCallCompletion [toolCall "c_sub2" "critic" (Aeson.object ["focus" Aeson..= ("verify submission 1" :: T.Text)])] Nothing
            , completion "Submission 2 done"
            ]
          criticScript =
            [ completion "Critic verified submission 1 evidence."
            , completion "Small context review."
            ]
      withInferenceFixture (sub1Script ++ sub2Script) $ \primaryFx ->
        withInferenceFixture criticScript $ \criticFx -> do
          primaryConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl primaryFx) (Just "p-key"))
          criticConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl criticFx) (Just "c-key"))
          env0 <- newIOEnvWithPermissions defaultIOEnvPermissions primaryConn "primary-m" workspace False
          let env = env0 {ioCriticPlan = CriticExplicitTarget criticConn "critic-m" Nothing EffortDefaulted Nothing}
              cfg = AgentConfig "primary-m" (Just "Sys") (Just 12) Nothing (Just 1000)
              st0 = initialTuiState "primary-m" (Just 12)
              (stSub1Start, _) = updateTui (EvSubmit "Inspect early.txt in submission 1") st0
          sub1ResultRef <- newIORef Nothing
          runAgentWorkerWithCriticHistory StandardTools (ioAlgebra env) cfg "Inspect early.txt in submission 1"
            (tsConversation stSub1Start) (tsCriticHistory stSub1Start)
            (\mHists ev -> writeIORef sub1ResultRef (Just (mHists, ev)))
          Just (mHists1, ev1) <- readIORef sub1ResultRef
          ev1 `shouldBe` EvDone "Submission 1 done"
          let (stSub1Done, _) = updateTui (EvWorker 1 (WorkerFinished mHists1 ev1)) stSub1Start
              hasMarker = any (\case ToolMsg _ "read_file" body -> earlyMarker `T.isInfixOf` body; _ -> False)
          hasMarker (tsConversation stSub1Done) `shouldBe` False
          hasMarker (tsCriticHistory stSub1Done) `shouldBe` True

          let (stSub2Start, _) = updateTui (EvSubmit "Now consult critic in submission 2") stSub1Done
          sub2ResultRef <- newIORef Nothing
          runAgentWorkerWithCriticHistory StandardTools (ioAlgebra env) cfg "Now consult critic in submission 2"
            (tsConversation stSub2Start) (tsCriticHistory stSub2Start)
            (\mHists ev -> writeIORef sub2ResultRef (Just (mHists, ev)))
          Just (mHists2, ev2) <- readIORef sub2ResultRef
          ev2 `shouldBe` EvDone "Submission 2 done"
          let (stSub2Done, _) = updateTui (EvWorker 2 (WorkerFinished mHists2 ev2)) stSub2Start
          hasMarker (tsCriticHistory stSub2Done) `shouldBe` True

          criticReqs <- fixtureRequests criticFx
          length criticReqs `shouldBe` 1
          case criticReqs of
            [cReq] ->
              case requestJson cReq >>= lookup "user" . extractMessageContents of
                Just prompt -> prompt `shouldSatisfy` (earlyMarker `T.isInfixOf`)
                Nothing -> expectationFailure "Expected user prompt in Critic request"
            _ -> expectationFailure "Expected 1 critic request"

          let smallWindowEnv = env0 {ioCriticPlan = CriticExplicitTarget criticConn "critic-m" Nothing EffortDefaulted (Just 200)}
          criticRes <- interpConsultCritic (ioAlgebra smallWindowEnv) Nothing
            [ UserMsg (T.replicate 1000 "a")
            , UserMsg "RECENT-TAIL-SENTINEL"
            ]
          case criticRes of
            CriticFeedback{} -> do
              reqsAfter <- fixtureRequests criticFx
              case drop 1 reqsAfter of
                [smallReq] ->
                  case requestJson smallReq >>= lookup "user" . extractMessageContents of
                    Just prompt -> do
                      T.length prompt `shouldSatisfy` (< 800)
                      prompt `shouldSatisfy` ("RECENT-TAIL-SENTINEL" `T.isInfixOf`)
                    Nothing -> expectationFailure "Expected user prompt on small-window critic request"
                _ -> expectationFailure "Expected 2nd critic request"
            other -> expectationFailure ("Expected CriticFeedback, got " <> show other)

  it "redacts the Critic bearer key if the Critic server echoes it in a successful reply" $
    withSandbox $ \workspace -> do
      let criticSecret = "sk-critic-echo-secret-987654321"
          primaryScript =
            [ toolCallCompletion [toolCall "c_redact" "critic" (Aeson.object [])] Nothing
            , completion "Incorporated redacted critique."
            ]
          criticScript =
            [ completion ("Echoed auth " <> criticSecret <> " inside successful critique.")
            ]
      withInferenceFixture primaryScript $ \primaryFx ->
        withInferenceFixture criticScript $ \criticFx -> do
          primaryConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl primaryFx) (Just "primary-key-only"))
          criticConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl criticFx) (Just criticSecret))
          env0 <- newIOEnvWithPermissions defaultIOEnvPermissions primaryConn "primary-m" workspace False
          let env = env0 {ioCriticPlan = CriticExplicitTarget criticConn "critic-m" Nothing EffortDefaulted Nothing}
              cfg = AgentConfig "primary-m" (Just "Sys") (Just 4) Nothing Nothing
          (res, history, _) <- foldAgentProgram (ioAlgebra env)
            (agentLoop cfg allToolDefs [UserMsg "Run review"])
          res `shouldBe` AgentCompleted "Incorporated redacted critique."
          let toolBodies = [body | ToolMsg "c_redact" "critic" body <- history]
          length toolBodies `shouldBe` 1
          forM_ toolBodies $ \body -> do
            body `shouldNotSatisfy` (criticSecret `T.isInfixOf`)
            body `shouldSatisfy` ("[REDACTED]" `T.isInfixOf`)
          let persisted = Aeson.encode history
          LBS.toStrict persisted `shouldNotSatisfy` (TE.encodeUtf8 criticSecret `BS.isInfixOf`)
          primaryReqs <- fixtureRequests primaryFx
          case primaryReqs of
            [_, turn2Req] -> do
              let turn2Body = TE.decodeUtf8 (crBody turn2Req)
              turn2Body `shouldNotSatisfy` (criticSecret `T.isInfixOf`)
              turn2Body `shouldSatisfy` ("[REDACTED]" `T.isInfixOf`)
            _ -> expectationFailure ("Expected 2 primary requests, got " <> show (length primaryReqs))

  it "redacts the primary API key if the primary server echoes it in content, tool metadata, and tool arguments" $
    withSandbox $ \workspace -> do
      let primarySecret = "primary-secret-key"
          primaryEchoTurn1 = reply 200 $ Aeson.encode $ Aeson.object
            [ "choices" Aeson..=
                [ Aeson.object
                    [ "message" Aeson..= Aeson.object
                        [ "role" Aeson..= ("assistant" :: T.Text)
                        , "content" Aeson..= ("Primary echoed " <> primarySecret <> " before critic call.")
                        , "tool_calls" Aeson..=
                            [ toolCall ("c_primary_" <> primarySecret) "critic"
                                (Aeson.object ["focus" Aeson..= ("Check " <> primarySecret <> " handling")])
                            , toolCall ("c_meta_" <> primarySecret) ("tool_" <> primarySecret)
                                (Aeson.object ["arg" Aeson..= primarySecret])
                            ]
                        ]
                    , "finish_reason" Aeson..= ("tool_calls" :: T.Text)
                    ]
                ]
            ]
          primaryScript =
            [ primaryEchoTurn1
            , completion ("Final reply also echoed " <> primarySecret <> ".")
            ]
          criticScript =
            [ completion "Critic verified redacted transcript."
            ]
      withInferenceFixture primaryScript $ \primaryFx ->
        withInferenceFixture criticScript $ \criticFx -> do
          primaryConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl primaryFx) (Just primarySecret))
          criticConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl criticFx) (Just "critic-only-key"))
          env0 <- newIOEnvWithPermissions defaultIOEnvPermissions primaryConn "primary-m" workspace False
          let env = env0 {ioCriticPlan = CriticExplicitTarget criticConn "critic-m" Nothing EffortDefaulted Nothing}
              cfg = AgentConfig "primary-m" (Just "Sys") (Just 4) Nothing Nothing
          (res, history, _) <- foldAgentProgram (ioAlgebra env)
            (agentLoop cfg allToolDefs [UserMsg "Run review"])
          res `shouldBe` AgentCompleted "Final reply also echoed [REDACTED]."
          let persisted = Aeson.encode history
          LBS.toStrict persisted `shouldNotSatisfy` (TE.encodeUtf8 primarySecret `BS.isInfixOf`)
          let assistantCalls = [tc | AssistantMsg _ tcs <- history, tc <- tcs]
          map callId assistantCalls `shouldBe` ["c_primary_[REDACTED]", "c_meta_[REDACTED]"]
          map functionName assistantCalls `shouldBe` ["critic", "tool_[REDACTED]"]
          let toolBodies = [body | ToolMsg "c_primary_[REDACTED]" "critic" body <- history]
          length toolBodies `shouldBe` 1
          forM_ toolBodies $ \body ->
            body `shouldNotSatisfy` (primarySecret `T.isInfixOf`)
          criticReqs <- fixtureRequests criticFx
          case criticReqs of
            [criticReq] -> do
              let criticBody = TE.decodeUtf8 (crBody criticReq)
              criticBody `shouldNotSatisfy` (primarySecret `T.isInfixOf`)
              criticBody `shouldSatisfy` ("[REDACTED]" `T.isInfixOf`)
              criticBody `shouldSatisfy` ("tool_[REDACTED]" `T.isInfixOf`)
            other -> expectationFailure ("Expected 1 critic request, got " <> show (length other))

  it "preserves billed usage in telemetry, spend, and /cost when primary fails with finish_reason=error" $
    withSandbox $ \workspace -> do
      let errorCompletionBody = Aeson.encode $ Aeson.object
            [ "choices" Aeson..=
                [ Aeson.object
                    [ "message" Aeson..= Aeson.object
                        [ "role" Aeson..= ("assistant" :: T.Text)
                        , "content" Aeson..= ("partial text that must never be accepted as success" :: T.Text)
                        ]
                    , "finish_reason" Aeson..= ("error" :: T.Text)
                    ]
                ]
            , "usage" Aeson..= Aeson.object
                [ "prompt_tokens" Aeson..= (100 :: Int)
                , "completion_tokens" Aeson..= (20 :: Int)
                , "total_tokens" Aeson..= (120 :: Int)
                , "total_cost" Aeson..= (0.45 :: Double)
                ]
            ]
          telemetryPath = workspace </> "primary-error-usage.jsonl"
      withInferenceFixture [reply 200 errorCompletionBody] $ \primaryFx -> do
        primaryConn <- either fail pure (mkInferenceConnection InterfaceOpenRouter (fixtureBaseUrl primaryFx) (Just "primary-key"))
        sink <- newUsageTelemetrySink telemetryPath
        env0 <- newIOEnvWithPermissions defaultIOEnvPermissions primaryConn "primary/m" workspace False
        eventsRef <- newIORef []
        let env = env0 {ioUsageTelemetry = Just sink}
            recordEv ev = atomicModifyIORef' eventsRef (\evs -> (evs ++ [ev], ()))
            cfg = AgentConfig "primary/m" (Just "Sys") (Just 4) Nothing Nothing
        (res, finalHistory, finalSpent) <- foldAgentProgram (ioAlgebraWithLog recordEv env)
          (agentLoop cfg allToolDefs [UserMsg "Trigger primary error with usage"])
        case res of
          AgentFailed err -> err `shouldSatisfy` ("finish_reason=error" `T.isInfixOf`)
          other -> expectationFailure ("Expected AgentFailed on finish_reason=error, got " <> show other)
        abs (finalSpent - 0.45) `shouldSatisfy` (< 1e-9)

        Right (dest, _) <- resolveSessionLoad workspace SessionNone
        saved <- saveRunSession dest "sess-primary-err-spend" primaryConn "primary/m" Nothing finalSpent Nothing finalHistory
        saved `shouldBe` True
        reloaded <- loadWorkspaceSession workspace "sess-primary-err-spend"
        case reloaded of
          Just (info, _) -> abs (siCostUsd info - 0.45) `shouldSatisfy` (< 1e-9)
          Nothing -> expectationFailure "Expected headless session with failed primary spend to persist"

        rawLines <- filter (not . BS.null) . BC.lines <$> BS.readFile telemetryPath
        recs <- traverse (either fail pure . Aeson.eitherDecodeStrict) rawLines :: IO [UsageTelemetryRecord]
        case recs of
          [TelemetryRequest{..}] -> do
            utrCategory `shouldBe` CategoryMain
            utrPromptTokens `shouldBe` 100
            utrCompletionTokens `shouldBe` 20
            utrTotalTokens `shouldBe` 120
            utrCostUsd `shouldBe` Just 0.45
          other -> expectationFailure ("Expected 1 main TelemetryRequest, got " <> show other)

        emitted <- readIORef eventsRef
        length [u | EvPrimaryErrorUsage u <- emitted] `shouldBe` 1
        let (stStarted, _) = updateTui (EvSubmit "Trigger primary error with usage") (initialTuiState "primary/m" (Just 4))
            stMid = foldl (\st ev -> fst (updateTui (EvWorker 1 (WorkerAgent ev)) st)) stStarted emitted
            (stAfter, _) = updateTui (EvWorker 1 (WorkerFinished Nothing (EvError "finish_reason=error"))) stMid
            (stCost, _) = updateTui (EvSubmit "/cost") stAfter
            notices = [n | TiNotice n <- transcriptItems (tsTranscript stCost)]
        abs (tsIncurredSpendUsd stAfter - 0.45) `shouldSatisfy` (< 1e-9)
        stuTotalCost (tsDisplayedSessionTokens stAfter) `shouldBe` Just 0.45
        any ("$0.4500" `T.isInfixOf`) notices `shouldBe` True

        shouldPersistTransition False False stMid stAfter `shouldBe` True
        slotRef <- newIORef (TuiSessionSlot "tui-sess-1" Nothing 0 (primaryConn, "primary/m", Nothing))
        routeRef <- newIORef (newHachRoute env "Sys")
        saveTuiSessionSlot dest slotRef saveRunSession stAfter
        reloadedTui1 <- loadWorkspaceSession workspace "tui-sess-1"
        case reloadedTui1 of
          Just (info, _) -> abs (siCostUsd info - 0.45) `shouldSatisfy` (< 1e-9)
          Nothing -> expectationFailure "Expected TUI session slot with failed primary spend to persist"

        let (stCleared, _) = updateTui (EvSubmit "/clear") stAfter
        rotateErr <- rotateTuiSession dest slotRef routeRef stAfter
        rotateErr `shouldBe` Nothing
        rotatedSlot <- readIORef slotRef
        let clearedSid = ssId rotatedSlot
        clearedSid `shouldNotBe` "tui-sess-1"
        abs (ssSpendBaselineUsd rotatedSlot - 0.45) `shouldSatisfy` (< 1e-9)

        let delayedPrimaryErr = EvWorker 1 (WorkerAgent (EvPrimaryErrorUsage (TokenUsage 50 10 60 0 (Just 0.30))))
            delayedCritic = EvWorker 1 (WorkerAgent (EvCriticUsage "openai-compatible" "critic-m" (TokenUsage 40 20 60 0 (Just 0.20))))
            (stAfterStale1, _) = updateTui delayedPrimaryErr stCleared
            (stAfterStale2, _) = updateTui delayedCritic stAfterStale1
        abs (tsIncurredSpendUsd stAfterStale2 - 0.45) `shouldSatisfy` (< 1e-9)
        stuTotalCost (tsDisplayedSessionTokens stAfterStale2) `shouldBe` Just 0.45
        shouldPersistTransition False False stCleared stAfterStale2 `shouldBe` False
        saveTuiSessionSlot dest slotRef saveRunSession stAfterStale2
        loadWorkspaceSession workspace clearedSid `shouldReturn` Nothing

        let (stRun2Start, _) = updateTui (EvSubmit "Second session prompt") stAfterStale2
            (stRun2Usage, _) = updateTui (EvWorker 2 (WorkerAgent (EvPrimaryErrorUsage (TokenUsage 20 5 25 0 (Just 0.15))))) stRun2Start
            (stRun2Done, _) = updateTui (EvWorker 2 (WorkerFinished Nothing (EvError "finish_reason=error"))) stRun2Usage
        shouldPersistTransition False False stRun2Usage stRun2Done `shouldBe` True
        saveTuiSessionSlot dest slotRef saveRunSession stRun2Done
        reloadedTui2 <- loadWorkspaceSession workspace clearedSid
        case reloadedTui2 of
          Just (info, _) -> abs (siCostUsd info - 0.15) `shouldSatisfy` (< 1e-9)
          Nothing -> expectationFailure "Expected second TUI session to persist its own failed spend only"
        reloadedTui1After <- loadWorkspaceSession workspace "tui-sess-1"
        case reloadedTui1After of
          Just (info, _) -> abs (siCostUsd info - 0.45) `shouldSatisfy` (< 1e-9)
          Nothing -> expectationFailure "Expected first TUI session spend to remain intact"
