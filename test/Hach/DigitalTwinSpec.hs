{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Hach.DigitalTwinSpec (spec) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.Async (link, wait, withAsync)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO, writeTVar)
import Control.Exception (finally, try)
import Control.Monad (void)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as LBS
import Data.IORef (atomicModifyIORef', newIORef)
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
import Hach.Core (agentLoop, foldAgentProgram, goalLoopFrom)
import Hach.Inference
  ( InferenceInterface (..)
  , mkInferenceConnection
  , newInferenceManager
  )
import Hach.Inference.Retry (withInferenceResponseCounting)
import Hach.InferenceFixture
  ( CapturedRequest (..)
  , FixtureReply (..)
  , completion
  , fixtureBaseUrl
  , fixtureRequests
  , fixtureRoot
  , requestJson
  , toolCall
  , toolCallCompletion
  , usage
  , withInferenceFixture
  , withSandbox
  , writeWorkspaceFile
  )
import Hach.Interpreter.IO
  ( IOEnv (..)
  , IOEnvPermissions (..)
  , defaultIOEnvPermissions
  , ioAlgebra
  , newIOEnvWithPermissions
  )
import Hach.Interpreter.Pure (MockEnv (..), emptyMockEnv, runPure)
import Hach.Tools (allToolDefs)
import Hach.Types
  ( AgentConfig (..)
  , AgentEvent (..)
  , AgentResult (..)
  , AssistantResponse (..)
  , EffortLevel (..)
  , GoalEvaluation (..)
  , GoalState (..)
  , GoalStatus (..)
  , GoalVerdict (..)
  , Message (..)
  , PermissionMode (..)
  , TokenUsage (..)
  , ToolCall (..)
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
