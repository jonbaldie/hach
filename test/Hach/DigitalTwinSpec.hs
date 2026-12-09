{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Hach.DigitalTwinSpec (spec) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Hach.Antigravity.Protocol
  ( AcpIncoming (..)
  , AcpPermissionRequest (..)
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
  , initialGoalState
  )
import Network.HTTP.Client
  ( Request (..)
  , RequestBody (..)
  , parseRequest
  , responseBody
  , responseStatus
  )
import Network.HTTP.Types (statusCode)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec = describe "Digital twin end-to-end verification" $ do
  openAiHttpTwinSpec
  chatGptSseTwinSpec
  acpProtocolTwinSpec
  pureWorldTwinSpec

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
        all (maybe False (const True) . requestJson) reqs `shouldBe` True

chatGptSseTwinSpec :: Spec
chatGptSseTwinSpec = describe "ChatGPT Responses SSE digital twin" $ do
  it "streams SSE events over loopback HTTP and assembles text, tool calls, and usage" $ do
    let sseBody =
          LBS.fromStrict $
            BS.concat
              [ "event: response.output_text.delta\r\n"
              , "data: {\"type\":\"response.output_text.delta\",\"delta\":\"Checking \"}\r\n\r\n"
              , "event: response.completed\r\n"
              , "data: {\"type\":\"response.completed\",\"response\":{\"status\":\"completed\",\"output\":["
              , "{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"Checking workspace.\"}]},"
              , "{\"type\":\"function_call\",\"status\":\"completed\",\"id\":\"fc_1\",\"call_id\":\"call_twin\",\"namespace\":\"hach\",\"name\":\"read_file\",\"arguments\":\"{\\\"path\\\":\\\"README.md\\\"}\"}"
              , "],\"usage\":{\"input_tokens\":14,\"output_tokens\":6,\"total_tokens\":20,\"input_tokens_details\":{\"cached_tokens\":4}}}}\r\n\r\n"
              ]
        script =
          [ Reply 200 [("Content-Type", "text/event-stream")] sseBody
          ]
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
        Right parsed ->
          parsed
            `shouldBe` Right
              ( AssistantResponse
                  (Just "Checking workspace.")
                  [ToolCall "call_twin" "read_file" "{\"path\":\"README.md\"}"]
                  (Just (TokenUsage 14 6 20 4 Nothing))
              )
        Left (err, _) -> expectationFailure ("Unexpected transport failure: " <> show err)
      reqs <- fixtureRequests fx
      length reqs `shouldBe` 1

  it "surfaces terminal mid-stream SSE failure without retrying as success" $ do
    let failBody =
          LBS.fromStrict $
            BS.concat
              [ "data: {\"type\":\"response.in_progress\"}\n\n"
              , "data: {\"type\":\"response.failed\",\"response\":{\"error\":{\"code\":\"insufficient_quota\",\"message\":\"quota reached\"}}}\n\n"
              ]
    withInferenceFixture [Reply 200 [("Content-Type", "text/event-stream")] failBody] $ \fx -> do
      mgr <- newInferenceManager
      req0 <- parseRequest (T.unpack (fixtureRoot fx <> "/v1/responses"))
      let req = req0 {method = "POST"}
      res <-
        withInferenceResponseCounting
          [pure True]
          Nothing
          req
          mgr
          (\resp -> readResponsesStream (responseBody resp))
      case res of
        Right (Left (msg, _)) -> msg `shouldSatisfy` (not . T.null)
        other -> expectationFailure ("Expected SSE failure, got " <> show other)

acpProtocolTwinSpec :: Spec
acpProtocolTwinSpec = describe "Antigravity ACP wire digital twin" $ do
  it "round-trips initialize, session/new, session/prompt, and permission selection frames" $ do
    let wireFrames =
          [ encodeInitialize (RpcInt 1)
          , encodeSessionNew (RpcInt 2) "/tmp/workspace"
          , encodeSessionPrompt (RpcInt 3) "sess-twin" "Run checks"
          , encodePermissionSelected (RpcInt 9) "opt-allow-once"
          ]
    map (Aeson.decode . Aeson.encode) wireFrames `shouldBe` map Just wireFrames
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

pureWorldTwinSpec :: Spec
pureWorldTwinSpec = describe "Pure agent algebra digital twin" $ do
  it "converges a /goal loop across a tool turn, a not-yet-met check, and an achieved verdict" $ do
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
                , \_ _ -> GoalEvaluation GoalMet "Verified all checks pass" Nothing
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
    mockEvents finalEnv `shouldSatisfy` any (\e -> case e of EvToolCall "read_file" _ -> True; _ -> False)
