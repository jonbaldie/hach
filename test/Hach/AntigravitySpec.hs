{-# LANGUAGE OverloadedStrings #-}

module Hach.AntigravitySpec (spec) where

import Hach.Antigravity.ACP
import Hach.Antigravity.Protocol
import Hach.Antigravity.Runner
import Hach.ExecutableFixture (HachResult(..), HachRun(..), hachExecutable, hachRun, runHach)
import Hach.Inference
import Hach.InferenceFixture (CapturedRequest(..), completion, replyJson, fixtureBaseUrl, fixtureRequests, sandboxEnvironment, sandboxSessionsDir, withInferenceFixture, withSandbox, writeWorkspaceFile)
import Hach.Interpreter.IO (IOEnv(..), IOEnvPermissions(..), newIOEnvWithPermissions, defaultIOEnvPermissions, setIOPermissionMode)
import Hach.Sessions (defaultSessionsDir, listSessions, loadSession, saveSession, loadSessionAcpId, resolveSessionLoad, saveSessionAcpId, SessionTarget(..))
import Hach.TUI.State (handleAgentEvent)
import Hach.TUI.Types (ToolCard(..), ToolLifecycle(..), Transcript(..), TranscriptItem(..), TuiState(tsTranscript), initialTuiState, transcriptItems)
import Hach.Types
import Control.Concurrent (MVar, newEmptyMVar, putMVar, takeMVar, threadDelay, tryPutMVar)
import Control.Concurrent.Async (async, link, mapConcurrently_, wait, withAsync)
import Control.Concurrent.STM (STM, TVar, atomically, newTVarIO, readTVar, readTVarIO, retry, writeTVar)
import qualified Control.Exception as Ex
import Control.Exception (SomeException, bracket)
import Control.Monad (forM_, unless, void, when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Bits ((.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as LBS
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Maybe (isJust)
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import System.Directory (canonicalizePath, doesFileExist, getPermissions, removeFile, setOwnerExecutable, setPermissions)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode(..))
import System.FilePath ((</>), takeDirectory)
import System.IO (BufferMode(LineBuffering, NoBuffering), Handle, hClose, hFlush, hSetBinaryMode, hSetBuffering)
import System.IO.Error (isDoesNotExistError, isEOFError)
import System.Posix.Files (fileMode, getFileStatus)
import System.Posix.IO (OpenMode(WriteOnly), cloexec, creat, defaultFileFlags, fdToHandle, openFd, trunc)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Posix.Terminal (openPseudoTerminal)
import System.Posix.Types (ProcessID)
import System.Process (CreateProcess(..), StdStream(UseHandle), createPipe, createProcess, getProcessExitCode, proc, readProcessWithExitCode, terminateProcess)
import System.Timeout (timeout)
import Text.Read (readMaybe)
import Test.Hspec

spec :: Spec
spec = describe "Hach.Antigravity" $ do
  inferenceCapabilitiesSpec
  sidecarPersistenceSpec
  protocolSpec
  acpTransportSpec
  runnerSpec
  cliAndTuiAcceptanceSpec

inferenceCapabilitiesSpec :: Spec
inferenceCapabilitiesSpec = describe "Inference interface and capabilities" $ do
  it "parses antigravity and lists all supported providers on error" $ do
    parseInferenceInterface "antigravity" `shouldBe` Right InterfaceAntigravity
    parseInferenceInterface "  antigravity  " `shouldBe` Right InterfaceAntigravity
    interfaceName InterfaceAntigravity `shouldBe` "antigravity"
    interfaceLabel InterfaceAntigravity `shouldBe` "Antigravity (Google AI subscription)"
    case parseInferenceInterface "unknown" of
      Left err -> err `shouldContain` "Supported providers: openrouter, openai-compatible, opencode-go, chatgpt, antigravity, xai."
      Right ok -> expectationFailure ("Expected Left, got " <> show ok)

  it "accepts only the fixed agy endpoint without an API key" $ do
    mkInferenceConnection InterfaceAntigravity antigravityEndpoint Nothing
      `shouldBe` Right (InferenceConnection InterfaceAntigravity "agy acp --stdio" Nothing Nothing)
    mkInferenceConnection InterfaceAntigravity "https://example.com" Nothing `shouldSatisfy` isLeft
    mkInferenceConnection InterfaceAntigravity antigravityEndpoint (Just "secret") `shouldSatisfy` isLeft

  it "rejects direct HTTP inference requests for Antigravity" $ do
    mgr <- newInferenceManager
    conn <- either fail pure (mkInferenceConnection InterfaceAntigravity antigravityEndpoint Nothing)
    let req = ChatRequest "gemini-4-neon-high" [UserMsg "hi"] [] Nothing Nothing
    res <- sendInferenceWithMaxTokens 100 mgr conn req
    res `shouldBe` Left ("Antigravity runs through ACP, not Hach HTTP inference.", Nothing)

  it "exposes accurate ProviderCapabilities across providers" $ do
    let openRouterCaps = providerCapabilities InterfaceOpenRouter
        compatCaps = providerCapabilities InterfaceOpenAICompatible
        chatgptCaps = providerCapabilities InterfaceChatGPT
        agyCaps = providerCapabilities InterfaceAntigravity

    pcToolOwner openRouterCaps `shouldBe` HachOwnedTools
    pcSupportsGoals openRouterCaps `shouldBe` True
    pcSupportsCompaction openRouterCaps `shouldBe` True
    pcProviderLockedSessions openRouterCaps `shouldBe` False
    pcRunnerBadge openRouterCaps `shouldBe` Nothing
    compatCaps `shouldBe` openRouterCaps

    pcToolOwner chatgptCaps `shouldBe` HachOwnedTools
    pcSupportsCustomBaseUrl chatgptCaps `shouldBe` False
    pcSupportsApiKey chatgptCaps `shouldBe` False
    pcSupportsGoals chatgptCaps `shouldBe` True
    pcProviderLockedSessions chatgptCaps `shouldBe` True
    pcStartupNotice chatgptCaps `shouldBe` Just "Using ChatGPT plan. Manage usage: https://chatgpt.com/settings/usage"
    pcRunnerBadge chatgptCaps `shouldBe` Nothing

    pcToolOwner agyCaps `shouldBe` ExternalAgentTools AntigravityAgent
    pcSupportsCustomBaseUrl agyCaps `shouldBe` False
    pcSupportsApiKey agyCaps `shouldBe` False
    pcSupportsGoals agyCaps `shouldBe` False
    pcSupportsCompaction agyCaps `shouldBe` False
    pcSupportsHachPermissions agyCaps `shouldBe` False
    pcSupportsToolProfiles agyCaps `shouldBe` False
    pcSupportsAppendSystemPrompt agyCaps `shouldBe` False
    pcSupportsAddDir agyCaps `shouldBe` False
    pcSupportsMaxTurns agyCaps `shouldBe` False
    pcSupportsMaxBudgetUsd agyCaps `shouldBe` False
    pcSupportsEffortLevel agyCaps `shouldBe` False
    pcProviderLockedSessions agyCaps `shouldBe` True
    pcRunnerBadge agyCaps `shouldBe` Just " ✻ agy   "
    pcStartupNotice agyCaps `shouldBe` Just "Using Antigravity (Google AI subscription). Tools are executed by Antigravity (agy), not Hach."

sidecarPersistenceSpec :: Spec
sidecarPersistenceSpec = describe "ACP session sidecar persistence" $
  around withTempHomeSandbox $ do
    it "saves and loads <sid>.acp.json privately outside the workspace" $ \ws -> do
      Right (dest, _) <- resolveSessionLoad ws SessionNone
      loadSessionAcpId dest "sess-acp-1" `shouldReturn` Nothing
      saveSessionAcpId dest "sess-acp-1" "acp-uuid-123"
      loadSessionAcpId dest "sess-acp-1" `shouldReturn` Just "acp-uuid-123"
      saveSessionAcpId dest "sess-acp-1" "acp-uuid-456"
      loadSessionAcpId dest "sess-acp-1" `shouldReturn` Just "acp-uuid-456"
      dir <- sandboxSessionsDir ws
      st <- getFileStatus (dir </> "sess-acp-1.acp.json")
      fileMode st .&. 0o077 `shouldBe` 0

    it "rejects path traversal and blank ACP session IDs" $ \ws -> do
      Right (dest, _) <- resolveSessionLoad ws SessionNone
      loadSessionAcpId dest "../escape" `shouldThrow` anyIOException
      saveSessionAcpId dest "../escape" "acp-1" `shouldThrow` anyIOException
      saveSessionAcpId dest "sess-acp-2" "   " `shouldThrow` anyIOException

protocolSpec :: Spec
protocolSpec = describe "Protocol codecs and error classification" $ do
  it "round-trips integer and string JSON-RPC IDs" $ do
    Aeson.decode (Aeson.encode (RpcInt 42)) `shouldBe` Just (RpcInt 42)
    Aeson.decode (Aeson.encode (RpcText "1")) `shouldBe` Just (RpcText "1")

  it "encodes ACP requests, cancel notifications without id, and permission outcomes" $ do
    let cancelVal = encodeSessionCancel "sess-1"
    case cancelVal of
      Aeson.Object o -> do
        KM.lookup "id" o `shouldBe` Nothing
        KM.lookup "method" o `shouldBe` Just (Aeson.String "session/cancel")
      _ -> expectationFailure "Expected Object"
    case encodePermissionSelected (RpcText "1") "allow" of
      Aeson.Object o -> KM.lookup "id" o `shouldBe` Just (Aeson.String "1")
      _ -> expectationFailure "Expected Object"
    case encodePermissionCancelled (RpcInt 9) of
      Aeson.Object o -> KM.lookup "id" o `shouldBe` Just (Aeson.Number 9)
      _ -> expectationFailure "Expected Object"

  it "parses live agy 1.5.25 wire messages" $ do
    let chunkLine = "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":\"s1\",\"update\":{\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"Hello\"}}}}"
        thoughtLine = "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":\"s1\",\"update\":{\"sessionUpdate\":\"agent_thought_chunk\",\"content\":{\"type\":\"text\",\"text\":\"Thinking\"}}}}"
        toolLine = "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":\"s1\",\"update\":{\"sessionUpdate\":\"tool_call\",\"toolCallId\":\"call_1\",\"name\":\"run_command\",\"args\":{\"CommandLine\":\"echo hi\"},\"status\":\"in_progress\",\"kind\":\"execute\",\"title\":\"echo hi\",\"rawInput\":{\"CommandLine\":\"echo hi\"}}}}"
        updateLine = "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":\"s1\",\"update\":{\"sessionUpdate\":\"tool_call_update\",\"toolCallId\":\"call_1\",\"status\":\"completed\",\"rawOutput\":{\"output\":\"hi\\n\",\"exit_code\":0},\"content\":[{\"type\":\"content\",\"content\":{\"type\":\"text\",\"text\":\"hi\\n\"}}]}}}"
        usageLine = "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":\"s1\",\"update\":{\"sessionUpdate\":\"usage_update\",\"used\":12670,\"size\":1048576}}}"
        otherLine = "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":\"s1\",\"update\":{\"sessionUpdate\":\"available_commands_update\",\"availableCommands\":[]}}}"
        permLine = "{\"jsonrpc\":\"2.0\",\"method\":\"session/request_permission\",\"params\":{\"sessionId\":\"s1\",\"toolCall\":{\"sessionUpdate\":\"tool_call\",\"toolCallId\":\"call_1\",\"name\":\"run_command\",\"status\":\"pending\",\"kind\":\"execute\",\"title\":\"echo hi\",\"rawInput\":{\"CommandLine\":\"echo hi\"}},\"options\":[{\"optionId\":\"allow\",\"name\":\"Allow\",\"kind\":\"allow_once\"},{\"optionId\":\"deny\",\"name\":\"Deny\",\"kind\":\"reject_once\"}]},\"id\":\"1\"}"

    parseAcpMessage chunkLine `shouldBe` Right (AcpIncomingUpdate "s1" (AcpAgentMessageChunk "Hello"))
    parseAcpMessage thoughtLine `shouldBe` Right (AcpIncomingUpdate "s1" (AcpAgentThoughtChunk "Thinking"))
    case parseAcpMessage toolLine of
      Right (AcpIncomingUpdate "s1" (AcpToolCall tc)) -> do
        atcToolCallId tc `shouldBe` "call_1"
        atcName tc `shouldBe` Just "run_command"
        atcStatus tc `shouldBe` Just AcpToolInProgress
      other -> expectationFailure ("Unexpected tool_call parse: " <> show other)
    case parseAcpMessage updateLine of
      Right (AcpIncomingUpdate "s1" (AcpToolCallUpdate tc)) -> do
        atcStatus tc `shouldBe` Just AcpToolCompleted
        acpToolOutputText tc `shouldBe` "hi\n"
      other -> expectationFailure ("Unexpected tool_call_update parse: " <> show other)
    parseAcpMessage usageLine `shouldBe` Right (AcpIncomingUpdate "s1" (AcpUsageUpdate 12670 (Just 1048576)))
    case parseAcpMessage otherLine of
      Right (AcpIncomingUpdate "s1" (AcpOtherUpdate "available_commands_update" _)) -> pure ()
      other -> expectationFailure ("Unexpected other update parse: " <> show other)
    case parseAcpMessage permLine of
      Right (AcpIncomingPermission (RpcText "1") req) -> do
        aprSessionId req `shouldBe` "s1"
        length (aprOptions req) `shouldBe` 2
      other -> expectationFailure ("Unexpected permission parse: " <> show other)

  it "parses initialize, session/new, and session/prompt results" $ do
    let initJson = "{\"protocolVersion\":1,\"agentCapabilities\":{\"loadSession\":true},\"agentInfo\":{\"name\":\"Antigravity ACP Server\",\"version\":\"1.5.25\"},\"authMethods\":[{\"id\":\"oauth-personal\"}]}"
        sessJson = "{\"sessionId\":\"sid-1\",\"models\":{\"availableModels\":[{\"modelId\":\"gemini-4-neon-high\",\"name\":\"Gemini 4 Neon\"}],\"currentModelId\":\"gemini-4-neon-high\"}}"
        promptJson = "{\"stopReason\":\"end_turn\",\"usage\":{\"inputTokens\":6497,\"outputTokens\":109,\"cachedReadTokens\":18669,\"cachedWriteTokens\":0,\"thoughtTokens\":54,\"totalTokens\":25275}}"
    Right initVal <- pure (Aeson.eitherDecodeStrict initJson)
    parseInitializeResult initVal `shouldBe`
      Right (AcpInitResult 1 True (Just "Antigravity ACP Server") (Just "1.5.25") ["oauth-personal"])
    Right sessVal <- pure (Aeson.eitherDecodeStrict sessJson)
    parseSessionResult sessVal `shouldBe`
      Right (AcpSessionResult "sid-1" [AcpModelInfo "gemini-4-neon-high" (Just "Gemini 4 Neon")] (Just "gemini-4-neon-high"))
    Right promptVal <- pure (Aeson.eitherDecodeStrict promptJson)
    case parsePromptResult promptVal of
      Right (AcpPromptResult "end_turn" (Just u)) -> do
        let tu = promptUsageToTokenUsage u
        tuPromptTokens tu `shouldBe` 6497 + 18669
        tuCompletionTokens tu `shouldBe` 109
        tuCachedTokens tu `shouldBe` 18669
        tuTotalTokens tu `shouldBe` 25275
        tuCost tu `shouldBe` Nothing
      other -> expectationFailure ("Unexpected prompt parse: " <> show other)

  it "selects permission options by priority order" $ do
    let opts =
          [ AcpPermissionOption "allow-prefix" "Allow" "allow_custom"
          , AcpPermissionOption "allow-always" "Always" "allow_always"
          , AcpPermissionOption "allow-once" "Once" "allow_once"
          , AcpPermissionOption "deny-prefix" "Deny" "deny_custom"
          , AcpPermissionOption "reject-always" "Reject Always" "reject_always"
          , AcpPermissionOption "reject-once" "Reject Once" "reject_once"
          ]
    selectPermissionOption True opts `shouldBe` Just "allow-once"
    selectPermissionOption True (filter ((/= "allow-once") . apoOptionId) opts) `shouldBe` Just "allow-always"
    selectPermissionOption True [AcpPermissionOption "a" "A" "allow_custom"] `shouldBe` Just "a"
    selectPermissionOption False opts `shouldBe` Just "reject-once"
    selectPermissionOption False (filter ((/= "reject-once") . apoOptionId) opts) `shouldBe` Just "reject-always"
    selectPermissionOption False [AcpPermissionOption "d" "D" "deny_custom"] `shouldBe` Just "d"
    selectPermissionOption False [AcpPermissionOption "r" "R" "reject_custom"] `shouldBe` Just "r"
    selectPermissionOption True [AcpPermissionOption "r" "R" "reject_once"] `shouldBe` Nothing

  it "classifies auth, quota, model, and generic RPC errors cleanly without fallback" $ do
    let authErr = classifyRpcError (-32000) "Authentication required" Nothing
        quotaErr = classifyRpcError (-32603) "RESOURCE_EXHAUSTED: 429 quota exceeded" Nothing
        modelErr = classifyRpcError (-32602) "Unknown model ID: gemini-nope" Nothing
        rpcErr = classifyRpcError (-32002) "Session not found: xyz" Nothing

    authErr `shouldBe` AcpAuthError "Authentication required"
    renderAcpError authErr `shouldSatisfy` T.isInfixOf "hach auth login antigravity"
    renderAcpError authErr `shouldSatisfy` T.isInfixOf "agy acp --login"
    renderAcpError authErr `shouldSatisfy` T.isInfixOf "will not fall back"

    quotaErr `shouldBe` AcpQuotaError "RESOURCE_EXHAUSTED: 429 quota exceeded"
    renderAcpError quotaErr `shouldSatisfy` T.isInfixOf "quota"
    renderAcpError quotaErr `shouldSatisfy` T.isInfixOf "will not fall back to a billed API key"

    modelErr `shouldBe` AcpModelUnavailable "Unknown model ID: gemini-nope"
    renderAcpError modelErr `shouldSatisfy` T.isInfixOf "hach auth models antigravity"

    rpcErr `shouldBe` AcpRpcError (-32002) "Session not found: xyz" Nothing
    classifyStderrError "Not logged in: run agy acp --login" `shouldBe` Just (AcpAuthError "Not logged in: run agy acp --login")
    classifyStderrError "HTTP 429 Too Many Requests: quota limit reached" `shouldBe` Just (AcpQuotaError "HTTP 429 Too Many Requests: quota limit reached")
    classifyStderrError "debug trace line" `shouldBe` Nothing

acpTransportSpec :: Spec
acpTransportSpec = describe "ACP pipe transport" $ do
  it "handles initialize, session/new, concurrent session/request_permission, session/update, and session/cancel without deadlock" $ do
    withPipeClient $ \client serverIn serverOut -> do
      permRequested <- newEmptyMVar
      permGate <- newEmptyMVar
      prompt2Seen <- newEmptyMVar
      updatesVar <- newTVarIO ([] :: [AcpSessionUpdate])

      atomically $ do
        writeTVar (acOnUpdate client) (\_ u -> atomically (modifyTVarList updatesVar u))
        writeTVar (acOnPermission client) $ \req -> do
          putMVar permRequested req
          takeMVar permGate

      server <- async $ do
        Just initReq <- readJsonObj serverIn
        rid1 <- requireField "id" initReq
        sendJson serverOut $ Aeson.object
          [ "jsonrpc" Aeson..= ("2.0" :: Text)
          , "id" Aeson..= rid1
          , "result" Aeson..= Aeson.object
              [ "protocolVersion" Aeson..= (1 :: Int)
              , "agentCapabilities" Aeson..= Aeson.object ["loadSession" Aeson..= True]
              ]
          ]
        Just newReq <- readJsonObj serverIn
        rid2 <- requireField "id" newReq
        sendJson serverOut $ Aeson.object
          [ "jsonrpc" Aeson..= ("2.0" :: Text)
          , "id" Aeson..= rid2
          , "result" Aeson..= Aeson.object
              [ "sessionId" Aeson..= ("sess-pipe-1" :: Text)
              , "models" Aeson..= Aeson.object
                  [ "availableModels" Aeson..= [Aeson.object ["modelId" Aeson..= ("gemini-4-neon-high" :: Text)]]
                  , "currentModelId" Aeson..= ("gemini-4-neon-high" :: Text)
                  ]
              ]
          ]

        Just promptReq1 <- readJsonObj serverIn
        rid3 <- requireField "id" promptReq1
        sendJson serverOut $ Aeson.object
          [ "jsonrpc" Aeson..= ("2.0" :: Text)
          , "id" Aeson..= ("perm-1" :: Text)
          , "method" Aeson..= ("session/request_permission" :: Text)
          , "params" Aeson..= Aeson.object
              [ "sessionId" Aeson..= ("sess-pipe-1" :: Text)
              , "toolCall" Aeson..= Aeson.object
                  [ "toolCallId" Aeson..= ("tc-1" :: Text)
                  , "name" Aeson..= ("run_command" :: Text)
                  , "kind" Aeson..= ("execute" :: Text)
                  , "status" Aeson..= ("pending" :: Text)
                  ]
              , "options" Aeson..= [Aeson.object ["optionId" Aeson..= ("allow" :: Text), "name" Aeson..= ("Allow" :: Text), "kind" Aeson..= ("allow_once" :: Text)]]
              ]
          ]
        sendJson serverOut $ Aeson.object
          [ "jsonrpc" Aeson..= ("2.0" :: Text)
          , "method" Aeson..= ("session/update" :: Text)
          , "params" Aeson..= Aeson.object
              [ "sessionId" Aeson..= ("sess-pipe-1" :: Text)
              , "update" Aeson..= Aeson.object
                  [ "sessionUpdate" Aeson..= ("agent_message_chunk" :: Text)
                  , "content" Aeson..= Aeson.object ["type" Aeson..= ("text" :: Text), "text" Aeson..= ("Working..." :: Text)]
                  ]
              ]
          ]
        Just permResp <- readJsonObj serverIn
        KM.lookup "id" permResp `shouldBe` Just (Aeson.String "perm-1")
        sendJson serverOut $ Aeson.object
          [ "jsonrpc" Aeson..= ("2.0" :: Text)
          , "id" Aeson..= rid3
          , "result" Aeson..= Aeson.object ["stopReason" Aeson..= ("end_turn" :: Text)]
          ]

        Just promptReq2 <- readJsonObj serverIn
        rid4 <- requireField "id" promptReq2
        putMVar prompt2Seen ()
        Just cancelNotif <- readJsonObj serverIn
        KM.lookup "method" cancelNotif `shouldBe` Just (Aeson.String "session/cancel")
        sendJson serverOut $ Aeson.object
          [ "jsonrpc" Aeson..= ("2.0" :: Text)
          , "id" Aeson..= rid4
          , "result" Aeson..= Aeson.object ["stopReason" Aeson..= ("cancelled" :: Text)]
          ]
      link server

      _ <- acpInitialize client
      Right sess <- acpNewSession client "/tmp"
      asrSessionId sess `shouldBe` "sess-pipe-1"

      promptTask <- async (acpPrompt client "sess-pipe-1" "Do work")
      req <- takeMVar permRequested
      atcToolCallId (aprToolCall req) `shouldBe` "tc-1"
      waitUntilUpdates updatesVar 1
      putMVar permGate (AcpOutcomeSelected "allow")
      Right res1 <- wait promptTask
      aprStopReason res1 `shouldBe` "end_turn"

      promptTask2 <- async (acpPrompt client "sess-pipe-1" "Cancel me")
      takeMVar prompt2Seen
      void (acpCancel client "sess-pipe-1")
      Right res2 <- wait promptTask2
      aprStopReason res2 `shouldBe` "cancelled"
      wait server

  it "reports AcpBinaryMissing when HACH_AGY_BIN does not exist" $ do
    bracket (lookupEnv "HACH_AGY_BIN") (maybe (unsetEnv "HACH_AGY_BIN") (setEnv "HACH_AGY_BIN")) $ \_ -> do
      setEnv "HACH_AGY_BIN" "/nonexistent/path/to/agy-missing-bin"
      res <- startAcpClient "/tmp"
      case res of
        Left (AcpBinaryMissing bin) -> bin `shouldBe` "/nonexistent/path/to/agy-missing-bin"
        other -> expectationFailure ("Expected AcpBinaryMissing, got " <> show (fmap (const ()) other))

  it "runs antigravityModels and captures >16KiB stderr auth diagnostics from a real subprocess" $ do
    withSandbox $ \ws ->
      bracket (lookupEnv "HACH_AGY_BIN") (maybe (unsetEnv "HACH_AGY_BIN") (setEnv "HACH_AGY_BIN")) $ \_ -> do
        let okScript = ws </> "fake-agy-ok.sh"
        writeFile okScript $ unlines
          [ "#!/bin/sh"
          , "read -r line1"
          , "printf '{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"protocolVersion\":1,\"agentCapabilities\":{\"loadSession\":true}}}\\n'"
          , "read -r line2"
          , "printf '{\"jsonrpc\":\"2.0\",\"id\":2,\"result\":{\"sessionId\":\"sub-1\",\"models\":{\"availableModels\":[{\"modelId\":\"gemini-4-neon-high\"}],\"currentModelId\":\"gemini-4-neon-high\"}}}\\n'"
          , "read -r line3"
          , "printf '{\"jsonrpc\":\"2.0\",\"id\":3,\"result\":{}}\\n'"
          ]
        permsOk <- getPermissions okScript
        setPermissions okScript (setOwnerExecutable True permsOk)
        setEnv "HACH_AGY_BIN" okScript
        antigravityModels ws `shouldReturn` Right ["gemini-4-neon-high"]

        let errScript = ws </> "fake-agy-auth-fail.sh"
        writeFile errScript $ unlines
          [ "#!/usr/bin/env python3"
          , "import sys"
          , "sys.stderr.write('x' * 24000 + '\\nAuthentication required: run agy acp --login\\n')"
          , "sys.stderr.flush()"
          , "sys.exit(1)"
          ]
        permsErr <- getPermissions errScript
        setPermissions errScript (setOwnerExecutable True permsErr)
        setEnv "HACH_AGY_BIN" errScript
        res <- antigravityModels ws
        case res of
          Left err -> do
            err `shouldSatisfy` T.isInfixOf "hach auth login antigravity"
            err `shouldSatisfy` T.isInfixOf "will not fall back"
          Right ok -> expectationFailure ("Expected auth error, got " <> show ok)

runnerSpec :: Spec
runnerSpec = describe "Runner lifecycle, FIFO buffering, permissions, and cancellation" $ do
  it "suppresses replay updates on session/load and rejects unknown models" $ do
    withPipeClient $ \client serverIn serverOut -> do
      server <- async $ do
        Just r1 <- readJsonObj serverIn
        rid1 <- requireField "id" r1
        sendJson serverOut $ Aeson.object
          [ "jsonrpc" Aeson..= ("2.0" :: Text), "id" Aeson..= rid1
          , "result" Aeson..= Aeson.object
              [ "protocolVersion" Aeson..= (1 :: Int)
              , "agentCapabilities" Aeson..= Aeson.object ["loadSession" Aeson..= True]
              ]
          ]
        Just r2 <- readJsonObj serverIn
        rid2 <- requireField "id" r2
        KM.lookup "method" r2 `shouldBe` Just (Aeson.String "session/load")
        sendJson serverOut $ Aeson.object
          [ "jsonrpc" Aeson..= ("2.0" :: Text), "method" Aeson..= ("session/update" :: Text)
          , "params" Aeson..= Aeson.object
              [ "sessionId" Aeson..= ("old-acp-1" :: Text)
              , "update" Aeson..= Aeson.object
                  [ "sessionUpdate" Aeson..= ("agent_message_chunk" :: Text)
                  , "content" Aeson..= Aeson.object ["type" Aeson..= ("text" :: Text), "text" Aeson..= ("REPLAYED" :: Text)]
                  ]
              ]
          ]
        sendJson serverOut $ Aeson.object
          [ "jsonrpc" Aeson..= ("2.0" :: Text), "id" Aeson..= rid2
          , "result" Aeson..= Aeson.object
              [ "sessionId" Aeson..= ("old-acp-1" :: Text)
              , "models" Aeson..= Aeson.object
                  [ "availableModels" Aeson..= [Aeson.object ["modelId" Aeson..= ("gemini-4-neon-high" :: Text)]]
                  , "currentModelId" Aeson..= ("gemini-4-neon-high" :: Text)
                  ]
              ]
          ]
      link server

      Right launch <- startAntigravityRuntimeWithClient client "/tmp" (Just "old-acp-1") Nothing
      alSessionId launch `shouldBe` "old-acp-1"
      alModel launch `shouldBe` "gemini-4-neon-high"
      setAntigravityModel (alRuntime launch) "nonexistent-model" >>= \case
        Left err -> err `shouldSatisfy` T.isInfixOf "hach auth models antigravity"
        Right ok -> expectationFailure ("Expected unknown model failure, got " <> show ok)
      wait server

  it "buffers out-of-order tool completions so Transcript FIFO invariants and history hold" $ do
    withPipeClient $ \client serverIn serverOut -> do
      server <- async $ do
        handshakeServer serverIn serverOut "sess-fifo"
        Just pReq <- readJsonObj serverIn
        rid <- requireField "id" pReq
        let upd u = sendJson serverOut $ Aeson.object
              [ "jsonrpc" Aeson..= ("2.0" :: Text), "method" Aeson..= ("session/update" :: Text)
              , "params" Aeson..= Aeson.object ["sessionId" Aeson..= ("sess-fifo" :: Text), "update" Aeson..= u]
              ]
        upd $ Aeson.object ["sessionUpdate" Aeson..= ("agent_message_chunk" :: Text), "content" Aeson..= Aeson.object ["type" Aeson..= ("text" :: Text), "text" Aeson..= ("Checking both files." :: Text)]]
        upd $ Aeson.object ["sessionUpdate" Aeson..= ("tool_call" :: Text), "toolCallId" Aeson..= ("call-A" :: Text), "name" Aeson..= ("view_file" :: Text), "kind" Aeson..= ("read" :: Text), "status" Aeson..= ("in_progress" :: Text), "rawInput" Aeson..= Aeson.object ["path" Aeson..= ("A.hs" :: Text)]]
        upd $ Aeson.object ["sessionUpdate" Aeson..= ("tool_call" :: Text), "toolCallId" Aeson..= ("call-B" :: Text), "name" Aeson..= ("view_file" :: Text), "kind" Aeson..= ("read" :: Text), "status" Aeson..= ("in_progress" :: Text), "rawInput" Aeson..= Aeson.object ["path" Aeson..= ("B.hs" :: Text)]]
        upd $ Aeson.object ["sessionUpdate" Aeson..= ("tool_call_update" :: Text), "toolCallId" Aeson..= ("call-B" :: Text), "status" Aeson..= ("completed" :: Text), "rawOutput" Aeson..= ("content-B" :: Text)]
        upd $ Aeson.object ["sessionUpdate" Aeson..= ("tool_call_update" :: Text), "toolCallId" Aeson..= ("call-A" :: Text), "status" Aeson..= ("completed" :: Text), "rawOutput" Aeson..= ("content-A" :: Text)]
        upd $ Aeson.object ["sessionUpdate" Aeson..= ("agent_message_chunk" :: Text), "content" Aeson..= Aeson.object ["type" Aeson..= ("text" :: Text), "text" Aeson..= ("Done." :: Text)]]
        sendJson serverOut $ Aeson.object
          [ "jsonrpc" Aeson..= ("2.0" :: Text), "id" Aeson..= rid
          , "result" Aeson..= Aeson.object ["stopReason" Aeson..= ("end_turn" :: Text)]
          ]
      link server

      Right launch <- startAntigravityRuntimeWithClient client "/tmp" Nothing Nothing
      ioEnv <- dummyIOEnv ModeDefault (\_ _ _ -> pure Nothing)
      eventsVar <- newTVarIO ([] :: [AgentEvent])
      turnRes <- runAntigravityTurn (alRuntime launch) ioEnv (\ev -> atomically (modifyTVarList eventsVar ev)) "Read A and B"
      wait server

      events <- reverse <$> readTVarIO eventsVar
      atrResult turnRes `shouldBe` AgentCompleted "Done."
      let finalTui = foldl (flip handleAgentEvent) (initialTuiState "gemini-4-neon-high" Nothing) events
          cards = [tc | TiToolCard tc <- transcriptItems (tsTranscript finalTui)]
      Seq.null (trRunningTools (tsTranscript finalTui)) `shouldBe` True
      map (\c -> (tcId c, tcLifecycle c)) cards `shouldBe`
        [ ("call-A", Finished (ToolSuccess "content-A"))
        , ("call-B", Finished (ToolSuccess "content-B"))
        ]
      atrMessages turnRes `shouldBe`
        [ UserMsg "Read A and B"
        , AssistantMsg (Just "Checking both files.") [ToolCall "call-A" "view_file" "{\"path\":\"A.hs\"}"]
        , ToolMsg "call-A" "view_file" "content-A"
        , AssistantMsg Nothing [ToolCall "call-B" "view_file" "{\"path\":\"B.hs\"}"]
        , ToolMsg "call-B" "view_file" "content-B"
        , AssistantMsg (Just "Done.") []
        ]

  it "enforces ModeDefault, ModeAcceptEdits, and ModeDontAsk across session/request_permission" $ do
    withPipeClient $ \client serverIn serverOut -> do
      askedToolsVar <- newTVarIO ([] :: [Text])
      server <- async $ do
        handshakeServer serverIn serverOut "sess-perm"
        Just p1 <- readJsonObj serverIn
        rid1 <- requireField "id" p1
        sendPermReq serverOut "p1" "sess-perm" "tc-cmd-1" "run_command" "execute"
        Just r1 <- readJsonObj serverIn
        let expectedDeny = Aeson.object ["outcome" Aeson..= Aeson.object ["outcome" Aeson..= ("selected" :: Text), "optionId" Aeson..= ("deny" :: Text)]]
        KM.lookup "result" r1 `shouldBe` Just expectedDeny
        sendJson serverOut $ Aeson.object
          [ "jsonrpc" Aeson..= ("2.0" :: Text), "method" Aeson..= ("session/update" :: Text)
          , "params" Aeson..= Aeson.object
              [ "sessionId" Aeson..= ("sess-perm" :: Text)
              , "update" Aeson..= Aeson.object
                  [ "sessionUpdate" Aeson..= ("tool_call_update" :: Text)
                  , "toolCallId" Aeson..= ("tc-cmd-1" :: Text), "status" Aeson..= ("failed" :: Text), "rawOutput" Aeson..= ("denied" :: Text)
                  ]
              ]
          ]
        sendJson serverOut $ Aeson.object ["jsonrpc" Aeson..= ("2.0" :: Text), "id" Aeson..= rid1, "result" Aeson..= Aeson.object ["stopReason" Aeson..= ("end_turn" :: Text)]]

        Just p2 <- readJsonObj serverIn
        rid2 <- requireField "id" p2
        sendPermReq serverOut "p2" "sess-perm" "tc-edit-1" "write_to_file" "edit"
        Just r2a <- readJsonObj serverIn
        let expectedAllow = Aeson.object ["outcome" Aeson..= Aeson.object ["outcome" Aeson..= ("selected" :: Text), "optionId" Aeson..= ("allow" :: Text)]]
        KM.lookup "result" r2a `shouldBe` Just expectedAllow
        sendPermReq serverOut "p3" "sess-perm" "tc-cmd-2" "run_command" "execute"
        Just r2b <- readJsonObj serverIn
        KM.lookup "result" r2b `shouldBe` Just expectedAllow
        sendJson serverOut $ Aeson.object ["jsonrpc" Aeson..= ("2.0" :: Text), "id" Aeson..= rid2, "result" Aeson..= Aeson.object ["stopReason" Aeson..= ("end_turn" :: Text)]]

        Just p3 <- readJsonObj serverIn
        rid3 <- requireField "id" p3
        sendPermReq serverOut "p4" "sess-perm" "tc-cmd-3" "run_command" "execute"
        Just r3 <- readJsonObj serverIn
        KM.lookup "result" r3 `shouldBe` Just expectedAllow
        sendJson serverOut $ Aeson.object ["jsonrpc" Aeson..= ("2.0" :: Text), "id" Aeson..= rid3, "result" Aeson..= Aeson.object ["stopReason" Aeson..= ("end_turn" :: Text)]]
      link server

      Right launch <- startAntigravityRuntimeWithClient client "/tmp" Nothing Nothing
      let denyReason = "User denied"
      shouldDenyVar <- newTVarIO True
      ioEnv' <- dummyIOEnv ModeDefault $ \tool _ _ -> do
        atomically (modifyTVarList askedToolsVar tool)
        d <- readTVarIO shouldDenyVar
        pure $ if d then Just (ApprovalDenied denyReason) else Nothing

      events1Var <- newTVarIO ([] :: [AgentEvent])
      res1 <- runAntigravityTurn (alRuntime launch) ioEnv' (\ev -> atomically (modifyTVarList events1Var ev)) "Run cmd"
      events1 <- reverse <$> readTVarIO events1Var
      any (\case EvPermissionDenied "run_command" r -> r == denyReason; _ -> False) events1 `shouldBe` True
      atrMessages res1 `shouldBe`
        [ UserMsg "Run cmd"
        , AssistantMsg Nothing [ToolCall "tc-cmd-1" "run_command" "{}"]
        , ToolOutcomeMsg ToolOutcomeDenied "tc-cmd-1" "run_command" denyReason
        ]

      atomically (writeTVar shouldDenyVar False)
      setIOPermissionMode ioEnv' ModeAcceptEdits
      _ <- runAntigravityTurn (alRuntime launch) ioEnv' (\_ -> pure ()) "Edit then cmd"

      setIOPermissionMode ioEnv' ModeDontAsk
      _ <- runAntigravityTurn (alRuntime launch) ioEnv' (\_ -> pure ()) "Auto cmd"

      wait server
      asked <- reverse <$> readTVarIO askedToolsVar
      asked `shouldBe` ["run_command", "run_command"]

  it "kills a hung ACP peer after the 1.5s cancel grace period" $ do
    withPipeClient $ \client serverIn serverOut -> do
      promptReceived <- newEmptyMVar
      doneGate <- newEmptyMVar
      server <- async $ do
        handshakeServer serverIn serverOut "sess-hang"
        Just _ <- readJsonObj serverIn
        putMVar promptReceived ()
        Just cancelReq <- readJsonObj serverIn
        KM.lookup "method" cancelReq `shouldBe` Just (Aeson.String "session/cancel")
        takeMVar (doneGate :: MVar ())
      link server

      Right launch <- startAntigravityRuntimeWithClient client "/tmp" Nothing Nothing
      ioEnv <- dummyIOEnv ModeDefault (\_ _ _ -> pure Nothing)
      turnTask <- async (runAntigravityTurn (alRuntime launch) ioEnv (\_ -> pure ()) "Hang")
      takeMVar promptReceived
      cancelAntigravityTurn (alRuntime launch)
      turnRes <- wait turnTask
      atrResult turnRes `shouldBe` AgentFailed "Turn cancelled by user."
      atrStopReason turnRes `shouldBe` "cancelled"
      putMVar doneGate ()
      wait server

  it "rotates ACP sessions and auto-approves in ModeBypassPermissions" $ do
    withPipeClient $ \client serverIn serverOut -> do
      askedVar <- newTVarIO (0 :: Int)
      server <- async $ do
        handshakeServer serverIn serverOut "sess-rot-1"
        Just nReq <- readJsonObj serverIn
        ridN <- requireField "id" nReq
        KM.lookup "method" nReq `shouldBe` Just (Aeson.String "session/new")
        sendJson serverOut $ Aeson.object
          [ "jsonrpc" Aeson..= ("2.0" :: Text), "id" Aeson..= ridN
          , "result" Aeson..= Aeson.object
              [ "sessionId" Aeson..= ("sess-rot-2" :: Text)
              , "models" Aeson..= Aeson.object
                  [ "availableModels" Aeson..= [Aeson.object ["modelId" Aeson..= ("gemini-4-neon-high" :: Text)]]
                  , "currentModelId" Aeson..= ("gemini-4-neon-high" :: Text)
                  ]
              ]
          ]
        Just cReq <- readJsonObj serverIn
        ridC <- requireField "id" cReq
        KM.lookup "method" cReq `shouldBe` Just (Aeson.String "session/close")
        sendJson serverOut $ Aeson.object ["jsonrpc" Aeson..= ("2.0" :: Text), "id" Aeson..= ridC, "result" Aeson..= Aeson.object []]
        Just pReq <- readJsonObj serverIn
        ridP <- requireField "id" pReq
        sendPermReq serverOut "pb-1" "sess-rot-2" "tc-b-1" "run_command" "execute"
        Just rPerm <- readJsonObj serverIn
        KM.lookup "result" rPerm `shouldBe` Just (Aeson.object ["outcome" Aeson..= Aeson.object ["outcome" Aeson..= ("selected" :: Text), "optionId" Aeson..= ("allow" :: Text)]])
        sendJson serverOut $ Aeson.object ["jsonrpc" Aeson..= ("2.0" :: Text), "id" Aeson..= ridP, "result" Aeson..= Aeson.object ["stopReason" Aeson..= ("end_turn" :: Text)]]
      link server

      Right launch <- startAntigravityRuntimeWithClient client "/tmp" Nothing Nothing
      let rt = alRuntime launch
      currentAntigravitySessionId rt `shouldReturn` "sess-rot-1"
      rotateAntigravitySession rt `shouldReturn` Right "sess-rot-2"
      currentAntigravitySessionId rt `shouldReturn` "sess-rot-2"
      ioEnv <- dummyIOEnv ModeBypassPermissions (\_ _ _ -> atomically (modifyTVarCount askedVar) >> pure Nothing)
      _ <- runAntigravityTurn rt ioEnv (\_ -> pure ()) "Bypass"
      readTVarIO askedVar `shouldReturn` 0
      wait server

  it "unblocks a pending ioResolveAsk and replies outcome=cancelled on turn cancellation" $ do
    withPipeClient $ \client serverIn serverOut -> do
      askEntered <- newEmptyMVar
      askRelease <- newEmptyMVar
      server <- async $ do
        handshakeServer serverIn serverOut "sess-perm-cancel"
        Just pReq <- readJsonObj serverIn
        rid <- requireField "id" pReq
        sendPermReq serverOut "pc-1" "sess-perm-cancel" "tc-pc-1" "run_command" "execute"
        Just m1 <- readJsonObj serverIn
        Just m2 <- readJsonObj serverIn
        let isPermResp o = KM.lookup "id" o == Just (Aeson.String "pc-1")
              && KM.lookup "result" o == Just (Aeson.object ["outcome" Aeson..= Aeson.object ["outcome" Aeson..= ("cancelled" :: Text)]])
            isCancel o = KM.lookup "method" o == Just (Aeson.String "session/cancel")
        any isPermResp [m1, m2] `shouldBe` True
        any isCancel [m1, m2] `shouldBe` True
        sendJson serverOut $ Aeson.object ["jsonrpc" Aeson..= ("2.0" :: Text), "id" Aeson..= rid, "result" Aeson..= Aeson.object ["stopReason" Aeson..= ("cancelled" :: Text)]]
      link server

      Right launch <- startAntigravityRuntimeWithClient client "/tmp" Nothing Nothing
      ioEnv <- dummyIOEnv ModeDefault $ \_ _ _ -> do
        putMVar askEntered ()
        takeMVar askRelease
        pure Nothing
      turnTask <- async (runAntigravityTurn (alRuntime launch) ioEnv (\_ -> pure ()) "Ask then cancel")
      takeMVar askEntered
      cancelAntigravityTurn (alRuntime launch)
      turnRes <- wait turnTask
      putMVar askRelease ()
      wait server
      atrResult turnRes `shouldBe` AgentFailed "Turn cancelled by user."
      atrStopReason turnRes `shouldBe` "cancelled"

  it "keeps cancellation active during final event delivery so an outstanding approval replies cancelled" $ do
    withPipeClient $ \client serverIn serverOut -> do
      askEntered <- newEmptyMVar
      askRelease <- newEmptyMVar
      finalEmitEntered <- newEmptyMVar
      finalEmitRelease <- newEmptyMVar
      permReplyReceived <- newEmptyMVar
      server <- async $ do
        handshakeServer serverIn serverOut "sess-final-cancel"
        Just pReq <- readJsonObj serverIn
        rid <- requireField "id" pReq
        sendPermReq serverOut "pc-final" "sess-final-cancel" "tc-pc-final" "run_command" "execute"
        Just () <- timeout 5000000 (takeMVar askEntered)
        sendJson serverOut $ Aeson.object
          [ "jsonrpc" Aeson..= ("2.0" :: Text)
          , "id" Aeson..= rid
          , "result" Aeson..= Aeson.object ["stopReason" Aeson..= ("end_turn" :: Text)]
          ]
        Just permResp <- readJsonObj serverIn
        putMVar permReplyReceived permResp
      link server

      Right launch <- startAntigravityRuntimeWithClient client "/tmp" Nothing Nothing
      ioEnv <- dummyIOEnv ModeDefault $ \_ _ _ -> do
        putMVar askEntered ()
        _ <- timeout 5000000 (takeMVar askRelease)
        pure Nothing
      let emit ev = case ev of
            EvDone _ -> do
              putMVar finalEmitEntered ()
              _ <- timeout 5000000 (takeMVar finalEmitRelease)
              pure ()
            _ -> pure ()
      turnTask <- async (runAntigravityTurn (alRuntime launch) ioEnv emit "Finish while approval waits")
      let releaseAll = do
            _ <- tryPutMVar finalEmitRelease ()
            _ <- tryPutMVar askRelease ()
            pure ()
      (mPermResp, mTurnRes, mServerDone) <- Ex.finally
        (do
          mEntered <- timeout 5000000 (takeMVar finalEmitEntered)
          mEntered `shouldBe` Just ()
          cancelAntigravityTurn (alRuntime launch)
          permResp <- timeout 2000000 (takeMVar permReplyReceived)
          releaseAll
          turnRes <- timeout 5000000 (wait turnTask)
          serverDone <- timeout 5000000 (wait server)
          pure (permResp, turnRes, serverDone))
        releaseAll
      mServerDone `shouldBe` Just ()
      case mPermResp of
        Nothing -> expectationFailure "Expected cancelled permission reply before releasing final event delivery"
        Just permResp -> do
          KM.lookup "id" permResp `shouldBe` Just (Aeson.String "pc-final")
          KM.lookup "result" permResp `shouldBe`
            Just (Aeson.object ["outcome" Aeson..= Aeson.object ["outcome" Aeson..= ("cancelled" :: Text)]])
      case mTurnRes of
        Nothing -> expectationFailure "Timed out waiting for turnTask to finish"
        Just turnRes -> atrResult turnRes `shouldBe` AgentCompleted ""

cliAndTuiAcceptanceSpec :: Spec
cliAndTuiAcceptanceSpec = describe "CLI, headless, session lock, and PTY TUI integration" $ do
  it "dispatches auth login, auth models, and auth usage help" $
    withSandbox $ \ws -> do
      agyBin <- installFakeAgy (takeDirectory ws)
      let logFile = takeDirectory ws </> "agy.log"
          baseEnv = [("HACH_AGY_BIN", agyBin), ("FAKE_AGY_LOG", logFile)]

      loginOk <- runHach (hachRun ws ["auth", "login", "antigravity"]) { hrEnv = baseEnv }
      hrExit loginOk `shouldBe` ExitSuccess
      hrStdout loginOk `shouldContain` "hach --provider antigravity"

      loginFail <- runHach (hachRun ws ["auth", "login", "antigravity"]) { hrEnv = ("FAKE_AGY_MODE", "login-fail") : baseEnv }
      hrExit loginFail `shouldBe` ExitFailure 1

      modelsOk <- runHach (hachRun ws ["auth", "models", "antigravity"]) { hrEnv = baseEnv }
      hrExit modelsOk `shouldBe` ExitSuccess
      lines (hrStdout modelsOk) `shouldBe` ["gemini-4-neon-high", "gemini-4-pro"]

      badAuth <- runHach (hachRun ws ["auth", "bogus"]) { hrEnv = baseEnv }
      hrExit badAuth `shouldBe` ExitFailure 1
      hrStderr badAuth `shouldContain` "hach auth login {openrouter|chatgpt|antigravity|xai}"
      hrStderr badAuth `shouldContain` "hach auth logout {openrouter|chatgpt|antigravity|xai}"
      hrStderr badAuth `shouldContain` "hach auth models {chatgpt|antigravity|xai}"

      logged <- readFile logFile
      logged `shouldContain` "argv=['acp', '--login']"

  it "reports a setup timeout and leaves no ACP parent or child running after the CLI exits" $
    let checkPhase (method, options) = withStalledAgy method $ \ws env checkExited -> do
          let run extra = runHach (hachRun ws (["--print", "--provider", "antigravity"] ++ extra ++ ["Say hi."]))
                { hrEnv = env }
          when (method == "session/load") $ do
            seeded <- run []
            hrExit seeded `shouldBe` ExitSuccess
            hrStdout seeded `shouldContain` "Hello from agy"
          result <- timeout 14000000 (run options)
          case result of
            Nothing -> expectationFailure (method <> ": hach did not exit within 14 seconds")
            Just res -> do
              unless (hrExit res == ExitFailure 1 && "Antigravity ACP session setup timed out." `isInfixOf` hrStdout res) $
                expectationFailure (method <> ": expected a setup timeout, got " <> show res)
              checkExited
    in mapConcurrently_ checkPhase
      [ ("initialize", [])
      , ("session/new", [])
      , ("session/load", ["--continue"])
      , ("session/set_model", ["--model", "gemini-4-pro"])
      ]

  it "cleans up the ACP parent and child on a model switch timeout before the TUI exits" $
    withStalledAgy "session/set_model" $ \ws env checkExited ->
      withAgyPtyTui ws (("TERM", "xterm-256color") : env) ["--provider", "antigravity"] $ \tui -> do
        awaitPtyText tui "✻ agy"
        submitPtyLine tui "/model gemini-4-pro"
        failure <- timeout 14000000 (awaitPtyText tui "Cannot select this model with Antigravity")
        failure `shouldBe` Just ()
        checkExited

  it "rejects unsupported CLI options, settings, and /goal before launching agy" $
    withSandbox $ \ws -> do
      let logFile = takeDirectory ws </> "agy-never.log"
          agyBin = takeDirectory ws </> "fake-agy.py"
      _ <- installFakeAgy (takeDirectory ws)
      let runJson envExtra args =
            runHach (hachRun ws (["--print", "--output-format", "json", "--provider", "antigravity"] ++ args))
              { hrEnv = [("HACH_AGY_BIN", agyBin), ("FAKE_AGY_LOG", logFile)] ++ envExtra }
          expectJsonErrorNeedle needle res = do
            hrExit res `shouldBe` ExitFailure 1
            case Aeson.decode (LBS.fromStrict (TE.encodeUtf8 (T.pack (hrStdout res)))) of
              Just (Aeson.Object obj) -> case KM.lookup "error" obj of
                Just (Aeson.String msg) -> T.unpack msg `shouldContain` needle
                other -> expectationFailure ("Expected JSON error string, got " <> show other)
              other -> expectationFailure ("Expected JSON object, got " <> show other <> " stdout=" <> hrStdout res)

      runJson [] ["--max-turns", "2", "hi"] >>= expectJsonErrorNeedle "--max-turns"
      runJson [] ["--max-budget-usd", "1.0", "hi"] >>= expectJsonErrorNeedle "--max-budget-usd"
      runJson [] ["--autocompact", "50k", "hi"] >>= expectJsonErrorNeedle "--autocompact"
      runJson [] ["--slimline", "hi"] >>= expectJsonErrorNeedle "--slimline"
      runJson [] ["--extended", "hi"] >>= expectJsonErrorNeedle "--extended"
      runJson [] ["--append-system-prompt", "sys", "hi"] >>= expectJsonErrorNeedle "--append-system-prompt"
      runJson [] ["--add-dir", "/tmp", "hi"] >>= expectJsonErrorNeedle "--add-dir"
      runJson [] ["--permission-mode", "plan", "hi"] >>= expectJsonErrorNeedle "--permission-mode plan"
      runJson [] ["/goal", "finish"] >>= expectJsonErrorNeedle "/goal"

      writeWorkspaceFile ws ".hach/settings.json" "{\"permission_rules\":[{\"action\":\"allow\",\"tool\":\"bash\"}]}"
      root <- canonicalizePath ws
      let trust = BC.unpack (LBS.toStrict (Aeson.encode (Aeson.object [Key.fromString root Aeson..= True])))
      runJson [("HACH_GOAL_TRUST", trust)] ["hi"] >>= expectJsonErrorNeedle "permission_rules"
      removeFile (ws </> ".hach/settings.json")

      doesFileExist logFile `shouldReturn` False
      unflagged <- runJson [] ["hi"]
      hrExit unflagged `shouldBe` ExitSuccess
      hrStdout unflagged `shouldContain` "Hello from agy"
      doesFileExist logFile `shouldReturn` True

  it "runs headless turns, saves ACP sidecars, resumes via session/load, and enforces provider locks" $
    withTempHomeSandbox $ \ws -> withInferenceFixture [] $ \fx -> do
      agyBin <- installFakeAgy (takeDirectory ws)
      let logFile = takeDirectory ws </> "agy-session.log"
          envVars =
            [ ("HACH_AGY_BIN", agyBin)
            , ("FAKE_AGY_LOG", logFile)
            , ("OPENROUTER_API_KEY", "billing-canary")
            , ("OPENCODE_API_KEY", "go-billing-canary")
            ]

      res1 <- runHach (hachRun ws ["--no-tui", "--provider", "antigravity", "--permission-mode", "dontAsk", "run task"])
        { hrEnv = envVars }
      hrExit res1 `shouldBe` ExitSuccess
      hrStdout res1 `shouldContain` "Provider:    Antigravity (Google AI subscription)"
      hrStdout res1 `shouldContain` "Tool runner: Antigravity (agy)"
      hrStdout res1 `shouldContain` "Hello from agy"

      sessionsDir <- sandboxSessionsDir ws
      infos <- listSessions sessionsDir
      length infos `shouldBe` 1
      info <- case infos of
        [x] -> pure x
        other -> fail ("Expected 1 session, got " <> show (length other))
      let sid = siId info
      siProvider info `shouldBe` Just "antigravity"
      Right (dest, _) <- resolveSessionLoad ws (SessionSpecific sid)
      loadSessionAcpId dest sid `shouldReturn` Just "acp-sess-1"

      res2 <- runHach (hachRun ws ["--print", "--provider", "antigravity", "--continue", "follow up"])
        { hrEnv = envVars }
      hrExit res2 `shouldBe` ExitSuccess
      hrStdout res2 `shouldContain` "Resumed acp-sess-1"

      switchOut <- runHach (hachRun ws ["--print", "--provider", "openrouter", "--continue", "--base-url", T.unpack (fixtureBaseUrl fx), "switch"])
        { hrEnv = envVars }
      hrExit switchOut `shouldBe` ExitFailure 1
      hrStdout switchOut `shouldContain` "This session uses Antigravity. Start a new session to use another provider."
      fixtureRequests fx `shouldReturn` []

      removeFile (sessionsDir </> T.unpack sid <> ".acp.json")
      missingSidecar <- runHach (hachRun ws ["--print", "--provider", "antigravity", "--continue", "after delete"])
        { hrEnv = envVars }
      hrExit missingSidecar `shouldBe` ExitFailure 1
      hrStdout missingSidecar `shouldContain` "no saved ACP session ID"

      writeWorkspaceFile ws ".agents/sessions/or-sess.meta.json"
        "{\"id\":\"or-sess\",\"created_at\":\"2099-01-01\",\"model\":\"or-model\",\"provider\":\"openrouter\",\"turns\":1}"
      writeWorkspaceFile ws ".agents/sessions/or-sess.jsonl"
        "{\"role\":\"assistant\",\"content\":\"or reply\"}\n"
      switchIn <- runHach (hachRun ws ["--print", "--provider", "antigravity", "--session-id", "or-sess", "switch in"])
        { hrEnv = envVars }
      hrExit switchIn `shouldBe` ExitFailure 1
      hrStdout switchIn `shouldContain` "This session uses openrouter. Start a new session to use Antigravity."

  it "keeps the saved ACP sidecar when a headless transcript save fails" $
    withTempHomeSandbox $ \ws -> do
      agyBin <- installFakeAgy (takeDirectory ws)
      let run args extraEnv = runHach (hachRun ws (["--print", "--provider", "antigravity"] ++ args))
            { hrEnv = ("HACH_AGY_BIN", agyBin) : extraEnv }
      first <- run ["run task"] []
      hrExit first `shouldBe` ExitSuccess
      hrStdout first `shouldContain` "Hello from agy"
      sessionsDir <- sandboxSessionsDir ws
      [info] <- listSessions sessionsDir
      let sid = siId info
          transcript = sessionsDir </> T.unpack sid <> ".jsonl"
      Right (dest, _) <- resolveSessionLoad ws (SessionSpecific sid)
      loadSessionAcpId dest sid `shouldReturn` Just "acp-sess-1"

      resumed <- run ["--continue", "follow up"] [("FAKE_AGY_BLOCK_TRANSCRIPT", transcript)]
      hrExit resumed `shouldBe` ExitSuccess
      hrStdout resumed `shouldContain` "Resumed acp-sess-2"
      hrStderr resumed `shouldContain` "Session save error:"
      hrStderr resumed `shouldContain` transcript
      loadSessionAcpId dest sid `shouldReturn` Just "acp-sess-1"

  it "surfaces auth and quota errors without API-key fallback or empty session creation (Issue #436)" $
    withSandbox $ \ws -> withInferenceFixture [] $ \fx -> do
      agyBin <- installFakeAgy (takeDirectory ws)
      writeWorkspaceFile ws ".agents/sessions/prior.meta.json"
        "{\"id\":\"prior\",\"created_at\":\"2020-01-01\",\"model\":\"billed-model\",\"provider\":\"openrouter\",\"turns\":1}"
      writeWorkspaceFile ws ".agents/sessions/prior.jsonl"
        "{\"role\":\"assistant\",\"content\":\"prior reply\"}\n"
      let baseEnv =
            [ ("HACH_AGY_BIN", agyBin)
            , ("OPENROUTER_API_KEY", "billing-canary")
            , ("OPENROUTER_MODEL", "billed-model")
            , ("OPENAI_BASE_URL", T.unpack (fixtureBaseUrl fx))
            ]

      authRes <- runHach (hachRun ws ["--print", "--output-format", "json", "--provider", "antigravity", "hi"])
        { hrEnv = ("FAKE_AGY_MODE", "auth-error") : baseEnv }
      hrExit authRes `shouldBe` ExitFailure 1
      hrStdout authRes `shouldContain` "hach auth login antigravity"
      hrStdout authRes `shouldContain` "will not fall back to another provider or a billed API key"

      quotaRes <- runHach (hachRun ws ["--print", "--output-format", "json", "--provider", "antigravity", "hi"])
        { hrEnv = ("FAKE_AGY_MODE", "quota-error") : baseEnv }
      hrExit quotaRes `shouldBe` ExitFailure 1
      hrStdout quotaRes `shouldContain` "quota"
      hrStdout quotaRes `shouldContain` "will not fall back to a billed API key"

      fixtureRequests fx `shouldReturn` []
      sessionsDir <- sandboxSessionsDir ws
      listSessions sessionsDir `shouldReturn` []

  it "streams replies, mediates approvals, switches models, rotates sessions, and cancels in a PTY TUI" $
    withSandbox $ \ws -> do
      agyBin <- installFakeAgy (takeDirectory ws)
      let logFile = takeDirectory ws </> "agy-tui.log"
          extraEnv =
            [ ("HACH_AGY_BIN", agyBin)
            , ("FAKE_AGY_LOG", logFile)
            , ("FAKE_AGY_MODE", "tui")
            , ("TERM", "xterm-256color")
            ]
      withAgyPtyTui ws extraEnv ["--provider", "antigravity"] $ \tui -> do
        awaitPtyText tui "✻ agy"
        awaitPtyText tui "Tools are executed by Antigravity (agy), not Hach."

        submitPtyLine tui "/status"
        awaitPtyText tui "Tool runner: Antigravity (agy)"

        submitPtyLine tui "/goal test"
        awaitPtyText tui "/goal is not supported when Antigravity (agy) runs tools."

        submitPtyLine tui "/plan"
        awaitPtyText tui "Plan mode is not supported when Antigravity (agy) runs tools."

        submitPtyLine tui "run tool"
        awaitPtyText tui "Antigravity approval required"
        sendPtyBytes tui "y"
        awaitPtyText tui "TUI turn done"
        awaitPtyText tui "run_command"
        awaitPtyText tui "✓ success"

        submitPtyLine tui "/model gemini-4-pro"
        awaitPtyText tui "Model switched to: gemini-4-pro"

        submitPtyLine tui "/clear"
        awaitFileInfix logFile "method=session/close"

        submitPtyLine tui "hang now"
        awaitPtyText tui "Streaming before cancel"
        sendPtyBytes tui "\ESC"
        awaitPtyText tui "✖ error: Turn cancelled"
        awaitFileInfix logFile "method=session/cancel"

      logged <- readFile logFile
      logged `shouldContain` "method=session/set_model modelId=gemini-4-pro"
      logged `shouldContain` "method=session/close"
      logged `shouldContain` "method=session/cancel"

  it "hands history to fresh ACP once and renders older ACP tools as history on HTTP" $
    withTempHomeSandbox $ \ws -> withInferenceFixture
      [ replyJson 200 (Aeson.object ["data" Aeson..= ([] :: [Aeson.Value])])
      , replyJson 400 (Aeson.object ["error" Aeson..= ("fixture rejects first HTTP turn" :: T.Text)])
      , completion "HTTP shared-history reply"
      ] $ \fx -> do
        agyBin <- installFakeAgy (takeDirectory ws)
        let logFile = takeDirectory ws </> "agy-mixed.log"
            sid = "legacy-agy"
            info = SessionInfo sid "2020-01-01" "gemini-4-neon-high" 2 0 (Just "antigravity") Nothing
            env = [ ("HACH_AGY_BIN", agyBin), ("FAKE_AGY_LOG", logFile), ("FAKE_AGY_MODE", "tui")
                  , ("TERM", "xterm-256color"), ("OPENAI_BASE_URL", T.unpack (fixtureBaseUrl fx)) ]
        sessionsDir <- defaultSessionsDir ws
        saveSession sessionsDir info
          [ UserMsg "original ACP prompt"
          , AssistantMsg Nothing [ToolCall "old-acp-call" "legacy_tool" "{}"]
          , ToolMsg "old-acp-call" "legacy_tool" "legacy-tool-raw-result"
          , AssistantMsg (Just "original ACP reply") []
          ]
        let sidecar = sessionsDir </> T.unpack sid <> ".acp.json"
        writeFile sidecar "\"acp-sess-legacy\""
        withAgyPtyTui ws env ["--provider", "antigravity", "--continue"] $ \tui -> do
          awaitPtyText tui "original ACP reply"
          submitPtyLine tui "/model openai-compatible hach-fixture"
          awaitPtyText tui "Model switched to: hach-fixture"
          submitPtyLine tui "rejected HTTP turn"
          awaitPtyText tui "OpenAI-compatible API error (HTTP 400)"
          readFile sidecar >>= (`shouldContain` "acp-sess-legacy")
          Just (afterFailure, _) <- loadSession sessionsDir sid
          siProvider afterFailure `shouldBe` Just "antigravity"
          submitPtyLine tui "continue on HTTP"
          awaitPtyText tui "HTTP shared-history reply"
          let waitForRemoval = do
                exists <- doesFileExist sidecar
                when exists (threadDelay 20000 >> waitForRemoval)
          timeout 10000000 waitForRemoval `shouldReturn` Just ()
          submitPtyLine tui "/model antigravity gemini-4-pro"
          awaitPtyText tui "Model switched to: gemini-4-pro"
          submitPtyLine tui "fresh ACP prompt"
          awaitPtyText tui "Antigravity approval required"
          sendPtyBytes tui "y"
          awaitPtyText tui "TUI turn done"
          submitPtyLine tui "next ACP prompt"
          awaitFileInfix logFile "prompt=\"next ACP prompt\""
        [_, httpTurn] <- filter ((== "POST") . crMethod) <$> fixtureRequests fx
        mapM_ (\marker -> crBody httpTurn `shouldSatisfy` BS.isInfixOf marker)
          ["original ACP prompt", "original ACP reply", "Prior ACP tool", "legacy_tool", "continue on HTTP"]
        mapM_ (\marker -> crBody httpTurn `shouldNotSatisfy` BS.isInfixOf marker)
          ["old-acp-call", "legacy-tool-raw-result", "rejected HTTP turn", "\"tool_calls\""]
        logged <- readFile logFile
        [handoff, _] <- pure (filter ("prompt=" `isInfixOf`) (lines logged))
        forM_ ["historical data", "original ACP reply", "legacy_tool", "HTTP shared-history reply", "fresh ACP prompt"] $
          \marker -> handoff `shouldContain` marker
        handoff `shouldNotContain` "legacy-tool-raw-result"
        Just (_, saved) <- loadSession sessionsDir sid
        saved `shouldContain` [UserMsg "fresh ACP prompt"]

  it "hands bounded newest history to ACP without shortening the current request" $
    withSandbox $ \ws -> do
      agyBin <- installFakeAgy (takeDirectory ws)
      let logFile = takeDirectory ws </> "agy-history.log"
          latest = "Newest \"historical\" reply."
          oversized = T.replicate 400 "Ada wrote \"Draft accepted\" in the revision log.\n" <> latest
          request = "Summarize the previous answer, including the last sentence."
          delimiter = "\n\nCurrent user request:\n"
          env = [("HACH_AGY_BIN", agyBin), ("FAKE_AGY_LOG", logFile), ("TERM", "xterm-256color")]
      withInferenceFixture [completion "Older reply", completion oversized] $ \fx -> do
        let args = ["--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "hach-fixture"]
        withAgyPtyTui ws env args $ \tui -> do
          awaitPtyText tui "Prompt (Active)"
          submitPtyLine tui "Older question"
          awaitPtyText tui "Older reply"
          submitPtyLine tui "Newest question"
          awaitPtyText tui (T.unpack latest)
          submitPtyLine tui "/model antigravity gemini-4-pro"
          awaitPtyText tui "Model switched to: gemini-4-pro"
          submitPtyLine tui request
          awaitPtyText tui "Hello from agy"
      [logged] <- filter ("prompt=" `isInfixOf`) . lines <$> readFile logFile
      Just wire <- pure (Aeson.decodeStrict (TE.encodeUtf8 (T.pack (drop 7 logged))))
      let (history, current) = T.breakOn delimiter wire
          rows = drop 1 (T.lines history)
          hasLatestReply (Aeson.Object row) = KM.lookup "role" row == Just (Aeson.String "assistant")
            && case KM.lookup "text" row of
              Just (Aeson.String text) -> latest `T.isSuffixOf` text
              _ -> False
          hasLatestReply _ = False
      T.stripPrefix delimiter current `shouldBe` Just request
      T.length (T.intercalate "\n" rows) `shouldSatisfy` (<= 16000)
      history `shouldNotSatisfy` T.isInfixOf "Older question"
      case traverse (Aeson.decodeStrict . TE.encodeUtf8) rows of
        Just arrays -> unless (any hasLatestReply (concat arrays)) $
          expectationFailure "Current request arrived intact, but ACP got no excerpt from the newest historical reply"
        Nothing -> expectationFailure "ACP history did not contain valid JSON rows"

withAgyPtyTui :: FilePath -> [(String, String)] -> [String] -> (PtyTui -> IO a) -> IO a
withAgyPtyTui ws extraEnv args action = do
  executable <- hachExecutable
  environment <- sandboxEnvironment ws extraEnv
  (master, slave) <- openPseudoTerminal
  masterH <- fdToHandle master
  slaveH <- fdToHandle slave
  mapM_ (\h -> hSetBinaryMode h True >> hSetBuffering h NoBuffering) [masterH, slaveH]
  let command = (proc "/bin/sh" (["-c", "stty rows 50 cols 200 && exec \"$0\" \"$@\"", executable] ++ args))
        { cwd = Just ws
        , env = Just environment
        , std_in = UseHandle slaveH
        , std_out = UseHandle slaveH
        , std_err = UseHandle slaveH
        , new_session = True
        }
  buffer <- newIORef BS.empty
  let pump = do
        chunk <- Ex.try (BS.hGetSome masterH 65536) :: IO (Either SomeException BS.ByteString)
        case chunk of
          Right bytes | not (BS.null bytes) -> atomicModifyIORef' buffer (\b -> (b <> bytes, ())) >> pump
          _ -> pure ()
  bracket (createProcess command) (stop masterH) $ \(_, _, _, ph) ->
    withAsync pump $ \_ -> do
      let tui = PtyTui masterH buffer
      result <- action tui
      sendPtyBytes tui "\DC1"
      exited <- timeout 10000000 (awaitExit ph)
      unless (isJust exited) (expectationFailure "hach TUI did not exit after Ctrl+Q")
      pure result
  where
    stop masterH (_, _, _, ph) = do
      terminateProcess ph
      void (Ex.try (hClose masterH) :: IO (Either SomeException ()))
      void (timeout 5000000 (awaitExit ph))
    awaitExit ph = getProcessExitCode ph >>= maybe (threadDelay 20000 >> awaitExit ph) pure

data PtyTui = PtyTui
  { ptyInput  :: !Handle
  , ptyOutput :: !(IORef BS.ByteString)
  }

sendPtyBytes :: PtyTui -> BS.ByteString -> IO ()
sendPtyBytes tui bytes = BS.hPut (ptyInput tui) bytes >> hFlush (ptyInput tui)

submitPtyLine :: PtyTui -> Text -> IO ()
submitPtyLine tui line = do
  sendPtyBytes tui (TE.encodeUtf8 line)
  sendPtyBytes tui "\r"

awaitPtyText :: PtyTui -> String -> IO ()
awaitPtyText tui needle = do
  found <- timeout 30000000 loop
  unless (isJust found) $ do
    screen <- stripAnsi . T.unpack . TE.decodeUtf8With TEE.lenientDecode <$> readIORef (ptyOutput tui)
    expectationFailure ("PTY TUI never showed " <> show needle <> "; tail:\n" <> drop (max 0 (length screen - 3000)) screen)
  where
    loop = do
      screen <- stripAnsi . T.unpack . TE.decodeUtf8With TEE.lenientDecode <$> readIORef (ptyOutput tui)
      unless (needle `isInfixOf` screen) (threadDelay 20000 >> loop)

awaitFileInfix :: FilePath -> String -> IO ()
awaitFileInfix path needle = do
  found <- timeout 10000000 loop
  unless (isJust found) $
    expectationFailure ("Log file never recorded " <> show needle)
  where
    loop = do
      exists <- doesFileExist path
      matched <- if exists then (needle `isInfixOf`) <$> readFile path else pure False
      unless matched (threadDelay 20000 >> loop)

stripAnsi :: String -> String
stripAnsi = go
  where
    go ('\ESC' : '[' : rest) = go (drop 1 (dropWhile (not . isFinal) rest))
    go ('\ESC' : ']' : rest) = go (drop 1 (dropWhile (/= '\BEL') rest))
    go ('\ESC' : c : _ : rest) | c `elem` ("()*+" :: String) = go rest
    go ('\ESC' : _ : rest) = go rest
    go (c : rest) = c : go rest
    go [] = []
    isFinal c = c >= '@' && c <= '~'

installFakeAgy :: FilePath -> IO FilePath
installFakeAgy homePath = do
  let scriptPath = homePath </> "fake-agy.py"
      flags = defaultFileFlags { cloexec = True, creat = Just 0o700, trunc = True }
  Ex.bracket (openFd scriptPath WriteOnly flags >>= fdToHandle) hClose $ \h ->
    BS.hPut h (TE.encodeUtf8 (T.pack fakeAgyPython))
  pure scriptPath

withStalledAgy :: String -> (FilePath -> [(String, String)] -> IO () -> IO ()) -> IO ()
withStalledAgy method action = withSandbox $ \ws -> do
  agyBin <- installFakeAgy (takeDirectory ws)
  let pidFile = takeDirectory ws </> "stalled-agy.pids"
      armedFile = pidFile <> ".armed"
      env = [("HACH_AGY_BIN", agyBin), ("FAKE_AGY_STALL", method), ("FAKE_AGY_PIDS", pidFile)]
      readPids = do
        exists <- doesFileExist pidFile
        if exists then do
          contents <- BS.readFile pidFile
          case traverse readMaybe (words (BC.unpack contents)) of
            Just [parent, child] | parent > 1 && child > 1 && parent /= child -> pure [parent, child]
            _ -> fail (method <> ": invalid ACP fixture PID file: " <> show contents)
        else pure []
      awaitExit pids = do
        alive <- liveFixturePids pids
        unless (null alive) (threadDelay 20000 >> awaitExit pids)
      checkExited = do
        pids <- readPids
        case pids of
          [parent, child] -> do
            stopped <- timeout 2000000 (awaitExit pids)
            when (stopped == Nothing) $ do
              alive <- liveFixturePids pids
              expectationFailure (method <> ": ACP parent " <> show parent <> ", sleep child " <> show child
                <> "; live PIDs after timeout: " <> show alive)
          _ -> expectationFailure (method <> ": ACP fixture never reached the stalled method")
      cleanup = do
        removeFile armedFile
        pids <- readPids
        survivors <- liveFixturePids pids
        forM_ (reverse survivors) $ \pid -> do
          stopped <- tryIO (signalProcess sigKILL pid)
          case stopped of
            Left err | not (isDoesNotExistError err) -> ioError err
            _ -> pure ()
        timeout 2000000 (awaitExit pids) `shouldReturn` Just ()
  bracket (writeFile armedFile "") (const cleanup) $ \_ -> action ws env checkExited

liveFixturePids :: [ProcessID] -> IO [ProcessID]
liveFixturePids [] = pure []
liveFixturePids pids = do
  (status, out, err) <- readProcessWithExitCode "/bin/ps"
    (["-o", "pid=", "-o", "stat="] ++ concatMap (\pid -> ["-p", show pid]) pids) ""
  case (status, err) of
    (ExitFailure 1, "") | null (words out) -> pure []
    (ExitSuccess, "") -> concat <$> traverse liveRow (lines out)
    _ -> fail ("ps could not inspect ACP fixture processes: " <> show (status, out, err))
  where
    liveRow row = case words row of
      [_, 'Z':_] -> pure []
      [pid, _] | Just parsed <- readMaybe pid, parsed `elem` pids -> pure [parsed]
      _ -> fail ("unexpected ps output for ACP fixture: " <> row)

fakeAgyPython :: String
fakeAgyPython = unlines
  [ "#!/usr/bin/env python3"
  , "import json, os, subprocess, sys, time"
  , ""
  , "log_path = os.environ.get('FAKE_AGY_LOG')"
  , "mode = os.environ.get('FAKE_AGY_MODE', 'normal')"
  , "assert 'OPENCODE_API_KEY' not in os.environ, 'Go credential reached agy'"
  , ""
  , "def log(msg):"
  , "    if log_path:"
  , "        with open(log_path, 'a', encoding='utf-8') as f:"
  , "            f.write(msg + '\\n')"
  , ""
  , "def send(obj):"
  , "    sys.stdout.write(json.dumps(obj) + '\\n')"
  , "    sys.stdout.flush()"
  , ""
  , "def stall():"
  , "    path = os.environ['FAKE_AGY_PIDS']"
  , "    child = subprocess.Popen(['/bin/sleep', '60'], stdin=subprocess.DEVNULL, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)"
  , "    try:"
  , "        with open(path + '.tmp', 'w', encoding='ascii') as f:"
  , "            f.write(f'{os.getpid()} {child.pid}\\n')"
  , "        os.replace(path + '.tmp', path)"
  , "        if os.path.exists(path + '.armed'):"
  , "            time.sleep(60)"
  , "    finally:"
  , "        child.kill()"
  , "        child.wait()"
  , ""
  , "log(f'argv={sys.argv[1:]}')"
  , "if sys.argv[1:] == ['acp', '--login']:"
  , "    sys.exit(1 if mode == 'login-fail' else 0)"
  , ""
  , "session_counter = 0"
  , "current_sid = 'acp-sess-1'"
  , "for raw in sys.stdin:"
  , "    line = raw.strip()"
  , "    if not line:"
  , "        continue"
  , "    msg = json.loads(line)"
  , "    method = msg.get('method')"
  , "    rid = msg.get('id')"
  , "    params = msg.get('params') or {}"
  , "    if method == os.environ.get('FAKE_AGY_STALL', ''):"
  , "        stall()"
  , "        break"
  , "    if method == 'initialize':"
  , "        send({'jsonrpc': '2.0', 'id': rid, 'result': {'protocolVersion': 1, 'agentCapabilities': {'loadSession': True}}})"
  , "    elif method == 'session/new':"
  , "        session_counter += 1"
  , "        current_sid = f'acp-sess-{session_counter}'"
  , "        send({'jsonrpc': '2.0', 'id': rid, 'result': {'sessionId': current_sid, 'models': {'availableModels': [{'modelId': 'gemini-4-neon-high'}, {'modelId': 'gemini-4-pro'}], 'currentModelId': 'gemini-4-neon-high'}}})"
  , "    elif method == 'session/load':"
  , "        current_sid = params.get('sessionId', 'loaded')"
  , "        blocked_transcript = os.environ.get('FAKE_AGY_BLOCK_TRANSCRIPT')"
  , "        if blocked_transcript:"
  , "            os.rename(blocked_transcript, blocked_transcript + '.before')"
  , "            os.mkdir(blocked_transcript)"
  , "            current_sid = 'acp-sess-2'"
  , "        send({'jsonrpc': '2.0', 'id': rid, 'result': {'sessionId': current_sid, 'models': {'availableModels': [{'modelId': 'gemini-4-neon-high'}, {'modelId': 'gemini-4-pro'}], 'currentModelId': 'gemini-4-neon-high'}}})"
  , "    elif method == 'session/set_model':"
  , "        log(f\"method=session/set_model modelId={params.get('modelId')}\")"
  , "        send({'jsonrpc': '2.0', 'id': rid, 'result': {}})"
  , "    elif method == 'session/close':"
  , "        log('method=session/close')"
  , "        send({'jsonrpc': '2.0', 'id': rid, 'result': {}})"
  , "    elif method == 'session/cancel':"
  , "        log('method=session/cancel')"
  , "    elif method == 'session/prompt':"
  , "        sid = params.get('sessionId', current_sid)"
  , "        prompt_text = ''.join(p.get('text', '') for p in params.get('prompt', []))"
  , "        log('prompt=' + json.dumps(prompt_text))"
  , "        if mode == 'auth-error':"
  , "            send({'jsonrpc': '2.0', 'id': rid, 'error': {'code': -32000, 'message': 'Authentication required'}})"
  , "        elif mode == 'quota-error':"
  , "            send({'jsonrpc': '2.0', 'id': rid, 'error': {'code': -32603, 'message': 'RESOURCE_EXHAUSTED: 429 quota exceeded'}})"
  , "        elif mode == 'tui':"
  , "            if 'hang' in prompt_text:"
  , "                send({'jsonrpc': '2.0', 'method': 'session/update', 'params': {'sessionId': sid, 'update': {'sessionUpdate': 'agent_message_chunk', 'content': {'type': 'text', 'text': 'Streaming before cancel'}}}})"
  , "                while True:"
  , "                    nxt = sys.stdin.readline()"
  , "                    if not nxt:"
  , "                        break"
  , "                    nmsg = json.loads(nxt)"
  , "                    if nmsg.get('method') == 'session/cancel':"
  , "                        log('method=session/cancel')"
  , "                        send({'jsonrpc': '2.0', 'id': rid, 'result': {'stopReason': 'cancelled'}})"
  , "                        break"
  , "            else:"
  , "                send({'jsonrpc': '2.0', 'id': 'perm-1', 'method': 'session/request_permission', 'params': {'sessionId': sid, 'toolCall': {'toolCallId': 'tc-1', 'name': 'run_command', 'kind': 'execute', 'status': 'pending', 'rawInput': {'command': 'echo ok'}}, 'options': [{'optionId': 'allow', 'name': 'Allow', 'kind': 'allow_once'}, {'optionId': 'deny', 'name': 'Deny', 'kind': 'reject_once'}]}})"
  , "                perm_resp = json.loads(sys.stdin.readline())"
  , "                send({'jsonrpc': '2.0', 'method': 'session/update', 'params': {'sessionId': sid, 'update': {'sessionUpdate': 'tool_call_update', 'toolCallId': 'tc-1', 'status': 'completed', 'rawOutput': 'ok\\n'}}})"
  , "                send({'jsonrpc': '2.0', 'method': 'session/update', 'params': {'sessionId': sid, 'update': {'sessionUpdate': 'agent_message_chunk', 'content': {'type': 'text', 'text': 'TUI turn done'}}}})"
  , "                send({'jsonrpc': '2.0', 'id': rid, 'result': {'stopReason': 'end_turn'}})"
  , "        elif 'follow up' in prompt_text:"
  , "            send({'jsonrpc': '2.0', 'method': 'session/update', 'params': {'sessionId': sid, 'update': {'sessionUpdate': 'agent_message_chunk', 'content': {'type': 'text', 'text': f'Resumed {sid}'}}}})"
  , "            send({'jsonrpc': '2.0', 'id': rid, 'result': {'stopReason': 'end_turn'}})"
  , "        else:"
  , "            send({'jsonrpc': '2.0', 'method': 'session/update', 'params': {'sessionId': sid, 'update': {'sessionUpdate': 'agent_message_chunk', 'content': {'type': 'text', 'text': 'Hello from agy'}}}})"
  , "            send({'jsonrpc': '2.0', 'id': rid, 'result': {'stopReason': 'end_turn'}})"
  ]

withTempHomeSandbox :: (FilePath -> IO a) -> IO a
withTempHomeSandbox action = withSandbox $ \ws ->
  bracket (lookupEnv "HOME") (maybe (unsetEnv "HOME") (setEnv "HOME")) $ \_ -> do
    setEnv "HOME" (takeDirectory ws)
    action ws

withPipeClient :: (AcpClient -> Handle -> Handle -> IO a) -> IO a
withPipeClient action = do
  (serverIn, clientIn) <- createPipe
  (clientOut, serverOut) <- createPipe
  hSetBinaryMode serverIn True
  hSetBinaryMode serverOut True
  hSetBuffering serverOut LineBuffering
  client <- startAcpClientWithHandles clientIn clientOut
  action client serverIn serverOut
    `finally` (stopAcpClient client >> hCloseSafe serverIn >> hCloseSafe serverOut)
  where
    hCloseSafe h = void (tryIO (hClose h))
    finally a b = bracket (pure ()) (const b) (const a)

tryIO :: IO a -> IO (Either IOError a)
tryIO = Ex.try

dummyIOEnv :: PermissionMode -> (Text -> Text -> Text -> IO (Maybe PermissionDenial)) -> IO IOEnv
dummyIOEnv mode resolver = do
  let perms = defaultIOEnvPermissions { iopInitialMode = mode }
  conn <- either fail pure (mkInferenceConnection InterfaceAntigravity antigravityEndpoint Nothing)
  env <- newIOEnvWithPermissions perms conn "gemini-4-neon-high" "/tmp" False
  pure env { ioResolveAsk = resolver }

handshakeServer :: Handle -> Handle -> Text -> IO ()
handshakeServer serverIn serverOut sid = do
  Just r1 <- readJsonObj serverIn
  rid1 <- requireField "id" r1
  sendJson serverOut $ Aeson.object
    [ "jsonrpc" Aeson..= ("2.0" :: Text), "id" Aeson..= rid1
    , "result" Aeson..= Aeson.object
        [ "protocolVersion" Aeson..= (1 :: Int)
        , "agentCapabilities" Aeson..= Aeson.object ["loadSession" Aeson..= True]
        ]
    ]
  Just r2 <- readJsonObj serverIn
  rid2 <- requireField "id" r2
  sendJson serverOut $ Aeson.object
    [ "jsonrpc" Aeson..= ("2.0" :: Text), "id" Aeson..= rid2
    , "result" Aeson..= Aeson.object
        [ "sessionId" Aeson..= sid
        , "models" Aeson..= Aeson.object
            [ "availableModels" Aeson..= [Aeson.object ["modelId" Aeson..= ("gemini-4-neon-high" :: Text)]]
            , "currentModelId" Aeson..= ("gemini-4-neon-high" :: Text)
            ]
        ]
    ]

sendPermReq :: Handle -> Text -> Text -> Text -> Text -> Text -> IO ()
sendPermReq serverOut reqId sid tcId tName kind =
  sendJson serverOut $ Aeson.object
    [ "jsonrpc" Aeson..= ("2.0" :: Text)
    , "id" Aeson..= reqId
    , "method" Aeson..= ("session/request_permission" :: Text)
    , "params" Aeson..= Aeson.object
        [ "sessionId" Aeson..= sid
        , "toolCall" Aeson..= Aeson.object
            [ "toolCallId" Aeson..= tcId
            , "name" Aeson..= tName
            , "kind" Aeson..= kind
            , "status" Aeson..= ("pending" :: Text)
            ]
        , "options" Aeson..=
            [ Aeson.object ["optionId" Aeson..= ("allow" :: Text), "name" Aeson..= ("Allow" :: Text), "kind" Aeson..= ("allow_once" :: Text)]
            , Aeson.object ["optionId" Aeson..= ("deny" :: Text), "name" Aeson..= ("Deny" :: Text), "kind" Aeson..= ("reject_once" :: Text)]
            ]
        ]
    ]

sendJson :: Handle -> Aeson.Value -> IO ()
sendJson h v = do
  BS.hPut h (LBS.toStrict (Aeson.encode v) <> "\n")
  hFlush h

readJsonObj :: Handle -> IO (Maybe Aeson.Object)
readJsonObj h = do
  res <- tryIO (BC.hGetLine h)
  case res of
    Left e | isEOFError e -> pure Nothing
           | otherwise -> fail ("Pipe read failed: " <> show e)
    Right line -> case Aeson.eitherDecodeStrict line of
      Right (Aeson.Object o) -> pure (Just o)
      other -> fail ("Expected JSON object on pipe, got " <> show other <> " from " <> T.unpack (TE.decodeUtf8 line))

requireField :: Aeson.Key -> Aeson.Object -> IO Aeson.Value
requireField k o = case KM.lookup k o of
  Just v -> pure v
  Nothing -> fail ("Missing key in JSON object: " <> show k)

modifyTVarList :: TVar [a] -> a -> STM ()
modifyTVarList var x = atomicallyModifyTVarList var x

modifyTVarCount :: TVar Int -> STM ()
modifyTVarCount var = do
  n <- readTVar var
  writeTVar var (n + 1)

atomicallyModifyTVarList :: TVar [a] -> a -> STM ()
atomicallyModifyTVarList var x = do
  xs <- readTVar var
  writeTVar var (x : xs)

waitUntilUpdates :: TVar [AcpSessionUpdate] -> Int -> IO ()
waitUntilUpdates var n = atomically $ do
  xs <- readTVar var
  if length xs >= n then pure () else retry

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False
