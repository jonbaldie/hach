{-# LANGUAGE OverloadedStrings #-}

module Hach.SessionsSpec (spec) where

import Hach.Core (AgentAlgebra(..))
import Hach.Inference (InferenceInterface(InterfaceChatGPT), mkInferenceConnection, openAIBaseUrl, openRouterConnection)
import Hach.Interpreter.IO (ioAlgebra, newIOEnv)
import Hach.Permissions (isProtectedPath)
import Hach.Sessions
import Hach.Types
import Hach.TUI.State (updateTui)
import Hach.TUI.Types
import Control.Exception (AsyncException(UserInterrupt), SomeException, throw, try)
import Data.Text (Text)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, removeDirectoryRecursive)
import System.FilePath ((</>))
import Test.Hspec

import Control.Monad (when)

spec :: Spec
spec = describe "Hach.Sessions" $ do
  let testDir = "dist-newstyle/test-sessions"
      connection = openRouterConnection "fixture-key"
  around_ (\action -> do
    exists <- doesDirectoryExist testDir
    when exists (removeDirectoryRecursive testDir)
    createDirectoryIfMissing True testDir
    action
    existsAfter <- doesDirectoryExist testDir
    when existsAfter (removeDirectoryRecursive testDir)) $ do

    it "uses protected .agents directory instead of .agent for session persistence in ioAlgebra" $ do
      env <- newIOEnv "dummy-key" "test-model" testDir False
      let alg = ioAlgebra env
          sInfo = SessionInfo "session-prot-1" "2026-09-06T12:00:00Z" "model-a" 1 0.01 Nothing
      _ <- interpSaveSession alg sInfo
      let agentsDir = testDir </> ".agents" </> "sessions"
          agentDir  = testDir </> ".agent" </> "sessions"
      agentsSaved <- doesFileExist (agentsDir </> "session-prot-1.meta.json")
      agentSaved  <- doesDirectoryExist agentDir
      agentsSaved `shouldBe` True
      agentSaved `shouldBe` False
      isProtectedPath (agentsDir </> "session-prot-1.meta.json") `shouldBe` True
      -- Also verify loading via algebra
      mLoaded <- interpLoadSession alg "session-prot-1"
      case mLoaded of
        Just loadedInfo -> siId loadedInfo `shouldBe` "session-prot-1"
        Nothing -> expectationFailure "Expected session to load from .agents"

    it "keeps the interpreter alive when session persistence fails" $ do
      let blockedWorkspace = testDir </> "blocked-workspace"
          sInfo = SessionInfo "session-unwritable-1" "2026-09-06T12:00:00Z" "model-a" 1 0.01 Nothing
      writeFile blockedWorkspace "blocked"
      env <- newIOEnv "dummy-key" "test-model" blockedWorkspace False
      result <- try (interpSaveSession (ioAlgebra env) sInfo) :: IO (Either SomeException Text)
      case result of
        Left ex -> expectationFailure ("Session persistence threw: " <> show ex)
        Right sid -> sid `shouldBe` siId sInfo


    it "saves and reloads a session transcript faithfully" $ do
      let sInfo = SessionInfo
            { siId = "test-session-123"
            , siCreatedAt = "2026-09-06T10:00:00Z"
            , siModel = "~anthropic/claude-opus-latest"
            , siTurns = 2
            , siCostUsd = 0.05
            , siProvider = Just "chatgpt"
            }
          history =
            [ SystemMsg "You are an assistant."
            , UserMsg "Hello world"
            , AssistantMsg (Just "Greetings!") []
            ]
      saveSession testDir sInfo history
      mLoaded <- loadSession testDir "test-session-123"
      case mLoaded of
        Nothing -> expectationFailure "Failed to reload saved session"
        Just (loadedInfo, loadedHistory) -> do
          siId loadedInfo `shouldBe` "test-session-123"
          siModel loadedInfo `shouldBe` "~anthropic/claude-opus-latest"
          siProvider loadedInfo `shouldBe` Just "chatgpt"
          loadedHistory `shouldBe` history

    it "propagates UserInterrupt during transcript encoding without publishing new spend" $ do
      let previous = SessionInfo "interrupted" "2026-09-06T12:00:00Z" "model-a" 1 0.25 Nothing
          history = [UserMsg "first", AssistantMsg (Just "saved") []]
          interrupted = history ++ [AssistantMsg (Just (throw UserInterrupt)) []]
      saveSession testDir previous history
      saveSession testDir (previous { siTurns = 2, siCostUsd = 0.75 }) interrupted
        `shouldThrow` (== UserInterrupt)
      loadSession testDir (siId previous) `shouldReturn` Just (previous, history)

    it "lists recorded sessions ordered by recency" $ do
      let s1 = SessionInfo "s1" "2026-09-06T10:00:00Z" "model-a" 1 0.01 Nothing
          s2 = SessionInfo "s2" "2026-09-06T11:00:00Z" "model-a" 2 0.02 Nothing
      saveSession testDir s1 [UserMsg "First"]
      saveSession testDir s2 [UserMsg "Second"]
      latestId <- getLatestSessionId testDir
      latestId `shouldBe` Just "s2"

  describe "Compaction" $ do
    it "replaces history with summary while preserving system prompt" $ do
      let compacted = makeCompactedHistory (Just "System instructions") "Summary of tasks 1 and 2 completed."
      compacted `shouldBe`
        [ SystemMsg "System instructions"
        , UserMsg "[Context summary of earlier turns]:\nSummary of tasks 1 and 2 completed."
        ]

  describe "Workspace session management (Issue #151)" $ do
    let wsDir = "dist-newstyle/test-workspace-sessions"
    around_ (\action -> do
      exists <- doesDirectoryExist wsDir
      when exists (removeDirectoryRecursive wsDir)
      createDirectoryIfMissing True wsDir
      action
      existsAfter <- doesDirectoryExist wsDir
      when existsAfter (removeDirectoryRecursive wsDir)) $ do

      it "resolves session target from CLI flags correctly" $ do
        resolveSessionTarget False False Nothing `shouldBe` SessionNone
        resolveSessionTarget True False Nothing `shouldBe` SessionContinue
        resolveSessionTarget False True Nothing `shouldBe` SessionContinue
        resolveSessionTarget False False (Just "s-1") `shouldBe` SessionSpecific "s-1"
        resolveSessionTarget True False (Just "s-1") `shouldBe` SessionSpecific "s-1"

      it "reports failure when continuing without stored sessions in workspace" $ do
        res <- resolveSessionLoad wsDir SessionContinue
        res `shouldBe` Left "No stored session found in workspace."

      it "reports failure when loading non-existent specific session ID" $ do
        res <- resolveSessionLoad wsDir (SessionSpecific "ghost")
        res `shouldBe` Left "No stored session found for session ID: ghost"

      it "saves and loads workspace sessions end-to-end" $ do
        let sInfo = SessionInfo "ws-sess-1" "2026-09-18T10:00:00Z" "model-x" 1 0.01 Nothing
            msgs = [UserMsg "First question", AssistantMsg (Just "First answer") []]
        saveWorkspaceSession wsDir sInfo msgs
        latestId <- getLatestWorkspaceSessionId wsDir
        latestId `shouldBe` Just "ws-sess-1"

        loadRes <- resolveSessionLoad wsDir SessionContinue
        case loadRes of
          Left err -> expectationFailure ("Failed to load session: " <> err)
          Right Nothing -> expectationFailure "Expected Just session"
          Right (Just (loadedInfo, loadedMsgs)) -> do
            siId loadedInfo `shouldBe` "ws-sess-1"
            loadedMsgs `shouldBe` msgs

      it "builds session history combining system prompt, prior turns, and new prompt" $ do
        let prior = [SystemMsg "old sys", UserMsg "q1", AssistantMsg (Just "a1") []]
            built = buildSessionHistory "new sys" (Just prior) "q2"
        built `shouldBe`
          [ SystemMsg "new sys"
          , UserMsg "q1"
          , AssistantMsg (Just "a1") []
          , UserMsg "q2"
          ]

      it "drops trailing non-assistant messages from prior history when building new turn" $ do
        let prior = [SystemMsg "old sys", UserMsg "q1", AssistantMsg (Just "a1") [], UserMsg "unanswered"]
            built = buildSessionHistory "new sys" (Just prior) "q2"
        built `shouldBe`
          [ SystemMsg "new sys"
          , UserMsg "q1"
          , AssistantMsg (Just "a1") []
          , UserMsg "q2"
          ]

      it "resumes a session that ended on unresolved tool_calls without a user following them" $ do
        let danglingCall = ToolCall "call_abc" "read_file" "{\"path\":\"README.md\"}"
            prior =
              [ SystemMsg "old sys"
              , UserMsg "Use the read_file tool to read README.md"
              , AssistantMsg (Just "I'll read it.") [danglingCall]
              ]
            built = buildSessionHistory "new sys" (Just prior) "Please continue."
        openaiToolCallContractHolds built `shouldBe` True

      it "keeps matching tool results when saving a run that stopped after tool execution" $ do
        let call = ToolCall "call_abc" "read_file" "{\"path\":\"README.md\"}"
            history =
              [ SystemMsg "sys"
              , UserMsg "read README"
              , AssistantMsg (Just "I'll read it.") [call]
              , ToolMsg "call_abc" "read_file" "hello"
              ]
        saveRunSession wsDir "sess-164-tools" connection "test-model" Nothing 0 history
        mLoaded <- loadWorkspaceSession wsDir "sess-164-tools"
        case mLoaded of
          Nothing -> expectationFailure "Expected saved session"
          Just (_, loaded) -> do
            openaiToolCallContractHolds loaded `shouldBe` True
            let resumed = buildSessionHistory "sys" (Just loaded) "Please continue."
            openaiToolCallContractHolds resumed `shouldBe` True

      it "saves a mid-tool-call stop so resume does not follow tool_calls with a user message" $ do
        let danglingCall = ToolCall "call_abc" "read_file" "{\"path\":\"README.md\"}"
            history =
              [ SystemMsg "sys"
              , UserMsg "Use the read_file tool to read README.md"
              , AssistantMsg (Just "I'll read it.") [danglingCall]
              ]
        saveRunSession wsDir "sess-164-dangling" connection "test-model" Nothing 0 history
        mLoaded <- loadWorkspaceSession wsDir "sess-164-dangling"
        case mLoaded of
          Nothing -> expectationFailure "Expected saved session"
          Just (_, loaded) -> do
            openaiToolCallContractHolds loaded `shouldBe` True
            let resumed = buildSessionHistory "sys" (Just loaded) "Please continue."
            openaiToolCallContractHolds resumed `shouldBe` True

    around_ (\action -> do
      exists <- doesDirectoryExist testDir
      when exists (removeDirectoryRecursive testDir)
      action
      existsAfter <- doesDirectoryExist testDir
      when existsAfter (removeDirectoryRecursive testDir)) $ describe "saved session cost (Issue #253)" $ do
      let wsDir = testDir </> "ws-253"
          history = [SystemMsg "sys", UserMsg "Reply OK", AssistantMsg (Just "OK") []]

      it "records the run's reported spend for a new session" $ do
        saveRunSession wsDir "sess-253-new" connection "test-model" Nothing 0.25 history
        fmap (siCostUsd . fst) <$> loadWorkspaceSession wsDir "sess-253-new"
          `shouldReturn` Just 0.25

      it "persists interrupted-only TUI spend with empty history (Issue #278)" $ do
        let usage c = (mkTokenUsage 10 5 15) { tuCost = Just c }
            s0 = (initialTuiState "test-model" Nothing) { tsStatus = StatusThinking }
            (s1, _) = updateTui (EvHarness (EvLLMResponse Nothing [ToolCall "c1" "read_file" "{}"] (Just (usage 0.25)))) s0
            (s2, _) = updateTui (EvHarness (EvLLMResponse Nothing [ToolCall "c2" "read_file" "{}"] (Just (usage 0.5)))) s1
            (interrupted, _) = updateTui (EvUserKey KeyEsc) s2
            sid = "sess-278-interrupted"
        tsConversation interrupted `shouldBe` []
        tsIncurredSpendUsd interrupted `shouldBe` 0.75
        saveRunSession wsDir sid connection "test-model" Nothing
          (tsIncurredSpendUsd interrupted) (tsConversation interrupted)
        loaded <- resolveSessionLoad wsDir (SessionSpecific sid)
        case loaded of
          Right (Just (info, messages)) -> do
            siTurns info `shouldBe` 0
            siCostUsd info `shouldBe` 0.75
            messages `shouldBe` []
            resolveSessionLoad wsDir SessionContinue `shouldReturn` loaded
            buildSessionHistory "sys" (Just messages) "next"
              `shouldBe` [SystemMsg "sys", UserMsg "next"]
            -- A resumed process starts with zero newly incurred spend. Clearing
            -- its history must retain the loaded cost without counting it twice.
            let (cleared, _) = updateTui (EvSubmit "/clear")
                  ((initialTuiState "test-model" Nothing) { tsConversation = messages })
            saveRunSession wsDir sid connection "test-model" (Just info)
              (tsIncurredSpendUsd cleared) (tsConversation cleared)
            unchanged <- loadWorkspaceSession wsDir sid
            fmap (\(i, ms) -> (siId i, siTurns i, siCostUsd i, ms)) unchanged
              `shouldBe` Just (sid, 0, 0.75, [])
            saveRunSession wsDir sid connection "test-model" (Just info) 0.25 []
            reloaded <- loadWorkspaceSession wsDir sid
            fmap (\(i, ms) -> (siTurns i, siCostUsd i, ms)) reloaded
              `shouldBe` Just (0, 1.0, [])
          _ -> expectationFailure ("Expected saved zero-turn session, got " <> show loaded)

      it "does not create an unused zero-spend session (Issue #278)" $ do
        saveRunSession wsDir "sess-278-unused" connection "test-model" Nothing 0 []
        loadWorkspaceSession wsDir "sess-278-unused" `shouldReturn` Nothing
        doesDirectoryExist (wsDir </> ".agents" </> "sessions") `shouldReturn` False

      it "continues with the ChatGPT provider and model before and after a failed first turn" $ do
        Right plan <- pure (mkInferenceConnection InterfaceChatGPT openAIBaseUrl Nothing)
        let sid = "plan"
            expectPlan messages = do
              Right (Just (info, saved)) <- resolveSessionLoad wsDir SessionContinue
              (siId info, siProvider info, siModel info) `shouldBe` (sid, Just "chatgpt", "plan-model")
              (siTurns info, siCostUsd info, saved) `shouldBe` (0, 0, messages)
        saveWorkspaceSession wsDir (SessionInfo "older" "2020-01-01" "billed-model" 1 0.25 (Just "openrouter")) history
        checkpointRunSession wsDir sid plan "plan-model" Nothing 0 []
        expectPlan []
        saveRunSession wsDir sid plan "plan-model" Nothing 0 [SystemMsg "sys", UserMsg "unanswered"]
        expectPlan [SystemMsg "sys"]

      it "adds a resumed run's spend to the saved total" $ do
        saveRunSession wsDir "sess-253-resume" connection "test-model" Nothing 0.25 history
        mFirst <- loadWorkspaceSession wsDir "sess-253-resume"
        let resumedHistory = history ++ [UserMsg "Again", AssistantMsg (Just "OK") []]
        saveRunSession wsDir "sess-253-resume" connection "test-model" (fmap fst mFirst) 0.5 resumedHistory
        fmap (siCostUsd . fst) <$> loadWorkspaceSession wsDir "sess-253-resume"
          `shouldReturn` Just 0.75


openaiToolCallContractHolds :: [Message] -> Bool
openaiToolCallContractHolds = go
  where
    go [] = True
    go (AssistantMsg _ calls : rest)
      | null calls = go rest
      | otherwise =
          let (tools, afterTools) = span isToolMsg rest
              gotIds = [cid | ToolMsg cid _ _ <- tools]
              wantIds = map callId calls
          in gotIds == wantIds && go afterTools
    go (_ : rest) = go rest
    isToolMsg ToolMsg{} = True
    isToolMsg _         = False
