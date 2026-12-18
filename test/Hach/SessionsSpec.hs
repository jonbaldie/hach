{-# LANGUAGE OverloadedStrings #-}

module Hach.SessionsSpec (spec) where

import Hach.Core (AgentAlgebra(..))
import Hach.Inference (InferenceInterface(InterfaceChatGPT), mkInferenceConnection, openAIBaseUrl, openRouterConnection)
import Hach.Interpreter.IO (ioAlgebra, newIOEnv)
import Hach.InferenceFixture (withSandbox, sandboxSessionsDir)
import Hach.Sessions
import Hach.Types
import Hach.TUI.State (updateTui)
import Hach.TUI.Types
import Control.Exception (AsyncException(UserInterrupt), SomeException, bracket, throw, try)
import Control.Monad (forM_)
import Data.Bits ((.&.))
import Data.Text (Text)
import System.Directory (createDirectory, createDirectoryIfMissing, createDirectoryLink, doesDirectoryExist, listDirectory)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>), takeDirectory)
import System.Posix.Files (fileMode, getFileStatus, setFileMode)
import Test.Hspec

withSessionWorkspace :: (FilePath -> IO a) -> IO a
withSessionWorkspace action = withSandbox $ \workspace ->
  bracket (lookupEnv "HOME") (maybe (unsetEnv "HOME") (setEnv "HOME")) $ \_ -> do
    setEnv "HOME" (takeDirectory workspace)
    action workspace

spec :: Spec
spec = describe "Hach.Sessions" $ do
  let connection = openRouterConnection "fixture-key"
  around withSessionWorkspace $ do
    it "saves and reloads interpreter sessions outside the workspace" $ \testDir -> do
      env <- newIOEnv "dummy-key" "test-model" testDir False
      let alg = ioAlgebra env
          sInfo = SessionInfo "session-prot-1" "2026-09-06T12:00:00Z" "model-a" 1 0.01 Nothing Nothing
      _ <- interpSaveSession alg sInfo
      dir <- sandboxSessionsDir testDir
      let stored = [dir, dir </> "session-prot-1.meta.json", dir </> "session-prot-1.jsonl"]
      forM_ stored $ \path -> do
        status <- getFileStatus path
        fileMode status .&. 0o077 `shouldBe` 0
      listDirectory testDir `shouldReturn` []
      interpLoadSession alg "session-prot-1" `shouldReturn` Just sInfo

    it "keeps the interpreter alive when session persistence fails" $ \testDir -> do
      let sInfo = SessionInfo "session-unwritable-1" "2026-09-06T12:00:00Z" "model-a" 1 0.01 Nothing Nothing
      writeFile (takeDirectory testDir </> ".hach") "blocked"
      env <- newIOEnv "dummy-key" "test-model" testDir False
      result <- try (interpSaveSession (ioAlgebra env) sInfo) :: IO (Either SomeException Text)
      case result of
        Left ex -> expectationFailure ("Session persistence threw: " <> show ex)
        Right sid -> sid `shouldBe` siId sInfo


    it "saves and reloads a session transcript faithfully" $ \ws -> do
      testDir <- defaultSessionsDir ws
      let sInfo = SessionInfo
            { siId = "test-session-123"
            , siCreatedAt = "2026-09-06T10:00:00Z"
            , siModel = "~anthropic/claude-opus-latest"
            , siTurns = 2
            , siCostUsd = 0.05
            , siProvider = Just "chatgpt"
            , siDisplayedUsage = Nothing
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

    it "propagates UserInterrupt during transcript encoding without publishing new spend" $ \ws -> do
      testDir <- defaultSessionsDir ws
      let previous = SessionInfo "interrupted" "2026-09-06T12:00:00Z" "model-a" 1 0.25 Nothing Nothing
          history = [UserMsg "first", AssistantMsg (Just "saved") []]
          interrupted = history ++ [AssistantMsg (Just (throw UserInterrupt)) []]
      saveSession testDir previous history
      saveSession testDir (previous { siTurns = 2, siCostUsd = 0.75 }) interrupted
        `shouldThrow` (== UserInterrupt)
      loadSession testDir (siId previous) `shouldReturn` Just (previous, history)

    it "lists recorded sessions ordered by recency" $ \ws -> do
      testDir <- defaultSessionsDir ws
      let s1 = SessionInfo "s1" "2026-09-06T10:00:00Z" "model-a" 1 0.01 Nothing Nothing
          s2 = SessionInfo "s2" "2026-09-06T11:00:00Z" "model-a" 2 0.02 Nothing Nothing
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
    around withSessionWorkspace $ do
      it "creates the private directory for the canonical UTF-8 workspace path" $ \ws -> do
        let project = takeDirectory ws </> "projet-λ"
            alias = takeDirectory ws </> "alias"
        createDirectory project
        createDirectoryLink project alias
        expected <- sandboxSessionsDir project
        defaultSessionsDir alias `shouldReturn` expected
        doesDirectoryExist expected `shouldReturn` True
        listDirectory project `shouldReturn` []

      it "refuses a HOME inside the workspace without creating a store" $ \ws -> do
        createDirectory (ws </> ".git")
        setEnv "HOME" ws
        defaultSessionsDir ws `shouldThrow` anyIOException
        listDirectory ws `shouldReturn` [".git"]

      it "reads a legacy workspace session when the home store is unusable" $ \ws -> do
        let sessions = ws </> ".agents" </> "sessions"
        createDirectory (takeDirectory ws </> ".git")
        createDirectoryIfMissing True sessions
        writeFile (sessions </> "legacy-1.meta.json")
          "{\"id\":\"legacy-1\",\"created_at\":\"2026-09-18T09:00:00Z\",\"model\":\"m\",\"turns\":1,\"cost_usd\":0.0}"
        writeFile (sessions </> "legacy-1.jsonl")
          "{\"role\":\"user\",\"content\":\"Codeword PLATYPUS\"}\n"
        forM_ [SessionContinue, SessionSpecific "legacy-1"] $ \target -> do
          res <- resolveSessionLoad ws target
          case res of
            Right (_, Just (info, msgs)) -> do
              siId info `shouldBe` "legacy-1"
              msgs `shouldBe` [UserMsg "Codeword PLATYPUS"]
            other -> expectationFailure ("Expected legacy session, got " <> show (fmap snd other))

      it "still reports the store failure when the home store is unusable and no legacy session exists" $ \ws -> do
        createDirectory (takeDirectory ws </> ".git")
        forM_ [SessionContinue, SessionSpecific "ghost"] $ \target ->
          resolveSessionLoad ws target `shouldReturn` Left "Cannot access private session storage."

      it "restores no goal when the home store is unusable" $ \ws -> do
        createDirectory (takeDirectory ws </> ".git")
        dest <- resolveSessionLoad ws SessionNone
        case dest of
          Right (d, _) -> do
            loadSessionGoal d "legacy-1" `shouldReturn` Nothing
            loadSessionGoal d "../escape" `shouldThrow` anyIOException
          Left err -> expectationFailure err

      it "refuses a symlink at the session storage root" $ \ws -> do
        let root = takeDirectory ws </> ".hach"
        createDirectoryLink ws root
        defaultSessionsDir ws `shouldThrow` anyIOException
        listDirectory ws `shouldReturn` []

      it "refuses an existing project session directory that others can write" $ \ws -> do
        dir <- defaultSessionsDir ws
        setFileMode dir 0o777
        defaultSessionsDir ws `shouldThrow` anyIOException
        listDirectory dir `shouldReturn` []

      it "resolves session target from CLI flags correctly" $ \_ -> do
        resolveSessionTarget False False Nothing `shouldBe` SessionNone
        resolveSessionTarget True False Nothing `shouldBe` SessionContinue
        resolveSessionTarget False True Nothing `shouldBe` SessionContinue
        resolveSessionTarget False False (Just "s-1") `shouldBe` SessionSpecific "s-1"
        resolveSessionTarget True False (Just "s-1") `shouldBe` SessionSpecific "s-1"

      it "reports failure when continuing without stored sessions in workspace" $ \wsDir -> do
        res <- resolveSessionLoad wsDir SessionContinue
        res `shouldBe` Left "No stored session found in workspace."

      it "reports failure when loading non-existent specific session ID" $ \wsDir -> do
        res <- resolveSessionLoad wsDir (SessionSpecific "ghost")
        res `shouldBe` Left "No stored session found for session ID: ghost"

      it "saves and loads workspace sessions end-to-end" $ \wsDir -> do
        let sInfo = SessionInfo "ws-sess-1" "2026-09-18T10:00:00Z" "model-x" 1 0.01 Nothing Nothing
            msgs = [UserMsg "First question", AssistantMsg (Just "First answer") []]
        saveWorkspaceSession wsDir sInfo msgs
        latestId <- getLatestWorkspaceSessionId wsDir
        latestId `shouldBe` Just "ws-sess-1"

        loadRes <- resolveSessionLoad wsDir SessionContinue
        case loadRes of
          Left err -> expectationFailure ("Failed to load session: " <> err)
          Right (_, Nothing) -> expectationFailure "Expected Just session"
          Right (_, Just (loadedInfo, loadedMsgs)) -> do
            siId loadedInfo `shouldBe` "ws-sess-1"
            loadedMsgs `shouldBe` msgs

      it "builds session history combining system prompt, prior turns, and new prompt" $ \_ -> do
        let prior = [SystemMsg "old sys", UserMsg "q1", AssistantMsg (Just "a1") []]
            built = buildSessionHistory "new sys" (Just prior) "q2"
        built `shouldBe`
          [ SystemMsg "new sys"
          , UserMsg "q1"
          , AssistantMsg (Just "a1") []
          , UserMsg "q2"
          ]

      it "drops trailing non-assistant messages from prior history when building new turn" $ \_ -> do
        let prior = [SystemMsg "old sys", UserMsg "q1", AssistantMsg (Just "a1") [], UserMsg "unanswered"]
            built = buildSessionHistory "new sys" (Just prior) "q2"
        built `shouldBe`
          [ SystemMsg "new sys"
          , UserMsg "q1"
          , AssistantMsg (Just "a1") []
          , UserMsg "q2"
          ]

      it "resumes a session that ended on unresolved tool_calls without a user following them" $ \_ -> do
        let danglingCall = ToolCall "call_abc" "read_file" "{\"path\":\"README.md\"}"
            prior =
              [ SystemMsg "old sys"
              , UserMsg "Use the read_file tool to read README.md"
              , AssistantMsg (Just "I'll read it.") [danglingCall]
              ]
            built = buildSessionHistory "new sys" (Just prior) "Please continue."
        openaiToolCallContractHolds built `shouldBe` True

      it "keeps matching tool results when saving a run that stopped after tool execution" $ \wsDir -> do
        Right (dest, _) <- resolveSessionLoad wsDir SessionNone
        let call = ToolCall "call_abc" "read_file" "{\"path\":\"README.md\"}"
            history =
              [ SystemMsg "sys"
              , UserMsg "read README"
              , AssistantMsg (Just "I'll read it.") [call]
              , ToolMsg "call_abc" "read_file" "hello"
              ]
        saveRunSession dest "sess-164-tools" connection "test-model" Nothing 0 Nothing history `shouldReturn` True
        mLoaded <- loadWorkspaceSession wsDir "sess-164-tools"
        case mLoaded of
          Nothing -> expectationFailure "Expected saved session"
          Just (_, loaded) -> do
            openaiToolCallContractHolds loaded `shouldBe` True
            let resumed = buildSessionHistory "sys" (Just loaded) "Please continue."
            openaiToolCallContractHolds resumed `shouldBe` True

      it "saves a mid-tool-call stop so resume does not follow tool_calls with a user message" $ \wsDir -> do
        Right (dest, _) <- resolveSessionLoad wsDir SessionNone
        let danglingCall = ToolCall "call_abc" "read_file" "{\"path\":\"README.md\"}"
            history =
              [ SystemMsg "sys"
              , UserMsg "Use the read_file tool to read README.md"
              , AssistantMsg (Just "I'll read it.") [danglingCall]
              ]
        saveRunSession dest "sess-164-dangling" connection "test-model" Nothing 0 Nothing history `shouldReturn` True
        mLoaded <- loadWorkspaceSession wsDir "sess-164-dangling"
        case mLoaded of
          Nothing -> expectationFailure "Expected saved session"
          Just (_, loaded) -> do
            openaiToolCallContractHolds loaded `shouldBe` True
            let resumed = buildSessionHistory "sys" (Just loaded) "Please continue."
            openaiToolCallContractHolds resumed `shouldBe` True

    around withSessionWorkspace $ describe "saved session cost (Issue #253)" $ do
      let history = [SystemMsg "sys", UserMsg "Reply OK", AssistantMsg (Just "OK") []]

      it "records the run's reported spend for a new session" $ \wsDir -> do
        Right (dest, _) <- resolveSessionLoad wsDir SessionNone
        saveRunSession dest "sess-253-new" connection "test-model" Nothing 0.25 Nothing history `shouldReturn` True
        fmap (siCostUsd . fst) <$> loadWorkspaceSession wsDir "sess-253-new"
          `shouldReturn` Just 0.25

      it "restores known legacy spend without inferring token counts or zero cost" $ \wsDir -> do
        Right (dest, _) <- resolveSessionLoad wsDir SessionNone
        saveRunSession dest "legacy-paid" connection "test-model" Nothing 0.25 Nothing history `shouldReturn` True
        saveRunSession dest "legacy-zero" connection "test-model" Nothing 0 Nothing history `shouldReturn` True
        Just (paid, _) <- loadWorkspaceSession wsDir "legacy-paid"
        Just (zero, _) <- loadWorkspaceSession wsDir "legacy-zero"
        restoredSessionUsage (Just paid) `shouldBe` initialSessionTokenUsage { stuTotalCost = Just 0.25 }
        restoredSessionUsage (Just zero) `shouldBe` initialSessionTokenUsage

      it "restores an explicitly reset display without resetting the ledger" $ \wsDir -> do
        Right (dest, _) <- resolveSessionLoad wsDir SessionNone
        let usage = addUsageToSession ((mkTokenUsage 10 5 15) { tuCost = Just 0.25 }) False initialSessionTokenUsage
        saveRunSession dest "reset" connection "test-model" Nothing 0.25 (Just usage) history `shouldReturn` True
        Just (previous, _) <- loadWorkspaceSession wsDir "reset"
        saveRunSession dest "reset" connection "test-model" (Just previous) 0
          (Just initialSessionTokenUsage) history `shouldReturn` True
        Just (reset, _) <- loadWorkspaceSession wsDir "reset"
        restoredSessionUsage (Just reset) `shouldBe` initialSessionTokenUsage
        siCostUsd reset `shouldBe` 0.25

      it "preserves a reported zero cost and its critic attribution on reload" $ \wsDir -> do
        Right (dest, _) <- resolveSessionLoad wsDir SessionNone
        let usage = addCriticUsageToSession ((mkTokenUsage 10 5 15) { tuCost = Just 0 }) initialSessionTokenUsage
        saveRunSession dest "reported-zero" connection "test-model" Nothing 0 (Just usage) history `shouldReturn` True
        Just (reloaded, _) <- loadWorkspaceSession wsDir "reported-zero"
        restoredSessionUsage (Just reloaded) `shouldBe` usage
        stuTotalCost (restoredSessionUsage (Just reloaded)) `shouldBe` Just 0
        stuCriticCost (restoredSessionUsage (Just reloaded)) `shouldBe` Just 0

      it "persists interrupted-only TUI spend with empty history (Issue #278)" $ \wsDir -> do
        Right (dest, _) <- resolveSessionLoad wsDir SessionNone
        let usage c = (mkTokenUsage 10 5 15) { tuCost = Just c }
            s0 = (initialTuiState "test-model" Nothing) { tsStatus = StatusThinking }
            (s1, _) = updateTui (EvHarness (EvLLMResponse Nothing [ToolCall "c1" "read_file" "{}"] (Just (usage 0.25)))) s0
            (s2, _) = updateTui (EvHarness (EvLLMResponse Nothing [ToolCall "c2" "read_file" "{}"] (Just (usage 0.5)))) s1
            (interrupted, _) = updateTui (EvUserKey KeyEsc) s2
            sid = "sess-278-interrupted"
        tsConversation interrupted `shouldBe` []
        tsIncurredSpendUsd interrupted `shouldBe` 0.75
        saveRunSession dest sid connection "test-model" Nothing
          (tsIncurredSpendUsd interrupted) Nothing (tsConversation interrupted) `shouldReturn` True
        loaded <- resolveSessionLoad wsDir (SessionSpecific sid)
        case loaded of
          Right (_, Just (info, messages)) -> do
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
            saveRunSession dest sid connection "test-model" (Just info)
              (tsIncurredSpendUsd cleared) Nothing (tsConversation cleared) `shouldReturn` True
            unchanged <- loadWorkspaceSession wsDir sid
            fmap (\(i, ms) -> (siId i, siTurns i, siCostUsd i, ms)) unchanged
              `shouldBe` Just (sid, 0, 0.75, [])
            saveRunSession dest sid connection "test-model" (Just info) 0.25 Nothing [] `shouldReturn` True
            reloaded <- loadWorkspaceSession wsDir sid
            fmap (\(i, ms) -> (siTurns i, siCostUsd i, ms)) reloaded
              `shouldBe` Just (0, 1.0, [])
          _ -> expectationFailure ("Expected saved zero-turn session, got " <> show loaded)

      it "does not create an unused zero-spend session (Issue #278)" $ \wsDir -> do
        Right (dest, _) <- resolveSessionLoad wsDir SessionNone
        saveRunSession dest "sess-278-unused" connection "test-model" Nothing 0 Nothing [] `shouldReturn` False
        loadWorkspaceSession wsDir "sess-278-unused" `shouldReturn` Nothing
        dir <- defaultSessionsDir wsDir
        listDirectory dir `shouldReturn` []
        listDirectory wsDir `shouldReturn` []

      it "does not create an empty ChatGPT session with zero turns and zero spend (Issue #436)" $ \wsDir -> do
        Right (dest, _) <- resolveSessionLoad wsDir SessionNone
        Right plan <- pure (mkInferenceConnection InterfaceChatGPT openAIBaseUrl Nothing)
        let sid = "plan"
        saveWorkspaceSession wsDir (SessionInfo "older" "2020-01-01" "billed-model" 1 0.25 (Just "openrouter") Nothing) history
        checkpointRunSession dest sid plan "plan-model" Nothing 0 Nothing [] `shouldReturn` False
        loadWorkspaceSession wsDir sid `shouldReturn` Nothing
        saveRunSession dest sid plan "plan-model" Nothing 0 Nothing [SystemMsg "sys", UserMsg "unanswered"]
          `shouldReturn` False
        loadWorkspaceSession wsDir sid `shouldReturn` Nothing
        Right (_, Just (latestInfo, _)) <- resolveSessionLoad wsDir SessionContinue
        siId latestInfo `shouldBe` "older"
        saveRunSession dest sid plan "plan-model" Nothing 0 Nothing history `shouldReturn` True
        Right (_, Just (planInfo, _)) <- resolveSessionLoad wsDir SessionContinue
        (siId planInfo, siProvider planInfo, siModel planInfo, siTurns planInfo)
          `shouldBe` (sid, Just "chatgpt", "plan-model", 1)

      it "adds a resumed run's spend to the saved total" $ \wsDir -> do
        Right (dest, _) <- resolveSessionLoad wsDir SessionNone
        saveRunSession dest "sess-253-resume" connection "test-model" Nothing 0.25 Nothing history `shouldReturn` True
        mFirst <- loadWorkspaceSession wsDir "sess-253-resume"
        let resumedHistory = history ++ [UserMsg "Again", AssistantMsg (Just "OK") []]
        saveRunSession dest "sess-253-resume" connection "test-model" (fmap fst mFirst) 0.5 Nothing resumedHistory
          `shouldReturn` True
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
              gotIds = [cid | m <- tools, Just cid <- [case m of
                ToolMsg cid _ _ -> Just cid
                ToolOutcomeMsg _ cid _ _ -> Just cid
                _ -> Nothing]]
              wantIds = map callId calls
          in gotIds == wantIds && go afterTools
    go (_ : rest) = go rest
    isToolMsg ToolMsg{}        = True
    isToolMsg ToolOutcomeMsg{} = True
    isToolMsg _                = False
