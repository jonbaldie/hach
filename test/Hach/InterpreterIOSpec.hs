{-# LANGUAGE OverloadedStrings #-}

module Hach.InterpreterIOSpec (spec) where

import Hach.Core (AgentAlgebra (..), agentLoop, goalLoop, foldAgentProgram)
import Hach.Memory (ProjectInitializationResult(..))
import Hach.Env (resolveEffortLevel, resolvePermissionMode)
import Hach.Inference (InferenceInterface(..), mkInferenceConnection, openRouterConnection, saveOpenRouterModelsCache)
import qualified Hach.InferenceFixture as Fixture
import Hach.Interpreter.IO
import Hach.Permissions (isProtectedPath)
import Hach.Settings (Settings (..), defaultSettings, loadLayeredSettings)
import Hach.Paths (workspaceAt)
import Hach.Tools (ReplaceFileContentArgs (..), WriteFileArgs (..), allToolDefs, executeCodingTool, executeReplaceFileContent, executeWriteFile)
import Hach.Types
import Hach.TUI.App
  ( awaitPermissionAsk
  , cancelPermissionAsk
  , newPermissionGate
  , resolveAskWithGate
  , respondPermission
  , runEnvForModel
  )
import Hach.TUI.State (updateTui)
import Hach.TUI.Types
import Control.Concurrent (forkIO, killThread, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.Async (cancel, poll, withAsync)
import Control.Exception (SomeException, bracket, finally, try)
import Control.Monad (forM_, when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (isJust)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory
  ( createDirectoryIfMissing
  , createDirectoryLink
  , createFileLink
  , doesDirectoryExist
  , doesFileExist
  , getTemporaryDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, hFlush, openTempFile, readFile', stderr, stdout)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.Process (callProcess)
import Test.Hspec

spec :: Spec
spec = (renderEventQuietSpec >> evaluatorSpec >>) $ describe "Hach.Interpreter.IO (permission + hook enforcement)" $ do
  let testDir = "dist-newstyle/test-ioperms"
      planPerms = defaultIOEnvPermissions { iopInitialMode = ModePlan }
      bypassPerms = defaultIOEnvPermissions { iopInitialMode = ModeBypassPermissions }
      denyBashPerms = defaultIOEnvPermissions
        { iopRules = [PermissionRule RuleDeny (Just "bash") Nothing]
        }

  around_ (\action -> do
    exists <- doesDirectoryExist testDir
    when exists (removeDirectoryRecursive testDir)
    createDirectoryIfMissing True testDir
    action
    existsAfter <- doesDirectoryExist testDir
    when existsAfter (removeDirectoryRecursive testDir)) $ do

    describe "initializeProjectWorkspace" $ do
      it "uses the active workspace after a worktree switch" $ do
        let activeWorkspace = testDir </> "active-workspace"
        createDirectoryIfMissing True activeWorkspace
        env <- newIOEnv "k" "test-model" testDir False
        writeIORef (ioCurrentWorkspace env) activeWorkspace
        result <- initializeProjectWorkspace env
        result `shouldBe` ProjectInitialized
        doesFileExist (activeWorkspace </> "CLAUDE.md") `shouldReturn` True
        doesFileExist (testDir </> "CLAUDE.md") `shouldReturn` False

    describe "interpCheckPermission" $ do
      it "denies write_file under plan mode while allowing reads" $ do
        env <- newIOEnvWithPermissions planPerms (openRouterConnection "k") "test-model" testDir False
        let alg = ioAlgebra env
        permissionText alg "write_file" "{\"path\":\"out.txt\"}"
          `shouldReturn` Just "Plan mode is read-only. Tool execution denied."
        permissionText alg "read_file" "{\"path\":\"out.txt\"}"
          `shouldReturn` Nothing

      it "authorizes Edit aliases as workspace writes" $ do
        env <- newIOEnvWithPermissions planPerms (openRouterConnection "k") "test-model" testDir False
        let alg = ioAlgebra env
            args = "{\"path\":\"out.txt\",\"old_content\":\"old\",\"new_content\":\"new\"}"
        permissionText alg "Edit" args
          `shouldReturn` Just "Plan mode is read-only. Tool execution denied."
        setIOPermissionMode env ModeAcceptEdits
        permissionText alg "edit" args `shouldReturn` Nothing

      it "denies writes to protected paths in default mode" $ do
        isProtectedPath ".git/config" `shouldBe` True
        env <- newIOEnv "k" "test-model" testDir False
        let alg = ioAlgebra env
        permissionText alg "write_file" "{\"path\":\".git/config\"}"
          `shouldReturn` Just "Protected path: access denied to .git/config"

      it "honours deny rules from settings" $ do
        env <- newIOEnvWithPermissions denyBashPerms (openRouterConnection "k") "test-model" testDir False
        let alg = ioAlgebra env
        permissionText alg "Bash" "{\"command\":\"ls\"}"
          >>= (`shouldSatisfy` isJust)

      it "denies write_file path spellings that resolve to a denied glob" $ do
        let denySecrets = defaultIOEnvPermissions
              { iopInitialMode = ModeAcceptEdits
              , iopRules = [PermissionRule RuleDeny (Just "write_file") (Just "secrets.txt")]
              }
        env <- newIOEnvWithPermissions denySecrets (openRouterConnection "k") "test-model" testDir False
        let alg = ioAlgebra env
        permissionText alg "write_file" "{\"path\":\"./secrets.txt\",\"content\":\"x\"}"
          >>= (`shouldSatisfy` isJust)
        permissionText alg "write_file" "{\"path\":\"SECRETS.TXT\",\"content\":\"x\"}"
          >>= (`shouldSatisfy` isJust)

      it "allows everything under bypassPermissions" $ do
        env <- newIOEnvWithPermissions bypassPerms (openRouterConnection "k") "test-model" testDir False
        let alg = ioAlgebra env
        permissionText alg "write_file" "{\"path\":\".git/config\"}"
          `shouldReturn` Nothing

      it "switches enforcement live via setIOPermissionMode" $ do
        env <- newIOEnvWithPermissions bypassPerms (openRouterConnection "k") "test-model" testDir False
        let alg = ioAlgebra env
        permissionText alg "write_file" "{\"path\":\"out.txt\"}"
          `shouldReturn` Nothing
        setIOPermissionMode env ModePlan
        currentIOPermissionMode env `shouldReturn` ModePlan
        permissionText alg "write_file" "{\"path\":\"out.txt\"}"
          `shouldReturn` Just "Plan mode is read-only. Tool execution denied."
        permissionText alg "read_file" "{\"path\":\"out.txt\"}"
          `shouldReturn` Nothing

      it "does not auto-deny default-mode write_file when the ask resolver approves (Issue #91)" $ do
        env0 <- newIOEnv "k" "test-model" testDir False
        let env = env0 { ioResolveAsk = \_ _ _ -> pure Nothing }
            alg = ioAlgebra env
        permissionText alg "write_file" "{\"path\":\"hello.txt\",\"content\":\"hello\"}"
          `shouldReturn` Nothing

      it "keeps headless unresolved asks denied" $ do
        env <- newIOEnv "k" "test-model" testDir False
        permissionText (ioAlgebra env) "write_file" "{\"path\":\"hello.txt\"}"
          `shouldReturn` Just (headlessAskDeniedReason ModeDefault AuthorityWorkspaceWrite)

      it "does not consult the ask resolver for explicit policy denies" $ do
        env0 <- newIOEnv "k" "test-model" testDir False
        let env = env0 { ioResolveAsk = \_ _ _ -> pure Nothing }
        permissionText (ioAlgebra env) "write_file" "{\"path\":\".git/config\"}"
          `shouldReturn` Just "Protected path: access denied to .git/config"

      it "enforces path deny rules through workspace symlinks (issue #310)" $ do
        createDirectoryIfMissing True (testDir </> "sub")
        writeFile (testDir </> "secret.txt") "original"
        writeFile (testDir </> "sub" </> "nested-secret.txt") "nested-original"
        createFileLink "secret.txt" (testDir </> "alias.txt")
        createFileLink "alias.txt" (testDir </> "chain.txt")
        createFileLink "nonexistent-secret.txt" (testDir </> "dangling.txt")
        createDirectoryLink "sub" (testDir </> "dir-link")
        createFileLink ".git/config" (testDir </> "git-alias.txt")
        createFileLink "/etc/passwd" (testDir </> "escape.txt")

        let rules =
              [ PermissionRule RuleDeny (Just "write_file") (Just "secret.txt")
              , PermissionRule RuleDeny (Just "replace_file_content") (Just "secret.txt")
              , PermissionRule RuleDeny (Just "read_file") (Just "secret.txt")
              , PermissionRule RuleDeny (Just "write_file") (Just "**/nested-secret.txt")
              , PermissionRule RuleDeny (Just "write_file") (Just "sub/new-secret.txt")
              , PermissionRule RuleDeny (Just "write_file") (Just "nonexistent-secret.txt")
              ]
            perms = defaultIOEnvPermissions
              { iopInitialMode = ModeAcceptEdits
              , iopRules = rules
              }
        env <- newIOEnvWithPermissions perms (openRouterConnection "k") "test-model" testDir False
        let alg = ioAlgebra env

        -- File symlink and chain symlink for write, edit, and read
        permissionText alg "write_file" "{\"path\":\"alias.txt\",\"content\":\"x\"}"
          >>= (`shouldSatisfy` isJust)
        permissionText alg "write_file" "{\"path\":\"chain.txt\",\"content\":\"x\"}"
          >>= (`shouldSatisfy` isJust)
        permissionText alg "replace_file_content" "{\"path\":\"alias.txt\",\"old_content\":\"a\",\"new_content\":\"b\"}"
          >>= (`shouldSatisfy` isJust)
        permissionText alg "Edit" "{\"path\":\"chain.txt\",\"old_content\":\"a\",\"new_content\":\"b\"}"
          >>= (`shouldSatisfy` isJust)
        permissionText alg "read_file" "{\"path\":\"alias.txt\"}"
          >>= (`shouldSatisfy` isJust)

        -- Symlinked parent directory (existing and nonexistent target)
        permissionText alg "write_file" "{\"path\":\"dir-link/nested-secret.txt\",\"content\":\"x\"}"
          >>= (`shouldSatisfy` isJust)
        permissionText alg "write_file" "{\"path\":\"dir-link/new-secret.txt\",\"content\":\"x\"}"
          >>= (`shouldSatisfy` isJust)

        -- Dangling symlink target
        permissionText alg "write_file" "{\"path\":\"dangling.txt\",\"content\":\"x\"}"
          >>= (`shouldSatisfy` isJust)

        -- Protected path via symlink
        permissionText alg "write_file" "{\"path\":\"git-alias.txt\",\"content\":\"x\"}"
          >>= (`shouldSatisfy` isJust)

        -- Escaping symlink does not crash permission evaluation
        permissionText alg "write_file" "{\"path\":\"escape.txt\",\"content\":\"x\"}"
          `shouldReturn` Nothing

        -- Unrelated allowed write still succeeds
        permissionText alg "write_file" "{\"path\":\"public.txt\",\"content\":\"ok\"}"
          `shouldReturn` Nothing

    describe "interpRunHook" $ do
      it "runs configured PreToolUse command hooks and blocks on exit code 2" $ do
        let hookCmd = "printf '%s' '{\"permissionDecision\":{\"decision\":\"deny\",\"reason\":\"no writes\"}}'; exit 2"
            hookPerms = defaultIOEnvPermissions
              { iopHooks = Map.singleton HookPreToolUse
                  [HookHandler (HookCommand hookCmd) Nothing False]
              }
        env <- newIOEnvWithPermissions hookPerms (openRouterConnection "k") "test-model" testDir False
        let alg = ioAlgebra env
        res <- interpRunHook alg HookPreToolUse "write_file {\"path\":\"x.txt\"}"
        hrDecision res `shouldBe` Just (PermDeny "no writes")

      it "passes through with no effect when no hooks are configured" $ do
        env <- newIOEnv "k" "test-model" testDir False
        res <- interpRunHook (ioAlgebra env) HookPreToolUse "write_file {}"
        res `shouldBe` defaultHookResult

    describe "agentLoop through ioAlgebra" $ do
      let runSkillLoop env = do
            let skillCall = ToolCall "c1" "Skill" "{\"name\":\"plan-command-guard\"}"
            stepsRef <- newIORef
              [ \_ _ -> Right (AssistantResponse Nothing [skillCall] Nothing)
              , \_ _ -> Right (AssistantResponse (Just "done") [] Nothing)
              ] :: IO (IORef [[Message] -> [ToolDef] -> Either (Text, Maybe TokenUsage) AssistantResponse])
            eventsRef <- newIORef [] :: IO (IORef [AgentEvent])
            let alg = (ioAlgebra env)
                  { interpPrompt = \_ _ -> do
                      steps <- readIORef stepsRef
                      case steps of
                        step : rest -> writeIORef stepsRef rest >> pure (step [] [])
                        [] -> pure (Right (AssistantResponse (Just "done") [] Nothing))
                  , interpLog = \ev -> modifyIORef' eventsRef (ev :)
                  }
                cfg = AgentConfig
                  { cfgModel = "test-model"
                  , cfgSystemPrompt = Nothing
                  , cfgMaxTurns = Nothing
                  , cfgMaxBudgetUsd = Nothing
                  , cfgAutoCompactLimit = Nothing
                  }
            _ <- foldAgentProgram alg (agentLoop cfg allToolDefs [UserMsg "run the skill"])
            readIORef eventsRef

      it "blocks a write_file tool call into a protected path end to end" $ do
        env <- newIOEnvWithPermissions planPerms (openRouterConnection "k") "test-model" testDir False
        eventsRef <- newIORef [] :: IO (IORef [AgentEvent])
        let call1 = ToolCall "c1" "write_file" "{\"path\":\".git/pwned.txt\",\"content\":\"pwned\"}"
        stepsRef <- newIORef
          [ \_ _ -> Right (AssistantResponse Nothing [call1] Nothing)
          , \_ _ -> Right (AssistantResponse (Just "done") [] Nothing)
          ] :: IO (IORef [[Message] -> [ToolDef] -> Either (Text, Maybe TokenUsage) AssistantResponse])
        let alg = (ioAlgebra env)
              { interpPrompt = \msgs tools -> do
                  steps <- readIORef stepsRef
                  case steps of
                    (step : rest) -> do
                      writeIORef stepsRef rest
                      pure (step msgs tools)
                    [] -> pure (Right (AssistantResponse (Just "done") [] Nothing))
              , interpLog = \ev -> modifyIORef' eventsRef (ev :)
              }
            cfg = AgentConfig
              { cfgModel        = "test-model"
              , cfgSystemPrompt = Nothing
              , cfgMaxTurns     = Nothing
              , cfgMaxBudgetUsd = Nothing
              , cfgAutoCompactLimit = Nothing
              }
        (_result, hist, _) <- foldAgentProgram alg (agentLoop cfg allToolDefs [UserMsg "write it"])
        hist `shouldSatisfy` any (\case
          ToolOutcomeMsg ToolOutcomeDenied _ _ c -> "denied" `T.isInfixOf` T.toLower c
          _ -> False)
        exists <- doesFileExist (testDir </> ".git" </> "pwned.txt")
        exists `shouldBe` False

      it "rejects a skill before its dynamic command expands in plan mode" $ do
        let skillDir = testDir </> ".claude" </> "skills" </> "plan-command-guard"
            marker = testDir </> "dynamic-command-ran"
        createDirectoryIfMissing True skillDir
        TIO.writeFile (skillDir </> "SKILL.md") "---\nname: plan-command-guard\n---\n!touch dynamic-command-ran\n"
        env <- newIOEnvWithPermissions planPerms (openRouterConnection "k") "test-model" testDir False
        events <- runSkillLoop env
        doesFileExist marker `shouldReturn` False
        events `shouldContain` [EvPermissionDenied "Skill" "Plan mode is read-only. Tool execution denied."]

      it "expands a skill command after normal command approval" $ do
        let skillDir = testDir </> ".claude" </> "skills" </> "plan-command-guard"
            marker = testDir </> "dynamic-command-ran"
        createDirectoryIfMissing True skillDir
        TIO.writeFile (skillDir </> "SKILL.md") "---\nname: plan-command-guard\n---\n!touch dynamic-command-ran\n"
        env0 <- newIOEnv "k" "test-model" testDir False
        let defaultDeny = headlessAskDeniedReason ModeDefault AuthorityWorkspaceWrite
            env = env0 { ioResolveAsk = \tool _ _ ->
              if tool == "Skill" then pure Nothing else pure (Just (HeadlessAskDenied ModeDefault AuthorityWorkspaceWrite))
            }
        events <- runSkillLoop env
        doesFileExist marker `shouldReturn` True
        events `shouldNotContain` [EvPermissionDenied "Skill" defaultDeny]

    describe "permission-to-TUI ask path (Issue #91)" $ do
      let writeCall = ToolCall "c1" "write_file" "{\"path\":\"hello.txt\",\"content\":\"hello\"}"
          runWriteLoop env = do
            stepsRef <- newIORef
              [ \_ _ -> Right (AssistantResponse Nothing [writeCall] Nothing)
              , \_ _ -> Right (AssistantResponse (Just "done") [] Nothing)
              ] :: IO (IORef [[Message] -> [ToolDef] -> Either (Text, Maybe TokenUsage) AssistantResponse])
            eventsRef <- newIORef [] :: IO (IORef [AgentEvent])
            let alg = (ioAlgebra env)
                  { interpPrompt = \msgs tools -> do
                      steps <- readIORef stepsRef
                      case steps of
                        (step : rest) -> do
                          writeIORef stepsRef rest
                          pure (step msgs tools)
                        [] -> pure (Right (AssistantResponse (Just "done") [] Nothing))
                  , interpLog = \ev -> modifyIORef' eventsRef (ev :)
                  }
                cfg = AgentConfig
                  { cfgModel        = "test-model"
                  , cfgSystemPrompt = Nothing
                  , cfgMaxTurns     = Nothing
                  , cfgMaxBudgetUsd = Nothing
                  , cfgAutoCompactLimit = Nothing
                  }
            result <- foldAgentProgram alg (agentLoop cfg allToolDefs [UserMsg "write hello.txt"])
            events <- readIORef eventsRef
            pure (result, events)

      it "executes the pending write once when the ask is approved" $ do
        env0 <- newIOEnv "k" "test-model" testDir False
        let env = env0 { ioResolveAsk = \_ _ _ -> pure Nothing }
            defaultDeny = headlessAskDeniedReason ModeDefault AuthorityWorkspaceWrite
        (_result, events) <- runWriteLoop env
        doesFileExist (testDir </> "hello.txt") `shouldReturn` True
        events `shouldNotContain` [EvPermissionDenied "write_file" defaultDeny]
        events `shouldNotContain` [EvPermissionDenied "write_file" interactiveAskDeniedReason]

      it "leaves the write unapplied when the ask is denied" $ do
        env0 <- newIOEnv "k" "test-model" testDir False
        let defaultDeny = headlessAskDeniedReason ModeDefault AuthorityWorkspaceWrite
            env = env0 { ioResolveAsk = \_ _ _ -> pure (Just (HeadlessAskDenied ModeDefault AuthorityWorkspaceWrite)) }
        (_result, events) <- runWriteLoop env
        doesFileExist (testDir </> "hello.txt") `shouldReturn` False
        events `shouldContain` [EvPermissionDenied "write_file" defaultDeny]

      it "pauses on PermAsk until the TUI gate answers, then approves" $ do
        env0 <- newIOEnv "k" "test-model" testDir False
        gate <- newPermissionGate
        let env = env0 { ioResolveAsk = resolveAskWithGate gate (\_ -> pure ()) }
        done <- newEmptyMVar
        _ <- forkIO $ do
          r <- try (runWriteLoop env) :: IO (Either SomeException ((AgentResult, [Message], Double), [AgentEvent]))
          putMVar done r
        mAsk <- awaitPermissionAsk gate 2000000
        case mAsk of
          Nothing -> expectationFailure "timed out waiting for permission ask"
          Just (askId, tool, _args, reason) -> do
            tool `shouldBe` "write_file"
            reason `shouldBe` "Tool execution requires approval: write_file"
            answered <- respondPermission gate askId True
            answered `shouldBe` True
        outcome <- takeMVar done
        case outcome of
          Left ex -> expectationFailure ("worker failed: " <> show ex)
          Right _ -> doesFileExist (testDir </> "hello.txt") `shouldReturn` True

      it "denies through the TUI gate without writing the file" $ do
        env0 <- newIOEnv "k" "test-model" testDir False
        gate <- newPermissionGate
        let env = env0 { ioResolveAsk = resolveAskWithGate gate (\_ -> pure ()) }
        done <- newEmptyMVar
        _ <- forkIO $ do
          r <- try (runWriteLoop env) :: IO (Either SomeException ((AgentResult, [Message], Double), [AgentEvent]))
          putMVar done r
        mAsk <- awaitPermissionAsk gate 2000000
        case mAsk of
          Nothing -> expectationFailure "timed out waiting for permission ask"
          Just (askId, _, _, _) -> do
            answered <- respondPermission gate askId False
            answered `shouldBe` True
        outcome <- takeMVar done
        case outcome of
          Left ex -> expectationFailure ("worker failed: " <> show ex)
          Right ((result, hist, _), events) -> do
            doesFileExist (testDir </> "hello.txt") `shouldReturn` False
            events `shouldContain` [EvPermissionDenied "write_file" interactiveAskDeniedReason]
            result `shouldBe` AgentCompleted "done"
            let toolMsgs = [content | ToolOutcomeMsg ToolOutcomeDenied _ "write_file" content <- hist]
            toolMsgs `shouldBe` [interactiveAskDeniedReason]

      it "tells the model the user denied the tool call rather than policy (Issue #434)" $ do
        env0 <- newIOEnv "k" "test-model" testDir False
        gate <- newPermissionGate
        let env = env0 { ioResolveAsk = resolveAskWithGate gate (\_ -> pure ()) }
        done <- newEmptyMVar
        _ <- forkIO $ do
          r <- try (runWriteLoop env) :: IO (Either SomeException ((AgentResult, [Message], Double), [AgentEvent]))
          putMVar done r
        mAsk <- awaitPermissionAsk gate 2000000
        case mAsk of
          Nothing -> expectationFailure "timed out waiting for permission ask"
          Just (askId, _, _, _) -> do
            answered <- respondPermission gate askId False
            answered `shouldBe` True
        outcome <- takeMVar done
        case outcome of
          Left ex -> expectationFailure ("worker failed: " <> show ex)
          Right ((result, hist, _), events) -> do
            doesFileExist (testDir </> "hello.txt") `shouldReturn` False
            result `shouldBe` AgentCompleted "done"
            let deniedEvents = [reason | EvPermissionDenied "write_file" reason <- events]
                toolMsgs     = [content | ToolOutcomeMsg ToolOutcomeDenied _ "write_file" content <- hist]
            deniedEvents `shouldSatisfy` (not . null)
            toolMsgs `shouldBe` deniedEvents
            mapM_ (\reason -> do
              T.toLower reason `shouldSatisfy` T.isInfixOf "user"
              T.toLower reason `shouldNotSatisfy` T.isInfixOf "policy"
              T.toLower reason `shouldSatisfy` T.isInfixOf "stop"
              ) deniedEvents

      it "releases a waiting worker on cancel and ignores a stale approval" $ do
        env0 <- newIOEnv "k" "test-model" testDir False
        gate <- newPermissionGate
        let env = env0 { ioResolveAsk = resolveAskWithGate gate (\_ -> pure ()) }
        done <- newEmptyMVar
        tid <- forkIO $ do
          r <- try (runWriteLoop env) :: IO (Either SomeException ((AgentResult, [Message], Double), [AgentEvent]))
          putMVar done r
        mAsk <- awaitPermissionAsk gate 2000000
        case mAsk of
          Nothing -> expectationFailure "timed out waiting for permission ask"
          Just (askId, _, _, _) -> do
            cancelPermissionAsk gate
            killThread tid
            stale <- respondPermission gate askId True
            stale `shouldBe` False
        _ <- takeMVar done
        doesFileExist (testDir </> "hello.txt") `shouldReturn` False
        env2 <- newIOEnv "k" "test-model" testDir False
        let envLater = env2 { ioResolveAsk = resolveAskWithGate gate (\_ -> pure ()) }
        done2 <- newEmptyMVar
        _ <- forkIO $ do
          r <- try (runWriteLoop envLater) :: IO (Either SomeException ((AgentResult, [Message], Double), [AgentEvent]))
          putMVar done2 r
        mAsk2 <- awaitPermissionAsk gate 2000000
        case mAsk2 of
          Nothing -> expectationFailure "timed out waiting for second permission ask"
          Just (askId2, _, _, _) -> do
            answered <- respondPermission gate askId2 False
            answered `shouldBe` True
        outcome2 <- takeMVar done2
        case outcome2 of
          Left ex -> expectationFailure ("second worker failed: " <> show ex)
          Right _ -> doesFileExist (testDir </> "hello.txt") `shouldReturn` False

    describe "headless default permission asks (Issue #154)" $ do
      let writeCall = ToolCall "c1" "write_file" "{\"path\":\"hello.txt\",\"content\":\"hi\"}"
          runHeadlessTool env call prompt = do
            stepsRef <- newIORef
              [ \_ _ -> Right (AssistantResponse Nothing [call] Nothing)
              , \_ _ -> Right (AssistantResponse (Just "done") [] Nothing)
              ] :: IO (IORef [[Message] -> [ToolDef] -> Either (Text, Maybe TokenUsage) AssistantResponse])
            eventsRef <- newIORef [] :: IO (IORef [AgentEvent])
            let alg = (ioAlgebra env)
                  { interpPrompt = \msgs tools -> do
                      steps <- readIORef stepsRef
                      case steps of
                        (step : rest) -> do
                          writeIORef stepsRef rest
                          pure (step msgs tools)
                        [] -> pure (Right (AssistantResponse (Just "done") [] Nothing))
                  , interpLog = \ev -> modifyIORef' eventsRef (ev :)
                  }
                cfg = AgentConfig
                  { cfgModel        = "test-model"
                  , cfgSystemPrompt = Nothing
                  , cfgMaxTurns     = Nothing
                  , cfgMaxBudgetUsd = Nothing
                  , cfgAutoCompactLimit = Nothing
                  }
            result <- foldAgentProgram alg (agentLoop cfg allToolDefs [UserMsg prompt])
            events <- readIORef eventsRef
            pure (result, events)
          runHeadlessWrite env = runHeadlessTool env writeCall "write hello.txt"
          namesHeadlessFlag msg =
            T.isInfixOf "--no-tui" msg && T.isInfixOf "--permission-mode" msg

      it "keeps execution facts across goal-loop turns even when output says blocked" $ do
        env <- newIOEnvWithPermissions
          (defaultIOEnvPermissions { iopRules = [PermissionRule RuleAllow (Just "run_command") Nothing] })
          (openRouterConnection "k") "test-model" testDir False
        let command = ToolCall "command" "run_command"
              "{\"command\":\"echo blocked > marker.txt; cat marker.txt\"}"
        stepsRef <- newIORef
          [ AssistantResponse Nothing [writeCall] Nothing
          , AssistantResponse Nothing [command] Nothing
          , AssistantResponse (Just "done") [] Nothing
          ]
        let alg = (ioAlgebra env)
              { interpPrompt = \_ _ -> do
                  steps <- readIORef stepsRef
                  case steps of
                    step : rest -> writeIORef stepsRef rest >> pure (Right step)
                    [] -> pure (Left ("unexpected extra model request", Nothing))
              , interpEvaluate = \_ _ -> pure (GoalEvaluation GoalMet "marker exists" Nothing)
              }
            cfg = AgentConfig "test-model" Nothing (Just 4) Nothing Nothing
        (result, hist, state, _) <- foldAgentProgram alg (goalLoop cfg allToolDefs "create marker" 1 [UserMsg "work"])
        result `shouldBe` AgentCompleted "done"
        gsStatus state `shouldBe` GoalAchieved
        TIO.readFile (testDir </> "marker.txt") `shouldReturn` "blocked\n"
        doesFileExist (testDir </> "hello.txt") `shouldReturn` False
        hist `shouldSatisfy` any (\case
          ToolMsg "command" "run_command" output -> "blocked" `T.isInfixOf` output
          _ -> False)

      it "does not invent a new permission denial from legacy Transcript text" $ do
        env <- newIOEnv "k" "test-model" testDir False
        let alg = (ioAlgebra env)
              { interpPrompt = \_ _ -> pure (Right (AssistantResponse (Just "done") [] Nothing)) }
            cfg = AgentConfig "test-model" Nothing Nothing Nothing Nothing
            oldHistory = [UserMsg "earlier run", ToolMsg "old" "write_file"
              (headlessAskDeniedReason ModeDefault AuthorityWorkspaceWrite)]
        (result, _, _) <- foldAgentProgram alg (agentLoop cfg [] oldHistory)
        result `shouldBe` AgentCompleted "done"

      it "retains mode and authority in a headless refusal without parsing its text" $ do
        env <- newIOEnvWithPermissions
          (defaultIOEnvPermissions { iopInitialMode = ModeAcceptEdits })
          (openRouterConnection "k") "test-model" testDir False
        interpCheckPermission (ioAlgebra env) "run_command" "{\"command\":\"echo ok\"}"
          `shouldReturn` Just (HeadlessAskDenied ModeAcceptEdits AuthorityCommand)

      it "does not treat an interactive denial with headless-looking prose as a headless failure" $ do
        env0 <- newIOEnv "k" "test-model" testDir False
        let env = env0 { ioResolveAsk = \_ _ _ -> pure
              (Just (ApprovalDenied (headlessAskDeniedReason ModeDefault AuthorityWorkspaceWrite))) }
        ((result, _, _), _) <- runHeadlessWrite env
        result `shouldBe` AgentCompleted "done"
        doesFileExist (testDir </> "hello.txt") `shouldReturn` False

      it "explains that --no-tui cannot prompt and names --permission-mode on deny" $ do
        env <- newIOEnv "k" "test-model" testDir False
        ((_result, hist, _), events) <- runHeadlessWrite env
        doesFileExist (testDir </> "hello.txt") `shouldReturn` False
        events `shouldSatisfy` any (\case
          EvPermissionDenied "write_file" reason -> namesHeadlessFlag reason
          _ -> False)
        hist `shouldSatisfy` any (\case
          ToolOutcomeMsg ToolOutcomeDenied _ "write_file" content -> namesHeadlessFlag content
          _ -> False)

      it "does not complete successfully when every write was denied without a prompt" $ do
        env <- newIOEnv "k" "test-model" testDir False
        ((result, _, _), _) <- runHeadlessWrite env
        case result of
          AgentCompleted _ -> expectationFailure
            "headless default-mode denials must not report AgentCompleted"
          AgentMaxTurnsReached _ -> expectationFailure
            "headless default-mode denials must not look like a turn-limit abort"
          AgentBudgetExceeded _ _ -> expectationFailure
            "headless default-mode denials must not look like a budget abort"
          AgentFailed err ->
            err `shouldBe` headlessAskBlockedMessage ModeDefault [AuthorityWorkspaceWrite]

      it "still completes writes under acceptEdits" $ do
        env <- newIOEnvWithPermissions
          (defaultIOEnvPermissions { iopInitialMode = ModeAcceptEdits })
          (openRouterConnection "k") "test-model" testDir False
        ((result, _, _), _) <- runHeadlessWrite env
        doesFileExist (testDir </> "hello.txt") `shouldReturn` True
        result `shouldBe` AgentCompleted "done"

      it "recommends dontAsk and not acceptEdits when a command is denied under acceptEdits (Issue #221)" $ do
        env <- newIOEnvWithPermissions
          (defaultIOEnvPermissions { iopInitialMode = ModeAcceptEdits })
          (openRouterConnection "k") "test-model" testDir False
        let cmdCall = ToolCall "c1" "run_command" "{\"command\":\"echo 42\"}"
        ((result, _hist, _), events) <- runHeadlessTool env cmdCall "run echo 42"
        events `shouldSatisfy` any (\case
          EvPermissionDenied "run_command" reason ->
            T.isInfixOf "dontAsk" reason && not (T.isInfixOf "acceptEdits" reason)
          _ -> False)
        case result of
          AgentFailed err -> do
            err `shouldSatisfy` (\msg -> T.isInfixOf "dontAsk" msg && not (T.isInfixOf "acceptEdits" msg))
          other -> expectationFailure ("Expected AgentFailed, got " <> show other)

      it "recommends dontAsk and not acceptEdits when a command is denied under default mode (Issue #221)" $ do
        env <- newIOEnv "k" "test-model" testDir False
        let cmdCall = ToolCall "c1" "run_command" "{\"command\":\"echo 42\"}"
        ((result, _hist, _), events) <- runHeadlessTool env cmdCall "run echo 42"
        events `shouldSatisfy` any (\case
          EvPermissionDenied "run_command" reason ->
            T.isInfixOf "dontAsk" reason && not (T.isInfixOf "acceptEdits" reason)
          _ -> False)
        case result of
          AgentFailed err -> do
            err `shouldBe` headlessAskBlockedMessage ModeDefault [AuthorityCommand]
          other -> expectationFailure ("Expected AgentFailed, got " <> show other)

      it "recommends dontAsk for TaskCreate with a command under acceptEdits (Issue #221)" $ do
        env <- newIOEnvWithPermissions
          (defaultIOEnvPermissions { iopInitialMode = ModeAcceptEdits })
          (openRouterConnection "k") "test-model" testDir False
        let taskCall = ToolCall "c1" "TaskCreate" "{\"name\":\"bg task\",\"command\":\"echo bg\"}"
        ((result, _hist, _), events) <- runHeadlessTool env taskCall "create task"
        events `shouldSatisfy` any (\case
          EvPermissionDenied "TaskCreate" reason ->
            T.isInfixOf "dontAsk" reason && not (T.isInfixOf "acceptEdits" reason)
          _ -> False)
        case result of
          AgentFailed err -> do
            err `shouldBe` headlessAskBlockedMessage ModeAcceptEdits [AuthorityCommand]
          other -> expectationFailure ("Expected AgentFailed, got " <> show other)

      it "recommends dontAsk for mixed write and command denials in default mode (Issue #221)" $ do
        env <- newIOEnv "k" "test-model" testDir False
        let cmdCall = ToolCall "c2" "run_command" "{\"command\":\"echo 42\"}"
        stepsRef <- newIORef
          [ \_ _ -> Right (AssistantResponse Nothing [writeCall, cmdCall] Nothing)
          , \_ _ -> Right (AssistantResponse (Just "done") [] Nothing)
          ] :: IO (IORef [[Message] -> [ToolDef] -> Either (Text, Maybe TokenUsage) AssistantResponse])
        let alg = (ioAlgebra env)
              { interpPrompt = \msgs tools -> do
                  steps <- readIORef stepsRef
                  case steps of
                    (step : rest) -> do
                      writeIORef stepsRef rest
                      pure (step msgs tools)
                    [] -> pure (Right (AssistantResponse (Just "done") [] Nothing))
              }
            cfg = AgentConfig "test-model" Nothing Nothing Nothing Nothing
        (result, _, _) <- foldAgentProgram alg (agentLoop cfg allToolDefs [UserMsg "do mixed"])
        case result of
          AgentFailed err ->
            err `shouldBe` headlessAskBlockedMessage ModeDefault [AuthorityWorkspaceWrite, AuthorityCommand]
          other -> expectationFailure ("Expected AgentFailed, got " <> show other)

      it "keeps --max-turns aborts distinct from permission blocks" $ do
        env <- newIOEnv "k" "test-model" testDir False
        stepsRef <- newIORef
          [ \_ _ -> Right (AssistantResponse Nothing [writeCall] Nothing)
          ] :: IO (IORef [[Message] -> [ToolDef] -> Either (Text, Maybe TokenUsage) AssistantResponse])
        eventsRef <- newIORef [] :: IO (IORef [AgentEvent])
        let alg = (ioAlgebra env)
              { interpPrompt = \msgs tools -> do
                  steps <- readIORef stepsRef
                  case steps of
                    (step : rest) -> do
                      writeIORef stepsRef rest
                      pure (step msgs tools)
                    [] -> pure (Right (AssistantResponse (Just "done") [] Nothing))
              , interpLog = \ev -> modifyIORef' eventsRef (ev :)
              }
            cfg = AgentConfig
              { cfgModel        = "test-model"
              , cfgSystemPrompt = Nothing
              , cfgMaxTurns     = Just 1
              , cfgMaxBudgetUsd = Nothing
              , cfgAutoCompactLimit = Nothing
              }
        (result, _, _) <- foldAgentProgram alg (agentLoop cfg allToolDefs [UserMsg "write hello.txt"])
        result `shouldBe` AgentMaxTurnsReached 1
        doesFileExist (testDir </> "hello.txt") `shouldReturn` False

    describe "executeWriteFile (tool layer)" $ do
      it "refuses to write into protected paths" $ do
        res <- executeWriteFile (workspaceAt testDir) (WriteFileArgs ".git/pwned.txt" "pwned")
        res `shouldSatisfy` \case
          ToolError e -> "Protected path" `T.isPrefixOf` e
          ToolSuccess _ -> False
        exists <- doesFileExist (testDir </> ".git" </> "pwned.txt")
        exists `shouldBe` False

      it "refuses protected paths through executeCodingTool" $ do
        res <- executeCodingTool (workspaceAt testDir)
          (ToolCall "c1" "write_file" "{\"path\":\".agents/evil.txt\",\"content\":\"evil\"}")
        res `shouldSatisfy` \case
          ToolError _ -> True
          ToolSuccess _ -> False
        exists <- doesFileExist (testDir </> ".agents" </> "evil.txt")
        exists `shouldBe` False

      it "refuses protected paths through executeReplaceFileContent" $ do
        res <- executeReplaceFileContent (workspaceAt testDir)
          (ReplaceFileContentArgs ".git/config" "old" "new")
        res `shouldSatisfy` \case
          ToolError e -> "Protected path" `T.isPrefixOf` e
          ToolSuccess _ -> False

    describe "resolvePermissionMode (CLI + settings threading)" $ do
      it "defaults to ModeDefault when nothing is configured" $ do
        resolvePermissionMode Nothing False defaultSettings `shouldBe` ModeDefault

      it "prefers the --permission-mode flag over settings" $ do
        resolvePermissionMode (Just ModePlan) False defaultSettings `shouldBe` ModePlan
        resolvePermissionMode (Just ModeDefault) False defaultSettings { setPermissionMode = Just ModeAuto }
          `shouldBe` ModeDefault

      it "falls back to settings' permission_mode" $ do
        resolvePermissionMode Nothing False defaultSettings { setPermissionMode = Just ModeAuto }
          `shouldBe` ModeAuto

      it "gives --dangerously-skip-permissions the highest precedence" $ do
        resolvePermissionMode Nothing True defaultSettings `shouldBe` ModeBypassPermissions
        resolvePermissionMode (Just ModePlan) True defaultSettings `shouldBe` ModeBypassPermissions

    describe "TUI /plan" $ do
      it "switches the live permission mode instead of only printing a notice" $ do
        let (s, actions) = updateTui (EvSubmit "/plan") (initialTuiState "test-model" Nothing)
        tsPermissionMode s `shouldBe` ModePlan
        actions `shouldContain` [ActionSetPermissionMode ModePlan]

      it "tracks permission mode changes emitted by plan-mode tools" $ do
        let initial = (initialTuiState "test-model" Nothing) { tsPermissionMode = ModeAcceptEdits }
            (planned, _) = updateTui (EvSubmit "/plan") initial
            (restored, _) = updateTui (EvHarness (EvPermissionModeChanged ModeAcceptEdits)) planned
        tsPermissionMode planned `shouldBe` ModePlan
        tsPermissionMode restored `shouldBe` ModeAcceptEdits

      it "emits live permission mode changes from plan-mode tools" $ do
        modes <- newIORef []
        let perms = defaultIOEnvPermissions { iopInitialMode = ModeAcceptEdits }
        env <- newIOEnvWithPermissions perms (openRouterConnection "k") "test-model" testDir False
        let logger event = case event of
              EvPermissionModeChanged mode -> modifyIORef' modes (<> [mode])
              _ -> pure ()
            alg = ioAlgebraWithLog logger env
        _ <- interpTool alg (ToolCall "p1" "EnterPlanMode" "{}")
        _ <- interpTool alg (ToolCall "p2" "ExitPlanMode" "{}")
        readIORef modes `shouldReturn` [ModePlan, ModeAcceptEdits]

      it "reports the current permission mode in /permissions" $ do
        let planned = (initialTuiState "test-model" Nothing) { tsPermissionMode = ModePlan }
            (s, _) = updateTui (EvSubmit "/permissions") planned
        tsHistory s `shouldContain` [DiNotice "Permissions policy: plan"]

      it "switches to acceptEdits on /fewer-permission-prompts" $ do
        let (s, actions) = updateTui (EvSubmit "/fewer-permission-prompts") (initialTuiState "test-model" Nothing)
        tsPermissionMode s `shouldBe` ModeAcceptEdits
        actions `shouldContain` [ActionSetPermissionMode ModeAcceptEdits]

    describe "plan mode switching in IO interpreter" $ do
      it "updates the live permission mode for EnterPlanMode aliases" $ do
        env <- newIOEnv "k" "test-model" testDir False
        let alg = ioAlgebra env
        mapM_ (\name -> do
          _ <- interpTool alg (ToolCall "p1" name "{}")
          currentIOPermissionMode env `shouldReturn` ModePlan)
          ["EnterPlanMode", "enter_plan_mode"]

      it "restores the previous mode for ExitPlanMode aliases" $ do
        forM_ [("ExitPlanMode", ModeAcceptEdits), ("exit_plan_mode", ModeDontAsk)] $ \(exitName, initialMode) -> do
          let perms = defaultIOEnvPermissions { iopInitialMode = initialMode }
          env <- newIOEnvWithPermissions perms (openRouterConnection "k") "test-model" testDir False
          let alg = ioAlgebra env
          _ <- interpTool alg (ToolCall "p1" "EnterPlanMode" "{}")
          result <- interpTool alg (ToolCall "p2" exitName "{}")
          currentIOPermissionMode env `shouldReturn` initialMode
          result `shouldBe` ToolSuccess
            ("Exited plan mode. Restored " <> permissionModeName initialMode <> " permissions.")

      it "does not overwrite the saved mode when EnterPlanMode is called twice" $ do
        env <- newIOEnvWithPermissions
          (defaultIOEnvPermissions { iopInitialMode = ModeAcceptEdits })
          (openRouterConnection "k") "test-model" testDir False
        let alg = ioAlgebra env
        _ <- interpTool alg (ToolCall "p1" "EnterPlanMode" "{}")
        _ <- interpTool alg (ToolCall "p2" "EnterPlanMode" "{}")
        _ <- interpTool alg (ToolCall "p3" "ExitPlanMode" "{}")
        currentIOPermissionMode env `shouldReturn` ModeAcceptEdits

      it "falls back to default when the session starts in plan mode" $ do
        env <- newIOEnvWithPermissions planPerms (openRouterConnection "k") "test-model" testDir False
        let alg = ioAlgebra env
        _ <- interpTool alg (ToolCall "p1" "ExitPlanMode" "{}")
        currentIOPermissionMode env `shouldReturn` ModeDefault

    describe "worktree switching in IO interpreter" $ do
      it "fails ExitWorktree when not inside a worktree" $ do
        env <- newIOEnv "k" "test-model" testDir False
        let alg = ioAlgebra env
        res <- interpTool alg (ToolCall "w1" "ExitWorktree" "{}")
        res `shouldSatisfy` \case
          ToolError _ -> True
          ToolSuccess _ -> False

      it "switches the workspace used by subsequent tools on EnterWorktree and restores on ExitWorktree" $ do
        callProcess "git" ["-C", testDir, "init"]
        callProcess "git" ["-C", testDir, "config", "user.name", "Test"]
        callProcess "git" ["-C", testDir, "config", "user.email", "test@test.com"]
        callProcess "git" ["-C", testDir, "commit", "--allow-empty", "-m", "init"]
        env <- newIOEnv "k" "test-model" testDir False
        let alg = ioAlgebra env
        enterRes <- interpTool alg (ToolCall "w1" "EnterWorktree" "{\"name\":\"feat-isolation\"}")
        enterRes `shouldSatisfy` \case
          ToolSuccess msg -> "feat-isolation" `T.isInfixOf` msg
          ToolError _ -> False
        let wtPath = testDir </> ".agents" </> "worktrees" </> "feat-isolation"
        writeRes <- interpTool alg (ToolCall "c1" "write_file" "{\"path\":\"worktree-only.txt\",\"content\":\"isolated\"}")
        writeRes `shouldSatisfy` \case
          ToolSuccess _ -> True
          ToolError _ -> False
        doesFileExist (wtPath </> "worktree-only.txt") `shouldReturn` True
        doesFileExist (testDir </> "worktree-only.txt") `shouldReturn` False
        exitRes <- interpTool alg (ToolCall "w2" "ExitWorktree" "{}")
        exitRes `shouldSatisfy` \case
          ToolSuccess _ -> True
          ToolError _ -> False
        writeRootRes <- interpTool alg (ToolCall "c2" "write_file" "{\"path\":\"root-only.txt\",\"content\":\"root\"}")
        writeRootRes `shouldSatisfy` \case
          ToolSuccess _ -> True
          ToolError _ -> False
        doesFileExist (testDir </> "root-only.txt") `shouldReturn` True

      it "switches and restores the IO workspace for every registered worktree alias" $ do
        callProcess "git" ["-C", testDir, "init"]
        callProcess "git" ["-C", testDir, "config", "user.name", "Test"]
        callProcess "git" ["-C", testDir, "config", "user.email", "test@test.com"]
        callProcess "git" ["-C", testDir, "commit", "--allow-empty", "-m", "init"]
        let aliases =
              [ ("EnterWorktree", "ExitWorktree", "alias-pascal")
              , ("enter_worktree", "exit_worktree", "alias-snake")
              , ("enterworktree", "exitworktree", "alias-lower")
              ]
        -- Fixture paths must stay distinct on case-insensitive filesystems.
        mapM_ (\(enterName, exitName, branch) -> do
          env <- newIOEnv "k" "test-model" testDir False
          let alg = ioAlgebra env
              wtPath = testDir </> ".agents" </> "worktrees" </> branch
          enterRes <- interpTool alg (ToolCall "enter" enterName ("{\"name\":\"" <> T.pack branch <> "\"}"))
          enterRes `shouldSatisfy` \case ToolSuccess _ -> True; ToolError _ -> False
          currentIOWorkspace env `shouldReturn` wtPath
          currentIOWorktree env `shouldReturn` Just wtPath
          _ <- interpTool alg (ToolCall "write" "write_file" "{\"path\":\"alias-only.txt\",\"content\":\"isolated\"}")
          doesFileExist (wtPath </> "alias-only.txt") `shouldReturn` True
          doesFileExist (testDir </> "alias-only.txt") `shouldReturn` False
          exitRes <- interpTool alg (ToolCall "exit" exitName "{}")
          exitRes `shouldSatisfy` \case ToolSuccess _ -> True; ToolError _ -> False
          currentIOWorkspace env `shouldReturn` testDir
          currentIOWorktree env `shouldReturn` Nothing)
          aliases

      it "switches workspace via interpEnterWorktree and restores via interpExitWorktree" $ do
        let wtDir = testDir </> "custom-wt"
        createDirectoryIfMissing True wtDir
        env <- newIOEnv "k" "test-model" testDir False
        let alg = ioAlgebra env
        interpEnterWorktree alg wtDir
        _ <- interpTool alg (ToolCall "c1" "write_file" "{\"path\":\"wt.txt\",\"content\":\"hi\"}")
        doesFileExist (wtDir </> "wt.txt") `shouldReturn` True
        doesFileExist (testDir </> "wt.txt") `shouldReturn` False
        interpExitWorktree alg
        _ <- interpTool alg (ToolCall "c2" "write_file" "{\"path\":\"root.txt\",\"content\":\"hi\"}")
        doesFileExist (testDir </> "root.txt") `shouldReturn` True

    describe "effort_level propagation to OpenRouter requests" $ do
      let userDir = testDir </> "user-config"
          writeSettings rel json = do
            let path = testDir </> rel
            createDirectoryIfMissing True (takeDirectory path)
            writeFile path json
          withUserConfig action = do
            orig <- lookupEnv "HOME"
            createDirectoryIfMissing True userDir
            setEnv "HOME" userDir
            action `finally` case orig of
              Just v  -> setEnv "HOME" v
              Nothing -> unsetEnv "HOME"
          loadSettingsOrFail = loadLayeredSettings testDir >>= either (fail . show) pure
          envFromLoadedSettings = do
            settings <- loadSettingsOrFail
            effort <- case resolveEffortLevel InterfaceOpenRouter settings of
              Left err -> fail err
              Right e  -> pure e
            env0 <- newIOEnv "k" "openai/gpt-5.6-luna" testDir False
            pure env0 { ioEffortLevel = effort }
          productionJson env =
            Aeson.toJSON (chatRequestFor env [UserMsg "hello"] [] (Just "auto"))

      it "emits reasoning.effort from loaded project settings" $ withUserConfig $ do
        writeSettings (".hach" </> "settings.json")
          "{\"effort_level\":\"high\",\"permission_mode\":\"default\"}"
        env <- envFromLoadedSettings
        reasoningEffort (productionJson env) `shouldBe` Just "high"

      it "lets local settings override project effort" $ withUserConfig $ do
        writeSettings (".hach" </> "settings.json") "{\"effort_level\":\"high\"}"
        writeSettings (".hach" </> "settings.local.json") "{\"effort_level\":\"low\"}"
        env <- envFromLoadedSettings
        reasoningEffort (productionJson env) `shouldBe` Just "low"

      it "emits medium reasoning when effort is unset" $ withUserConfig $ do
        writeSettings (".hach" </> "settings.json") "{\"permission_mode\":\"default\"}"
        env <- envFromLoadedSettings
        reasoningEffort (productionJson env) `shouldBe` Just "medium"

      it "preserves effort when the active model changes" $ withUserConfig $ do
        writeSettings (".hach" </> "settings.json") "{\"effort_level\":\"high\"}"
        env <- envFromLoadedSettings
        let runEnv = runEnvForModel "~openai/gpt-mini-latest" env
        ioModel runEnv `shouldBe` "~openai/gpt-mini-latest"
        reasoningEffort (productionJson runEnv) `shouldBe` Just "high"

      it "rejects unsupported effort from loaded settings" $ withUserConfig $ do
        writeSettings (".hach" </> "settings.json") "{\"effort_level\":\"turbo\"}"
        result <- loadLayeredSettings testDir
        either show (const "") result `shouldContain` "Unsupported effort_level: turbo"

reasoningEffort :: Aeson.Value -> Maybe Text
reasoningEffort (Aeson.Object o) =
  case KeyMap.lookup "reasoning" o of
    Just (Aeson.Object r) ->
      case KeyMap.lookup "effort" r of
        Just (Aeson.String e) -> Just e
        _ -> Nothing
    _ -> Nothing
reasoningEffort _ = Nothing

evaluatorSpec :: Spec
evaluatorSpec = describe "goal evaluator" $ do
  describe "verdict protocol" $ do
    it "uses ok and treats impossible as meaningful only for a negative verdict" $ do
      parseGoalEvaluation "```json\n{\"ok\":true,\"impossible\":true,\"reason\":\"  Tests passed.  \"}\n```"
        `shouldBe` GoalEvaluation GoalMet "Tests passed." Nothing
      parseGoalEvaluation "A verdict: {\"ok\":false,\"impossible\":true,\"reason\":\"Contradiction\"}."
        `shouldBe` GoalEvaluation GoalImpossible "Contradiction" Nothing
      parseGoalEvaluation "{\"ok\":false,\"impossible\":\"true\",\"reason\":123}"
        `shouldBe` GoalEvaluation GoalNotYetMet "" Nothing

    it "accepts a leading yes or no when there is no object" $ do
      parseGoalEvaluation " YES. The tool reported success. "
        `shouldBe` GoalEvaluation GoalMet "YES. The tool reported success." Nothing
      parseGoalEvaluation "No, the output does not prove success."
        `shouldBe` GoalEvaluation GoalNotYetMet "No, the output does not prove success." Nothing

    it "reports malformed or ambiguous output as an evaluator error, never a block" $ do
      forM_ ["", "unknown", "Nobody knows", "Yes_please", "Yes, but {", "{\"ok\":\"true\"}", "{\"verdict\":\"met\"}"] $ \text ->
        parseGoalEvaluation text `shouldSatisfy` \case
          GoalEvaluatorError reason Nothing -> "unreadable verdict" `T.isPrefixOf` reason
          _ -> False

  around_ withDefaultGoalEnv $ describe "completion request" $ do
    it "asks with rendered transcript evidence, no tools, medium effort, and a 512-token cap" $
      Fixture.withInferenceFixture [Fixture.completion "{\"ok\":true,\"reason\":\"TESTS PASSED\"}"] $ \fx -> do
        env <- evaluatorTestEnv InterfaceOpenAICompatible fx (Just "session-key") "."
        let history =
              [ SystemMsg "private instructions"
              , UserMsg "Run the tests"
              , AssistantMsg (Just "Checking now") [ToolCall "id" "Bash" "{ \"command\": \"make test\" }"]
              , ToolMsg "id" "Bash" "TESTS PASSED"
              , AssistantMsg (Just "Done") []
              ]
            alg = ioAlgebra (env { ioEffortLevel = Just EffortHigh })
        interpEvaluate alg "tests pass" history `shouldReturn` GoalEvaluation GoalMet "TESTS PASSED" Nothing
        request <- evaluatorTestRequest fx
        requestField ["model"] request `shouldBe` Just (Aeson.String "session-model")
        requestField ["max_completion_tokens"] request `shouldBe` Just (Aeson.Number 512)
        requestField ["tools"] request `shouldBe` Nothing
        requestField ["tool_choice"] request `shouldBe` Nothing
        requestField ["reasoning_effort"] request `shouldBe` Just (Aeson.String "medium")
        case Aeson.fromJSON <$> requestField ["messages"] request of
          Just (Aeson.Success [SystemMsg instructions, UserMsg prompt]) -> do
            instructions `shouldSatisfy` T.isInfixOf "independently confirm"
            instructions `shouldSatisfy` T.isInfixOf "quoting specific text from the transcript"
            prompt `shouldBe` T.intercalate "\n"
              [ "<transcript>"
              , "User: Run the tests\n"
              , "Assistant: Checking now"
              , "[tool call Bash({\"command\":\"make test\"})]\n"
              , "Tool result (Bash): TESTS PASSED\n"
              , "Assistant: Done"
              , "</transcript>\n"
              , "Based on the conversation transcript above, has the following stopping condition been satisfied? Answer based on transcript evidence only."
              , "Condition: tests pass"
              ]
          _ -> expectationFailure "expected one evaluator system message and one user prompt"

    it "fits the transcript to the resolved judge's cached window, with argument and result bounds" $
      Fixture.withSandbox $ \ws ->
        withTestEnvs [("HACH_CACHE_DIR", Just ws), ("ANTHROPIC_DEFAULT_HAIKU_MODEL", Just "small-judge")] $
          Fixture.withInferenceFixture [Fixture.completion "No."] $ \fx -> do
            saveOpenRouterModelsCache (ws </> "openrouter-models.json") (Map.singleton "anthropic/small-judge" 3500)
            env <- evaluatorTestEnv InterfaceOpenRouter fx (Just "router-key") ws
            let raw = "{\"input\":\"" <> T.replicate 450 "a" <> "\"}"
                history =
                  [ UserMsg (T.replicate 2000 "o")
                  , AssistantMsg Nothing [ToolCall "id" "read_file" raw]
                  , ToolMsg "id" "read_file" (T.replicate 6500 "r")
                  , AssistantMsg (Just "Newest evidence") []
                  ]
            interpEvaluate (ioAlgebra env) "done" history `shouldReturn` GoalEvaluation GoalNotYetMet "No." Nothing
            request <- evaluatorTestRequest fx
            requestField ["model"] request `shouldBe` Just (Aeson.String "anthropic/small-judge")
            requestField ["max_tokens"] request `shouldBe` Just (Aeson.Number 512)
            case Aeson.fromJSON <$> requestField ["messages"] request of
              Just (Aeson.Success [SystemMsg _, UserMsg prompt]) -> do
                prompt `shouldSatisfy` T.isInfixOf "<transcript>\n[earlier transcript omitted]\n\nAssistant: [tool call read_file("
                prompt `shouldSatisfy` T.isInfixOf "[truncated 87 chars])]"
                prompt `shouldSatisfy` T.isInfixOf ("[truncated 551 chars]\n\nAssistant: Newest evidence\n</transcript>")
                prompt `shouldNotSatisfy` T.isInfixOf (T.replicate 100 "o")
              _ -> expectationFailure "expected an evaluator transcript"

    it "routes the evaluator's model and effort override through the selected provider's own connection" $
      Fixture.withInferenceFixture [] $ \sessionFx ->
        Fixture.withInferenceFixture [Fixture.completion "Yes."] $ \judgeFx ->
          withTestEnvs
            [ ("OPENAI_API_KEY", Just "judge-key")
            , ("OPENAI_BASE_URL", Just (T.unpack (Fixture.fixtureBaseUrl judgeFx)))
            , ("ANTHROPIC_DEFAULT_HAIKU_MODEL", Just "  judge-model  ")
            , ("CLAUDE_CODE_GOAL_REASONING_EFFORT", Just "  XHIGH ")
            , ("CLAUDE_CODE_GOAL_PROVIDER", Just "  OpenAI-Compatible  ")
            ] $ do
              env <- evaluatorTestEnv InterfaceOpenRouter sessionFx (Just "session-key") "."
              interpEvaluate (ioAlgebra env) "done" [] `shouldReturn` GoalEvaluation GoalMet "Yes." Nothing
              Fixture.fixtureRequests sessionFx `shouldReturn` []
              request <- evaluatorTestRequest judgeFx
              requestField ["model"] request `shouldBe` Just (Aeson.String "judge-model")
              requestField ["reasoning_effort"] request `shouldBe` Just (Aeson.String "xhigh")
              Fixture.requestHeader "authorization" request `shouldBe` Just "Bearer judge-key"

    it "uses the session model when the requested provider is unknown" $
      Fixture.withInferenceFixture [Fixture.completion "Yes."] $ \fx ->
        withTestEnvs [("CLAUDE_CODE_GOAL_PROVIDER", Just "unknown"), ("ANTHROPIC_DEFAULT_HAIKU_MODEL", Just "judge-model")] $ do
          env <- evaluatorTestEnv InterfaceOpenAICompatible fx (Just "session-key") "."
          interpEvaluate (ioAlgebra env) "done" [] `shouldReturn` GoalEvaluation GoalMet "Yes." Nothing
          request <- evaluatorTestRequest fx
          requestField ["model"] request `shouldBe` Just (Aeson.String "session-model")

    it "routes a ChatGPT goal provider override with its requested model instead of falling back to the session" $
      Fixture.withInferenceFixture [] $ \sessionFx ->
        Fixture.withSandbox $ \homeDir ->
          withTestEnvs
            [ ("HOME", Just homeDir)
            , ("CLAUDE_CODE_GOAL_PROVIDER", Just "chatgpt")
            , ("ANTHROPIC_DEFAULT_HAIKU_MODEL", Just "gpt-6.1-terra")
            , ("CLAUDE_CODE_GOAL_REASONING_EFFORT", Just "medium")
            ] $ do
              env <- evaluatorTestEnv InterfaceOpenAICompatible sessionFx Nothing "."
              result <- interpEvaluate (ioAlgebra env) "done" []
              result `shouldSatisfy` \case
                GoalEvaluatorError err Nothing -> "ChatGPT" `T.isInfixOf` err
                _ -> False
              Fixture.fixtureRequests sessionFx `shouldReturn` []
              readIORef (ioLastGoalEvalTarget env) `shouldReturn` Just ("chatgpt", "gpt-6.1-terra")

    it "retains usage on unreadable output and redacts credentials from the diagnostic" $ do
      let reply = Fixture.completionWith "unclear judge-key" (Just (Fixture.usage 12 5 Nothing))
      Fixture.withInferenceFixture [reply] $ \fx -> do
        env <- evaluatorTestEnv InterfaceOpenAICompatible fx (Just "judge-key") "."
        result <- interpEvaluate (ioAlgebra env) "done" []
        case result of
          GoalEvaluatorError reason reported -> do
            reason `shouldBe` "unreadable verdict: unclear [REDACTED]"
            reported `shouldBe` Just (mkTokenUsage 12 5 17)
            goalEvaluationAttempts result `shouldBe`
              [GoalEvalAttemptUsage "openai-compatible" "session-model" (mkTokenUsage 12 5 17)]
          other -> expectationFailure ("expected GoalEvaluatorError, got " <> show other)

    it "retains usage on a completion without a verdict" $ do
      let reply = Fixture.completionWith "" (Just (Fixture.usage 12 5 Nothing))
      Fixture.withInferenceFixture [reply] $ \fx -> do
        env <- evaluatorTestEnv InterfaceOpenAICompatible fx Nothing "."
        result <- interpEvaluate (ioAlgebra env) "done" []
        result `shouldSatisfy` \case
          GoalEvaluatorError _ (Just reported) -> reported == mkTokenUsage 12 5 17
          _ -> False

    it "returns an API error rather than a block and does not retry" $
      Fixture.withInferenceFixture [Fixture.reply 500 "judge offline"] $ \fx -> do
        env <- evaluatorTestEnv InterfaceOpenAICompatible fx Nothing "."
        result <- interpEvaluate (ioAlgebra env) "done" []
        result `shouldSatisfy` \case
          GoalEvaluatorError reason Nothing -> "judge offline" `T.isInfixOf` reason
          _ -> False
        (length <$> Fixture.fixtureRequests fx) `shouldReturn` 1

    it "does not turn cancellation of an in-flight request into a verdict" $
      Fixture.withInferenceFixture [Fixture.Stall] $ \fx -> do
        env <- evaluatorTestEnv InterfaceOpenAICompatible fx Nothing "."
        withAsync (interpEvaluate (ioAlgebra env) "done" []) $ \evaluator -> do
          Fixture.awaitRequestCount fx 1 `shouldReturn` True
          cancel evaluator
          result <- poll evaluator
          result `shouldSatisfy` \case
            Just (Left _) -> True
            _ -> False

withDefaultGoalEnv :: IO a -> IO a
withDefaultGoalEnv = withTestEnvs
  [ ("ANTHROPIC_DEFAULT_HAIKU_MODEL", Nothing)
  , ("CLAUDE_CODE_GOAL_REASONING_EFFORT", Nothing)
  , ("CLAUDE_CODE_GOAL_PROVIDER", Nothing)
  ]

withTestEnvs :: [(String, Maybe String)] -> IO a -> IO a
withTestEnvs bindings action = foldr (uncurry withTestEnv) action bindings

withTestEnv :: String -> Maybe String -> IO a -> IO a
withTestEnv name value action = bracket (lookupEnv name) set (\_ -> set value >> action)
  where
    set = maybe (unsetEnv name) (setEnv name)

evaluatorTestEnv :: InferenceInterface -> Fixture.Fixture -> Maybe Text -> FilePath -> IO IOEnv
evaluatorTestEnv iface fx key workspace = do
  conn <- either fail pure (mkInferenceConnection iface (Fixture.fixtureBaseUrl fx) key)
  newIOEnvWithPermissions defaultIOEnvPermissions conn "session-model" workspace False

evaluatorTestRequest :: Fixture.Fixture -> IO Fixture.CapturedRequest
evaluatorTestRequest fx = do
  requests <- Fixture.fixtureRequests fx
  case requests of
    [request] -> pure request
    _ -> fail ("expected one evaluator request, got " <> show (length requests))

requestField :: [Text] -> Fixture.CapturedRequest -> Maybe Aeson.Value
requestField keys request = Fixture.requestJson request >>= Fixture.jsonAt keys

renderEventQuietSpec :: Spec
renderEventQuietSpec = describe "renderEventIO in quiet (--print) mode" $ do
  let notices =
        [ EvError "boom"
        , EvGoalSet "cond"
        , EvGoalMessage "Goal achieved (1s): cond\nEvaluator: tool output confirms it."
        , EvGoalMessage "Goal evaluator error: unavailable. The goal stays set."
        , EvPermissionDenied "bash" "denied"
        , EvPermissionAsk 1 "bash" "{}" "ask"
        , EvNotificationSent "note"
        ]

  it "writes nothing for EvDone, leaving the answer to formatPrintResult" $ do
    (out, err) <- captureStdStreams (renderEventIO False (EvDone "4"))
    out `shouldBe` ""
    err `shouldBe` ""

  it "keeps notices off stdout and reports them on stderr" $
    mapM_ (\ev -> do
      (out, err) <- captureStdStreams (renderEventIO False ev)
      out `shouldBe` ""
      err `shouldNotBe` "") notices

  it "still prints the Final Answer banner when verbose" $ do
    (out, _) <- captureStdStreams (renderEventIO True (EvDone "4"))
    out `shouldContain` "Final Answer"
    out `shouldContain` "4"

  it "prints a goal warning exactly once when the core also emits lifecycle telemetry" $ do
    let warning = "Goal paused after 8 turns in a row without tool use; it stays set and evaluation resumes after your next prompt."
    (out, err) <- captureStdStreams $ mapM_ (renderEventIO False)
      [EvGoalEvaluated GoalNotYetMet "evidence missing", EvGoalBlocked "cond", EvGoalMessage warning]
    out `shouldBe` ""
    err `shouldBe` T.unpack warning <> "\n"

captureStdStreams :: IO () -> IO (String, String)
captureStdStreams action = do
  tmp <- getTemporaryDirectory
  (outPath, outH) <- openTempFile tmp "hach-stdout"
  (errPath, errH) <- openTempFile tmp "hach-stderr"
  hFlush stdout
  hFlush stderr
  savedOut <- hDuplicate stdout
  savedErr <- hDuplicate stderr
  (do hDuplicateTo outH stdout
      hDuplicateTo errH stderr
      action)
    `finally` do
      hFlush stdout
      hFlush stderr
      hDuplicateTo savedOut stdout
      hDuplicateTo savedErr stderr
      hClose savedOut
      hClose savedErr
      hClose outH
      hClose errH
  out <- readFile' outPath
  err <- readFile' errPath
  removeFile outPath
  removeFile errPath
  pure (out, err)

-- Existing assertions verify the model-visible rendering of typed refusals.
permissionText :: AgentAlgebra IO -> Text -> Text -> IO (Maybe Text)
permissionText alg tool args = fmap (fmap permissionDenialReason) (interpCheckPermission alg tool args)
