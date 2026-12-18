{-# LANGUAGE OverloadedStrings #-}

-- | PTY acceptance journeys for the public TUI against the inference
-- fixture (Issue #246). The real @hach@ executable runs on a pseudo-terminal
-- of fixed size and type; the test consumes its output continuously and
-- synchronises on observed requests and rendered text, never on sleeps.
module Hach.InferenceTuiSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Exception (SomeException, bracket, try)
import Control.Monad (forM_, unless, void, when)
import Data.Aeson (Value (..), object, toJSON, (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Foldable (toList)
import Data.IORef
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Conc (atomically, newTVarIO, writeTVar)
import System.Directory (createDirectory, createDirectoryLink, doesPathExist, listDirectory, removeDirectory, renameDirectory, removeFile)
import System.Exit (ExitCode(..))
import System.FilePath ((</>), takeDirectory)
import System.IO (Handle, hClose, hFlush, hSetBinaryMode, hSetBuffering, BufferMode (..))
import System.Posix.IO (fdToHandle)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Posix.Terminal (openPseudoTerminal)
import System.Process
import System.Timeout (timeout)
import Test.Hspec

import Control.Concurrent.MVar (newEmptyMVar, putMVar)
import Hach.Core (AgentAlgebra(..))
import Hach.ExecutableFixture
import Hach.InferenceFixture
import Hach.Interpreter.IO (ioAlgebra, newIOEnv)
import Hach.Sessions (listSessions, loadSession)
import Hach.TUI.App (goalAgentConfig, runLiveGoalWithCriticHistory)
import Hach.TUI.State (activateGoal, updateTui)
import Hach.TUI.Types (RunState(..), TuiAction(..), TuiEvent(..), TuiStatus(..), WorkerEvent(..), activeTuiGoal, initialTuiState, tsConversation, tsRunState, tsStatus)
import Hach.Types (AgentEvent(..), AssistantResponse(..), GoalEvaluation(..), GoalVerdict(..), HookEvent(..), Message(..), ToolProfile(..), defaultHookResult, initialGoalState, siCostUsd, siId, siModel, siProvider, siTurns)

spec :: Spec
spec = describe "TUI on a pseudo-terminal" $ do
  describe "terminal mouse reporting" $ do
    let args = ["--provider", "openai-compatible", "--base-url", "http://127.0.0.1:1/v1", "--model", "tui-model"]
        reportsMouse bytes = any (`BS.isInfixOf` bytes)
          ["\ESC[?9h", "\ESC[?1000h", "\ESC[?1002h", "\ESC[?1003h"]
        check = checkEnv []
        checkEnv overrides flags expected = withSandbox $ \ws ->
          withTui ws overrides (flags <> args) $ \tui -> do
            submit tui "/cost reset"
            awaitText tui "Session token usage reset to 0."
            bytes <- readIORef (tuiOutput tui)
            reportsMouse bytes `shouldBe` expected
            ("\ESC[?1006h" `BS.isInfixOf` bytes) `shouldBe` expected
    it "requests positioned wheel reports by default" $ check [] True
    it "leaves native selection available with --no-mouse" $ check ["--no-mouse"] False
    forM_ ["alacritty", "alacritty-direct", "foot", "foot-direct"] $ \term ->
      it ("enables reporting on " <> term <> " unless disabled") $ do
        checkEnv [("TERM", term)] [] True
        checkEnv [("TERM", term)] ["--no-mouse"] False
    it "supports explicit mouse capture" $ check ["--mouse"] True
    it "keeps --no-mouse as an explicit override" $ check ["--mouse", "--no-mouse"] False
    it "lets a later --mouse opt back in" $ check ["--no-mouse", "--mouse"] True

  it "preserves prompt editing and restores the keyboard mode in direct iTerm2" $
    withSandbox $ \ws -> withInferenceFixture [completion "keypad draft received", completion "edited draft received"] $ \fx -> do
      let args = ["--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "tui-model"]
      withTuiEnding AlreadyQuitTui ws [("TERM_PROGRAM", "iTerm.app"), ("TMUX", ""), ("STY", "")] args $ \tui -> do
        (BS.isInfixOf "\ESC[>1u" <$> readIORef (tuiOutput tui)) `shouldReturn` True
        sendKeys tui "\ESC[11~"
        awaitText tui "Agent Keyboard Guide"
        sendKeys tui "\ESC[91;5u"
        sendKeys tui "Keypad \ESC[57399u\ESC[57400u\ESC[57409u\ESC[106;5usecond line\r"
        awaitText tui "keypad draft received"
        sendKeys tui "discard this\ESC[117;5uWrite release notess"
        awaitText tui "Write release notess"
        sendKeys tui "\DEL\ESC[127;3unotes today\ESC[1;67D\ESC[127;67u"
        sendKeys tui "summaryxx\ESC[104;5u\DEL\ESC[12~\ESC[13~\ESC[14~ \ESC[57414u"
        awaitText tui "edited draft received"
        requests <- fixtureRequests fx
        map lastUserPrompt requests `shouldBe` [Just "Keypad 01.\nsecond line", Just "Write release summary today"]
        sendKeys tui "\ESC[113;69u"
        awaitOutput tui "\ESC[<u"
      withTui ws [("TERM_PROGRAM", "iTerm.app"), ("TMUX", "fixture")] args $ \tui ->
        (BS.isInfixOf "\ESC[>1u" <$> readIORef (tuiOutput tui)) `shouldReturn` False

  it "accepts the next prompt draft without switching focus after submission" $
    withSandbox $ \ws -> do
      release <- newEmptyMVar
      withInferenceFixture [After release (completion "first answer"), completion "second answer"] $ \fx ->
        withTui ws [] ["--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "tui-model"] $ \tui -> do
          submit tui "first task"
          awaitRequestCount fx 1 `shouldReturn` True
          sendKeys tui "follow-up\ndraft"
          awaitText tui "draft"
          length <$> fixtureRequests fx `shouldReturn` 1
          putMVar release ()
          awaitText tui "ready"
          sendKeys tui "\r"
          awaitText tui "second answer"
          [_, followup] <- fixtureRequests fx
          lastUserPrompt followup `shouldBe` Just "follow-up\ndraft"

  it "uses the slimline prefix and sole bash schema in both normal and goal turns" $
    withSandbox $ \ws -> withInferenceFixture
      [completion "ordinary answer", completion "goal answer", completion "{\"ok\":true,\"reason\":\"observed\"}"] $ \fx -> do
        writeWorkspaceFile ws "AGENTS.md" "do-not-inline-this-marker"
        withTui ws goalEnv ["--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "tui-model"] $ \tui -> do
          submit tui "ordinary task"
          awaitText tui "ordinary answer"
          submit tui "/goal finish"
          awaitText tui "Evaluator: observed"
          [normal, goal, evaluator] <- fixtureRequests fx
          mapM_ (\req -> do
            Just (Array defs) <- pure (field ["tools"] req)
            map (jsonAt ["function", "name"]) (toList defs) `shouldBe` [Just (String "bash")]
            crBody req `shouldNotSatisfy` BC.isInfixOf "do-not-inline-this-marker") [normal, goal]
          field ["tools"] evaluator `shouldBe` Nothing

  it "runs an extended named tool in the TUI" $
    withSandbox $ \ws -> withInferenceFixture
      [ toolCallCompletion [toolCall "write" "write_file" (object ["path" .= ("tui-extended.txt" :: Text), "content" .= ("written" :: Text)])] Nothing
      , completion "extended answer"
      ] $ \fx -> do
        withTui ws [] ["--extended", "--permission-mode", "acceptEdits", "--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "tui-model"] $ \tui -> do
          submit tui "write a file"
          awaitText tui "extended answer"
          [first, second] <- fixtureRequests fx
          Just (Array defs) <- pure (field ["tools"] first)
          map (jsonAt ["function", "name"]) (toList defs)
            `shouldSatisfy` elem (Just (String "write_file"))
          contents second `shouldSatisfy` any (T.isPrefixOf "Successfully wrote 7 characters to tui-extended.txt")
        BS.readFile (ws </> "tui-extended.txt") `shouldReturn` "written"

  forM_ ["openrouter", "openai-compatible"] $ \provider ->
    it ("continues a " ++ provider ++ " tool turn after a connection drops without another prompt") $
      withSandbox $ \ws -> withInferenceFixture
        ([Reply 200 [] "{\"data\":[]}" | provider == "openrouter"] ++
         [ toolCallCompletion [toolCall "ls" "list_dir" (object ["path" .= ("." :: Text)])] Nothing
         , Hangup
         , completion "recovered-answer"
         ]) $ \fx -> withTui ws [("OPENROUTER_API_KEY", "fixture")]
          ["--extended", "--provider", provider, "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "tui-model"] $ \tui -> do
          submit tui "look around"
          awaitScreen tui "completion or terminal failure" (\s -> any (`isInfixOf` s) ["recovered-answer", "request failed"])
          rendered <- screenText tui
          rendered `shouldSatisfy` ("retrying in 1s (1/3)" `isInfixOf`)
          rendered `shouldSatisfy` ("recovered-answer" `isInfixOf`)
          [_, interrupted, resumed] <- filter ((== "/v1/chat/completions") . crPath) <$> fixtureRequests fx
          crBody resumed `shouldBe` crBody interrupted

  it "does not retry a disconnected automatic follow-up after /goal clear" $
    withSandbox $ \ws -> withInferenceFixture
      [Reply 200 [] "{}", completion "first receipt", completion "{\"ok\":false,\"reason\":\"missing stamp\"}", Hangup, completion "independent reply"] $ \fx ->
      withTui ws (("OPENROUTER_API_KEY", "fixture") : trustedGoalEnv "2")
        ["--provider", "openrouter", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "tui-model"] $ \tui -> do
          submit tui "/goal stamp receipt"
          awaitText tui "retrying in 1s (1/3)"
          submit tui "/goal clear"
          awaitText tui "Goal cleared: stamp receipt"
          awaitScreen tui "ready after clear" $ \s -> case T.breakOn "Goal cleared: stamp receipt" (T.pack s) of
            (_, suffix) -> "ready" `T.isInfixOf` suffix
          submit tui "independent inquiry"
          awaitText tui "independent reply"
          [_, kickoff, _, interrupted, fresh] <- fixtureRequests fx
          lastUserPrompt interrupted `shouldSatisfy` maybe False ("missing stamp" `T.isInfixOf`)
          contents fresh `shouldBe` contents kickoff ++ ["first receipt", "independent inquiry"]

  it "stops after three retries of a dropped OpenRouter connection" $
    withSandbox $ \ws -> withInferenceFixture (Reply 200 [] "{}" : replicate 4 Hangup) $ \fx ->
      withTui ws [("OPENROUTER_API_KEY", "fixture")]
        ["--base-url", T.unpack (fixtureBaseUrl fx), "--model", "tui-model"] $ \tui -> do
          submit tui "look around"
          awaitText tui "retrying in 1s (1/3)"
          awaitText tui "NoResponseDataReceived"
          [_, firstRequest, retry1, retry2, retry3] <- fixtureRequests fx
          map crBody [retry1, retry2, retry3] `shouldBe` replicate 3 (crBody firstRequest)

  it "shows a persisted TodoWrite checklist after restart through /tasks (#222)" $
    withSandbox $ \ws -> do
      withInferenceFixture
        [ toolCallCompletion [toolCall "save" "TodoWrite" (object ["tasks" .= (["ship-the-report"] :: [Text])])] Nothing
        , completion "done"
        ] $ \fx -> do
          result <- runHach (hachRun ws
            [ "--no-tui", "--extended", "--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx)
            , "--model", "fixture", "--permission-mode", "acceptEdits", "save checklist" ])
          hrStdout result `shouldSatisfy` ("Saved 1 todo items" `isInfixOf`)
      withInferenceFixture [] $ \fx ->
        withTui ws []
          ["--extended", "--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "tui-model"] $ \tui -> do
            submit tui "/tasks"
            awaitText tui "Checklist:"
            awaitText tui "[ ] ship-the-report"
            fixtureRequests fx `shouldReturn` []

  it "shows empty and malformed checklist results through /tasks (#222)" $
    withSandbox $ \ws -> withInferenceFixture [] $ \fx ->
      withTui ws []
        ["--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "tui-model"] $ \tui -> do
          submit tui "/tasks"
          awaitText tui "No active tasks."
          writeWorkspaceFile ws ".claude/todos.json" "not-json"
          submit tui "/tasks"
          awaitText tui "Checklist error (.claude/todos.json):"
          fixtureRequests fx `shouldReturn` []

  it "runs a turn with a Tool Card, switches model, reports unknown cost, and recovers from cancellation" $
    withSandbox $ \ws -> do
      writeWorkspaceFile ws (".hach/settings.json") "{\"effort_level\": \"low\"}"
      withInferenceFixture
        [ toolCallCompletion [toolCall "call_ls" "list_dir" (object ["path" .= ("." :: Text)])] (Just (usage 30 4 Nothing))
        , completionWith "fixture-answer-one" (Just (usage 40 6 Nothing))
        , completion "fixture-answer-two"
        , Stall
        , completion "fixture-answer-three"
        ] $ \fx ->
        withTui ws [("OPENAI_API_KEY", "sk-tui")]
          ["--extended", "--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "tui-model"] $ \tui -> do
            -- A normal turn with a Tool Card.
            submit tui "look around"
            awaitText tui "fixture-answer-one"
            screenText tui >>= (`shouldSatisfy` ("list_dir" `isInfixOf`))
            reqs1 <- fixtureRequests fx
            length reqs1 `shouldBe` 2

            -- Switching model keeps the connection but resets reasoning effort.
            submit tui "/model other-model"
            awaitText tui "Model switched to: other-model"
            submit tui "and again"
            awaitText tui "fixture-answer-two"
            [first', _, third] <- fixtureRequests fx
            field ["model"] first' `shouldBe` Just (String "tui-model")
            field ["model"] third `shouldBe` Just (String "other-model")
            requestHeader "authorization" third `shouldBe` Just "Bearer sk-tui"
            crPath third `shouldBe` crPath first'
            field ["reasoning_effort"] first' `shouldBe` Just (String "low")
            field ["reasoning_effort"] third `shouldBe` Nothing

            -- Missing cost is reported as unknown, never estimated.
            submit tui "/cost"
            awaitText tui "not reported by the endpoint"
            screenText tui >>= (`shouldNotSatisfy` ("Estimated Cost" `isInfixOf`))

            -- Cancel an outstanding request, then run another task.
            submit tui "hang please"
            arrived <- awaitRequestCount fx 4
            arrived `shouldBe` True
            sendKeys tui "\ETX"
            awaitText tui "cancelled"
            submit tui "after the cancel"
            awaitText tui "fixture-answer-three"
            reqs3 <- fixtureRequests fx
            length reqs3 `shouldBe` 5
            screenText tui >>= (`shouldNotSatisfy` ("sk-tui" `isInfixOf`))
  it "cycles through favorites after restarting the TUI" $
    withSandbox $ \ws -> do
      let args = ["--provider", "openai-compatible", "--base-url", "http://127.0.0.1:1/v1", "--model", "tui-model"]
      withTui ws [] args $ \tui -> do
        submit tui "/model favorite"
        awaitText tui "Favorite added: openai-compatible:tui-model"
        submit tui "/model favorite-id"
        awaitText tui "Model switched to: favorite-id"
        submit tui "/model favorite"
        awaitText tui "Favorite added: openai-compatible:favorite-id"
      withTui ws [] args $ \tui -> do
        sendKeys tui "\DLE"
        awaitText tui "Model switched to: favorite-id"
        sendKeys tui "\DLE"
        awaitText tui "Model switched to: tui-model"

  it "follows the evaluator's not-met guidance automatically and reports the achieved goal through /goal" $
    withSandbox $ \ws -> withInferenceFixture
      [ completion "Draft receipt"
      , completion "{\"ok\":false,\"reason\":\"missing receipt number\"}"
      , completion "Receipt number R-29"
      , completion "{\"ok\":true,\"reason\":\"number confirmed\"}"
      ] $ \fx -> do
        withTui ws (trustedGoalEnv "2") (goalArgs fx) $ \tui -> do
          submit tui "/goal number the receipt"
          awaitText tui "Goal not yet met (turn 1"
          awaitText tui "Evaluator: number confirmed"
          awaitText tui "ready"
          submit tui "/goal"
          awaitText tui "Goal achieved: number the receipt"
          awaitText tui "/goal <condition> to set another"
        reqs@[_, _, followup, judge] <- fixtureRequests fx
        map (isJust . field ["tools"]) reqs `shouldBe` [True, False, True, False]
        contents followup `shouldContain` ["Draft receipt"]
        lastUserPrompt followup `shouldSatisfy` maybe False (\text ->
          "missing receipt number" `T.isInfixOf` text && "number the receipt" `T.isInfixOf` text)
        lastUserPrompt judge `shouldSatisfy` maybe False (T.isInfixOf "Receipt number R-29")

  it "retains a completed tool exchange when /goal replaces a goal during its next model request" $
    withSandbox $ \ws -> do
      writeWorkspaceFile ws "receipt.txt" "observed-receipt-97"
      let readReceipt = toolCall "read-receipt" "read_file" (object ["path" .= ("receipt.txt" :: Text)])
      release <- newEmptyMVar
      withInferenceFixture
        [ toolCallCompletion [readReceipt] Nothing
        , After release (completion "inspection finished")
        , completion "receipt filed"
        , completion "{\"ok\":true,\"reason\":\"filing confirmed\"}"
        ] $ \fx -> do
          withTui ws goalEnv ("--extended" : goalArgs fx) $ \tui -> do
            submit tui "/goal inspect the receipt"
            awaitRequestCount fx 2 `shouldReturn` True
            submit tui "/goal file the receipt"
            awaitText tui "Goal set: file the receipt"
            putMVar release ()
            awaitText tui "Evaluator: filing confirmed"
          [_, stalled, replacement, judge] <- fixtureRequests fx
          let exchange = filter (\msg -> jsonAt ["role"] msg `elem` [Just (String "assistant"), Just (String "tool")])
              retained = exchange (messages stalled)
          [call, result] <- pure retained
          jsonAt ["tool_calls"] call `shouldBe` Just (toJSON [readReceipt])
          jsonAt ["tool_call_id"] result `shouldBe` Just (String "read-receipt")
          content result `shouldSatisfy` maybe False (T.isInfixOf "observed-receipt-97")
          exchange (messages replacement) `shouldSatisfy` (retained `isPrefixOf`)
          lastUserPrompt replacement `shouldSatisfy` maybe False (T.isInfixOf "condition: \"file the receipt\"")
          lastUserPrompt judge `shouldSatisfy` maybe False (T.isSuffixOf "Condition: file the receipt")

  it "keeps goal checkpoints and the final TUI save together after live workspace replacement" $
    withSandbox $ \ws -> do
      let original = ws <> "-previous"
      withInferenceFixture
        [ completion "inventory counted"
        , completion "{\"ok\":false,\"reason\":\"awaiting receipt\"}"
        ] $ \fx -> withTui ws goalEnv (goalArgs fx) $ \tui -> do
          renameDirectory ws original
          createDirectory ws
          submit tui "/goal finish inventory"
          awaitText tui "Goal paused after 1 turns"
      status <- runHach (hachRun ws ["--print", "--continue", "/goal"])
      hrExit status `shouldBe` ExitFailure 1
      hrStdout status `shouldContain` "No stored session found in workspace."
      sandboxSessionsDir ws >>= listDirectory >>= (`shouldBe` [])
      removeDirectory ws
      renameDirectory original ws
      withInferenceFixture [] $ \fx -> withTui ws goalEnv (goalArgs fx ++ ["--continue"]) $ \tui -> do
        awaitText tui "inventory counted"
        awaitText tui "Goal restored: finish inventory"

  describe "interactive goal trust" $ do
    it "declines without approving or sending a request, then starts the same goal on approval" $
      withSandbox $ \ws -> do
        writeWorkspaceFile ws ".hach/settings.json" "{}"
        withInferenceFixture
          [ completion "receipt filed"
          , completion "{\"ok\":true,\"reason\":\"filing confirmed\"}"
          ] $ \fx -> do
            withTui ws [] (goalArgs fx) $ \tui -> do
              submit tui "/goal leave this one unapproved"
              awaitText tui "Trust this workspace for /goal?"
              awaitText tui ws
              sendKeys tui "\ESC[200~y\ESC[201~\r\ESC"
              awaitText tui "Workspace trust declined."
              submit tui "/goal"
              awaitText tui "No goal set. Usage: /goal <condition>"
              fixtureRequests fx `shouldReturn` []
              doesPathExist (takeDirectory ws </> ".hach-goal-trust") `shouldReturn` False
              submit tui "/goal file the receipt"
              awaitText tui "Goal: \"file the receipt\""
              sendKeys tui "y"
              awaitText tui "Evaluator: filing confirmed"
            [kickoff, _] <- fixtureRequests fx
            lastUserPrompt kickoff `shouldSatisfy` maybe False (T.isInfixOf "condition: \"file the receipt\"")
        withInferenceFixture
          [ completion "second receipt filed"
          , completion "{\"ok\":true,\"reason\":\"saved trust worked\"}"
          ] $ \fx -> withTui ws [] (goalArgs fx) $ \tui -> do
            submit tui "/goal file another receipt"
            awaitText tui "Evaluator: saved trust worked"
            screenText tui >>= (`shouldNotContain` "Trust this workspace for /goal?")

    it "asks separately for the worktree and its launch directory" $
      withSandbox $ \ws -> do
        let git args = do
              (code, _, err) <- readCreateProcessWithExitCode (proc "git" args) { cwd = Just ws } ""
              unless (code == ExitSuccess) (expectationFailure err)
        writeWorkspaceFile ws ".hach/settings.json" "{}"
        git ["init", "--initial-branch=main"]
        git ["add", ".hach/settings.json"]
        git ["-c", "user.name=Fixture", "-c", "user.email=fixture@example.invalid", "-c", "commit.gpgsign=false", "commit", "-m", "fixture"]
        withInferenceFixture
          [ completion "receipt filed"
          , completion "{\"ok\":true,\"reason\":\"both directories approved\"}"
          ] $ \fx -> withTui ws [] (["--worktree", "receipt"] ++ goalArgs fx) $ \tui -> do
            submit tui "/goal leave root unapproved"
            awaitText tui (show (ws </> ".agents/worktrees/receipt"))
            sendKeys tui "y"
            awaitText tui (show ws)
            sendKeys tui "n"
            awaitText tui "Workspace trust declined."
            fixtureRequests fx `shouldReturn` []
            length <$> listDirectory (takeDirectory ws </> ".hach-goal-trust") `shouldReturn` 1
            submit tui "/goal file the receipt"
            awaitText tui "Goal: \"file the receipt\""
            sendKeys tui "y"
            awaitText tui "Evaluator: both directories approved"

    it "does not offer to override a launcher denial or user hook restrictions" $
      withSandbox $ \ws -> do
        writeWorkspaceFile ws ".hach/settings.json" "{}"
        withInferenceFixture [] $ \fx -> do
          withTui ws [("HACH_GOAL_TRUST", "{\"/\":false}")] (goalArgs fx) $ \tui -> do
            submit tui "/goal file the receipt"
            awaitText tui "HACH_GOAL_TRUST"
            screenText tui >>= (`shouldNotContain` "Trust this workspace for /goal?")
          writeWorkspaceFile (takeDirectory ws) ".config/hach/settings.json" "{\"disableAllHooks\":true}"
          withTui ws [] (goalArgs fx) $ \tui -> do
            submit tui "/goal file the receipt"
            awaitText tui "hooks are restricted"
            screenText tui >>= (`shouldNotContain` "Trust this workspace for /goal?")
          fixtureRequests fx `shouldReturn` []
        doesPathExist (takeDirectory ws </> ".hach-goal-trust") `shouldReturn` False

    it "rechecks project hook restrictions before starting an approved goal" $
      withSandbox $ \ws -> do
        writeWorkspaceFile ws ".hach/settings.json" "{\"disableAllHooks\":true}"
        withInferenceFixture [] $ \fx -> withTui ws [] (goalArgs fx) $ \tui -> do
          submit tui "/goal file the receipt"
          awaitText tui "Trust this workspace for /goal?"
          sendKeys tui "y"
          awaitText tui "hooks are restricted"
          fixtureRequests fx `shouldReturn` []
          submit tui "/goal"
          awaitText tui "No goal set. Usage: /goal <condition>"

    it "does not approve a different workspace if the path changes while the prompt is open" $
      withSandbox $ \ws -> do
        writeWorkspaceFile ws ".hach/settings.json" "{}"
        withInferenceFixture [] $ \fx -> withTui ws [] (goalArgs fx) $ \tui -> do
          submit tui "/goal file the receipt"
          awaitText tui "Trust this workspace for /goal?"
          let moved = ws <> "-moved"
          renameDirectory ws moved
          createDirectoryLink moved ws
          sendKeys tui "Y"
          awaitText tui "Workspace trust changed."
          fixtureRequests fx `shouldReturn` []
          doesPathExist (takeDirectory ws </> ".hach-goal-trust") `shouldReturn` False

    it "does not start a goal if the approval store becomes unsafe while the prompt is open" $
      withSandbox $ \ws -> do
        writeWorkspaceFile ws ".hach/settings.json" "{}"
        withInferenceFixture [] $ \fx -> withTui ws [] (goalArgs fx) $ \tui -> do
          submit tui "/goal file the receipt"
          awaitText tui "Trust this workspace for /goal?"
          writeWorkspaceFile (takeDirectory ws) ".hach-goal-trust" "not a trust directory"
          sendKeys tui "y"
          awaitText tui "Unsafe goal trust store"
          fixtureRequests fx `shouldReturn` []
          submit tui "/goal"
          awaitText tui "No goal set. Usage: /goal <condition>"

  it "refuses an ordinary prompt for a saved goal after workspace trust is revoked" $
    withSandbox $ \ws -> do
      withInferenceFixture
        [ completion "started work"
        , completion "{\"ok\":false,\"reason\":\"more work needed\"}"
        ] $ \fx -> withTui ws goalEnv (goalArgs fx) $ \tui -> do
          submit tui "/goal finish the ledger"
          awaitText tui "Goal paused after 1 turns"
      withInferenceFixture [] $ \fx -> do
        withTui ws [("HACH_GOAL_TRUST", "{\"/\":false}")] (goalArgs fx ++ ["--continue"]) $ \tui -> do
          awaitText tui "Goal restored: finish the ledger"
          submit tui "continue working on the ledger"
          awaitText tui "/goal is only available in trusted workspaces"
        fixtureRequests fx `shouldReturn` []

  it "keeps a visible verdict when the user interrupts the Stop hook" $
    withSandbox $ \ws -> do
      writeWorkspaceFile ws ".hach/settings.json"
        "{\"hooks\":[[\"stop\",[{\"handler\":{\"type\":\"command\",\"command\":\"i=0; while test ! -f release-stop && test $i -lt 200; do sleep 0.1; i=$((i+1)); done\"}}]]]}"
      withInferenceFixture [completion "prepared", completion "{\"ok\":true,\"reason\":\"settled-71852\"}",
                            completion "checked", completion "{\"ok\":true,\"reason\":\"verified\"}"] $ \fx -> do
        withTui ws goalEnv (goalArgs fx) $ \tui -> do
          submit tui "/goal prepare archive"
          awaitText tui "Evaluator: settled-71852"
          sendKeys tui "\ESC"
          awaitText tui "cancelled"
          writeWorkspaceFile ws "release-stop" "ok"
          submit tui "/goal recall the evidence"
          awaitText tui "Evaluator: verified"
        [_, _, agent, judge] <- fixtureRequests fx
        mapM_ (\request -> crBody request `shouldSatisfy` BC.isInfixOf "settled-71852") [agent, judge]

  it "restores an interrupted goal only on resume and evaluates the next ordinary prompt" $
    withSandbox $ \ws ->
      withInferenceFixture
        [ completion "work before interruption"
        , Stall
        , completion "work after interruption"
        , completion "{\"ok\":true,\"reason\":\"confirmed-complete\"}"
        ] $ \fx -> do
          withTui ws goalEnv (goalArgs fx) $ \tui -> do
            submit tui "/goal finish the report"
            awaitText tui "Goal set: finish the report"
            awaitRequestCount fx 2 `shouldReturn` True
            awaitScreen tui "a positive goal elapsed time" $ \screen ->
              any (`isInfixOf` screen) ["goal " <> show n | n <- [1 .. 9 :: Int]]
            sendKeys tui "\ESC"
            awaitText tui "cancelled"
          withTui ws goalEnv (goalArgs fx) $ \tui -> do
            submit tui "/goal"
            awaitText tui "No goal set. Usage: /goal <condition>"
            length <$> fixtureRequests fx `shouldReturn` 2
          withTui ws goalEnv (goalArgs fx ++ ["--continue"]) $ \tui -> do
            awaitText tui "Goal restored: finish the report"
            submit tui "/goal"
            awaitText tui "Goal active: finish the report (not yet evaluated)"
            length <$> fixtureRequests fx `shouldReturn` 2
            submit tui "check the report now"
            awaitText tui "Goal achieved"
            awaitText tui "Evaluator: confirmed-complete"
          [kickoff, _, resumed, _] <- fixtureRequests fx
          contents kickoff `shouldSatisfy` any (T.isInfixOf "Stop hook is now active with condition: \"finish the report\"")
          contents resumed `shouldContain` ["work before interruption", "check the report now"]
          filter (T.isInfixOf "Stop hook is now active") (contents resumed) `shouldBe`
            filter (T.isInfixOf "Stop hook is now active") (contents kickoff)
          withTui ws goalEnv (goalArgs fx ++ ["--continue"]) $ \tui -> do
            submit tui "/goal"
            awaitText tui "No goal set. Usage: /goal <condition>"
            length <$> fixtureRequests fx `shouldReturn` 4

  it "resumes with the completed answer and evaluator guidance and exact spend after SIGKILL during the not-met follow-up" $
    withSandbox $ \ws -> do
      let billed cost text = completionWith text (Just (usage 4 2 (Just cost)))
          sessions = sandboxSessionsDir ws >>= listSessions
          spend = map siCostUsd <$> sessions
          user text = object ["role" .= ("user" :: Text), "content" .= (text :: Text)]
          answer = object ["role" .= ("assistant" :: Text), "content" .= ("TUI receipt H-504" :: Text)]
      withInferenceFixture
        [ billed 0.125 "TUI receipt H-504"
        , billed 0.25 "{\"ok\":false,\"reason\":\"missing original date\"}"
        , Stall
        , billed 0.5 "dated"
        , billed 1 "{\"ok\":true,\"reason\":\"date recorded\"}"
        ] $ \fx -> do
          withTuiEnding KillTui ws (trustedGoalEnv "2") (goalArgs fx) $ \tui -> do
            submit tui "/model selected-model"
            awaitText tui "Model switched to: selected-model"
            submit tui "/goal date receipt"
            awaitRequestCount fx 3 `shouldReturn` True
          map (\info -> (siProvider info, siModel info, siCostUsd info)) <$> sessions
            `shouldReturn` [(Just "openai-compatible", "selected-model", 0.375)]
          withTui ws goalEnv (goalArgs fx ++ ["--continue"]) $ \tui -> do
            submit tui "/goal"
            awaitText tui "Goal active: date receipt (not yet evaluated)"
            submit tui "check date"
            awaitText tui "Evaluator: date recorded"
          [kickoff, _, pending, resumed, _] <- fixtureRequests fx
          Just guidance <- pure (lastUserPrompt pending)
          guidance `shouldSatisfy` T.isSuffixOf " tokens): missing original date\nGoal: date receipt"
          messages pending `shouldBe` messages kickoff ++ [answer, user guidance]
          messages resumed `shouldBe` messages kickoff ++ [answer, user (guidance <> "\n\ncheck date")]
          spend `shouldReturn` [1.875]

  forM_ [[], ["--autocompact", "6"]] $ \args -> do
    it ("retires a stalled follow-up when clearing and quitting: " ++ show args) $
      withSandbox $ \ws -> withInferenceFixture
        [ completion "first receipt", completion "{\"ok\":false,\"reason\":\"missing stamp\"}", Stall, completion "independent reply" ] $ \fx -> do
          withTui ws (trustedGoalEnv "2") (goalArgs fx ++ args) $ \tui -> do
            submit tui "/goal stamp receipt"
            awaitRequestCount fx 3 `shouldReturn` True
            submit tui "/goal clear"
            awaitText tui "Goal cleared: stamp receipt"
          withTui ws goalEnv (goalArgs fx ++ args ++ ["--continue"]) $ \tui -> do
            submit tui "independent inquiry"
            awaitText tui "independent reply"
          [kickoff, _, pending, resumed] <- fixtureRequests fx
          lastUserPrompt pending `shouldSatisfy` maybe False ("missing stamp" `T.isInfixOf`)
          contents resumed `shouldBe` contents kickoff ++ ["first receipt", "independent inquiry"]

    it ("preserves the prior verdict when clearing a new goal before its first checkpoint: " ++ show args) $
      withSandbox $ \ws -> withInferenceFixture
        [completion "first receipt", completion "{\"ok\":true,\"reason\":\"stamp verified\"}", completion "independent reply"] $ \fx -> do
          withTui ws goalEnv (goalArgs fx ++ args) $ \tui -> do
            submit tui "/goal stamp receipt"
            awaitText tui "Evaluator: stamp verified"
          withInferenceFixture [Stall] $ \hook -> do
            writeWorkspaceFile ws ".hach/settings.json" ("{\"hooks\":{\"user_prompt_submit\":[{\"handler\":{\"type\":\"http\",\"url\":\"" <> fixtureBaseUrl hook <> "\"}}]}}")
            withTui ws goalEnv (goalArgs fx ++ args ++ ["--continue"]) $ \tui -> do
              submit tui "/goal second task"
              awaitRequestCount hook 1 `shouldReturn` True
              submit tui "/goal clear"
              awaitText tui "Goal cleared: second task"
          writeWorkspaceFile ws ".hach/settings.json" "{}"
          withTui ws goalEnv (goalArgs fx ++ args ++ ["--continue"]) $ \tui -> do
            submit tui "independent inquiry"
            awaitText tui "independent reply"
          [_, _, resumed] <- fixtureRequests fx
          lastUserPrompt resumed `shouldSatisfy` maybe False ("Evaluator: stamp verified\n\nindependent inquiry" `T.isSuffixOf`)

    it ("does not publish a failed guidance checkpoint to a new TUI turn: " ++ show args) $
      withSandbox $ \ws -> do
        release <- newEmptyMVar
        withInferenceFixture [completion "first receipt", After release (completion "{\"ok\":false,\"reason\":\"missing stamp\"}"),
            completion "second receipt", completion "{\"ok\":true,\"reason\":\"verified now\"}"] $ \fx ->
          withTui ws (trustedGoalEnv "2") (goalArgs fx ++ args) $ \tui -> do
            submit tui "/goal stamp receipt"
            awaitRequestCount fx 2 `shouldReturn` True
            dir <- sandboxSessionsDir ws
            let saved = dir ++ ".saved"
            bracket (renameDirectory dir saved >> writeFile dir "not a directory")
              (\_ -> removeFile dir >> renameDirectory saved dir) $ \_ -> do
                putMVar release ()
                awaitText tui "Goal checkpoint failed"
            submit tui "independent inquiry"
            awaitText tui "Evaluator: verified now"
            [kickoff, _, fresh, _] <- fixtureRequests fx
            contents fresh `shouldBe` contents kickoff ++ ["first receipt", "independent inquiry"]

  forM_ [False, True] $ \late -> it ("does not prompt again after /goal clear at " ++
      if late then "the last pre-dispatch event" else "the not-met checkpoint") $
    withSandbox $ \ws -> do
      env <- newIOEnv "test" "tui-model" ws False
      detached <- newTVarIO False
      prompts <- newIORef []
      hooks <- newIORef []
      let condition = "date receipt"
          (running, _) = activateGoal 0 condition (initialTuiState "tui-model" Nothing)
      state <- newIORef running
      let dispatch event = modifyIORef' state (fst . updateTui (EvWorker 1 event))
          clear = do
            (cleared, actions) <- updateTui (EvSubmit "/goal clear") <$> readIORef state
            writeIORef state cleared
            actions `shouldBe` [ActionDetachGoal]
            atomically (writeTVar detached True)
          post event = case event of
            WorkerCheckpoint history _ | not late, GoalGuidanceMsg{} : _ <- reverse history -> do
              clear
              dispatch event
              tsConversation <$> readIORef state `shouldReturn` init history
            _ -> dispatch event
          algebra = (ioAlgebra env)
            { interpPrompt = \history _ -> do
                modifyIORef' prompts (history :)
                pure (Right (AssistantResponse (Just "original answer") [] Nothing))
            , interpEvaluate = \_ _ -> pure (GoalEvaluation GoalNotYetMet "missing date" Nothing)
            , interpRunHook = \event _ -> modifyIORef' hooks (event :) >> pure defaultHookResult
            , interpLog = \event -> do
                case event of
                  EvPromptingLLM n -> when (late && n > 2) clear
                  _ -> pure ()
                dispatch (WorkerAgent event)
            }
      runLiveGoalWithCriticHistory StandardTools post detached algebra (goalAgentConfig env "sys" (Just 2) Nothing)
        2 (initialGoalState condition) "original task" [] []
      readIORef prompts `shouldReturn` [[SystemMsg "sys", UserMsg "original task"]]
      readIORef hooks `shouldReturn` [HookStop, HookUserPromptSubmit]
      finished <- readIORef state
      activeTuiGoal finished `shouldBe` Nothing
      tsStatus finished `shouldBe` StatusFinished
      tsRunState finished `shouldBe` RunIdle 1
      tsConversation finished `shouldBe` [SystemMsg "sys", UserMsg "original task", AssistantMsg (Just "original answer") []]

  it "keeps a paused goal available for status and clear even when activation becomes restricted" $
    withSandbox $ \ws ->
      withInferenceFixture
        [ completion "work has started"
        , completion "{\"ok\":false,\"reason\":\"not finished\"}"
        ] $ \fx -> do
          withTui ws goalEnv (goalArgs fx) $ \tui -> do
            submit tui "/goal original condition"
            awaitText tui "Goal paused after 1 turns"
          writeWorkspaceFile ws ".hach/settings.json" "{\"disableAllHooks\":true}"
          withTui ws goalEnv (goalArgs fx ++ ["--continue"]) $ \tui -> do
            submit tui "/goal replacement condition"
            awaitText tui "/goal can't run while hooks are restricted"
            submit tui "/goal"
            awaitText tui "Goal active: original condition"
            submit tui "continue working"
            awaitText tui "Error: /goal can't run while hooks are restricted"
            submit tui "/goal clear"
            awaitText tui "Goal cleared: original condition"
          withTui ws goalEnv (goalArgs fx ++ ["--continue"]) $ \tui -> do
            submit tui "/goal"
            awaitText tui "No goal set. Usage: /goal <condition>"
          length <$> fixtureRequests fx `shouldReturn` 2

  it "replaces a goal during evaluation without losing the prior turn or showing its verdict" $
    withSandbox $ \ws ->
      withInferenceFixture
        [ completion "the-original-work"
        , Stall
        , completion "the-replacement-work"
        , completion "{\"ok\":false,\"impossible\":true,\"reason\":\"impossible-fixture-condition\"}"
        ] $ \fx -> do
          withTui ws goalEnv (goalArgs fx) $ \tui -> do
            submit tui "/goal original condition"
            awaitRequestCount fx 2 `shouldReturn` True
            submit tui "/goal replacement condition"
            awaitText tui "Goal set: replacement condition"
            awaitText tui "Goal could not be achieved"
            awaitText tui "Evaluator: impossible-fixture-condition"
            screenText tui >>= (`shouldNotSatisfy` ("Goal evaluator error" `isInfixOf`))
          [_, _, replacement, _] <- fixtureRequests fx
          contents replacement `shouldContain` ["the-original-work"]
          contents replacement `shouldSatisfy` any (T.isInfixOf "Stop hook is now active with condition: \"replacement condition\"")

  forM_ [ ([], "0/96k (0%)", "0/96,000 capacity (0%)")
        , (["--autocompact", "128k"], "0/128k (0%)", "0/128,000 capacity (0%)")
        ] $ \(args, header, capacity) ->
    it ("shows the resolved autocompact budget without model metadata: " ++ show args) $
      withSandbox $ \ws -> withInferenceFixture [] $ \fx -> do
        writeWorkspaceFile ws ".hach/settings.json" "{\"auto_compact_limit\":96000}"
        let provider = ["--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "tui-model"]
        withTui ws [] (provider ++ args) $ \tui -> do
          awaitText tui "ses:"
          screen <- screenText tui
          screen `shouldSatisfy` (("ctx: " ++ header) `isInfixOf`)
          submit tui "/cost"
          awaitText tui capacity

  it "reports the cost and cached tokens the endpoint returns, without estimating" $
    withSandbox $ \ws ->
      withInferenceFixture
        [ completionWith "fixture-priced-answer" (Just reportedUsage) ] $ \fx ->
        withTui ws []
          ["--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "tui-model"] $ \tui -> do
            submit tui "what does it cost"
            awaitText tui "fixture-priced-answer"
            submit tui "/cost"
            awaitText tui "Reported API Cost: $0.0123"
            screen <- screenText tui
            screen `shouldSatisfy` ("12 cached" `isInfixOf`)
            screen `shouldNotSatisfy` ("Estimated Cost" `isInfixOf`)
            screen `shouldNotSatisfy` ("not reported by the endpoint" `isInfixOf`)
            length <$> fixtureRequests fx `shouldReturn` 1
  it "restores cumulative Critic usage on resume and preserves an explicit cost reset (Issue #565)" $
    withSandbox $ \ws -> do
      let billed cost = Just (usage 20 5 (Just cost))
          initialTotals = "Session Cumulative: 75 tokens (60 prompt, 15 completion, 25 critic ($0.0200))"
      withInferenceFixture
        [ toolCallCompletion [toolCall "review" "critic" (object ["focus" .= ("Check the unit" :: Text)])] (billed 0.01)
        , completionWith "Critic advice" (billed 0.02)
        , completionWith "first-reviewed-answer" (billed 0.01)
        , completionWith "resumed-reviewed-answer" (billed 0.01)
        ] $ \fx -> do
          let args = ["--extended", "--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "tui-model"]
              resumedArgs = args ++ ["--continue", "--max-budget-usd", "0.02"]
          withTui ws [] args $ \tui -> do
            submit tui "check the calculation with the critic"
            awaitText tui "first-reviewed-answer"
            submit tui "/cost"
            awaitText tui initialTotals
            awaitText tui "Reported API Cost: $0.0400"
          withTui ws [] resumedArgs $ \tui -> do
            submit tui "/cost"
            awaitText tui initialTotals
            awaitText tui "Reported API Cost: $0.0400"
            length <$> fixtureRequests fx `shouldReturn` 3
            submit tui "continue the calculation"
            awaitText tui "resumed-reviewed-answer"
            submit tui "/cost"
            awaitText tui "Session Cumulative: 100 tokens (80 prompt, 20 completion, 25 critic ($0.0200))"
            awaitText tui "Reported API Cost: $0.0500"
            submit tui "/cost reset"
            awaitText tui "Session token usage reset to 0."
          withTui ws [] resumedArgs $ \tui -> do
            submit tui "/cost"
            awaitText tui "Session Cumulative: 0 tokens (0 prompt, 0 completion)"
            awaitText tui "API Cost: not reported by the endpoint"
          length <$> fixtureRequests fx `shouldReturn` 4
          dir <- sandboxSessionsDir ws
          [info] <- listSessions dir
          siCostUsd info `shouldSatisfy` (\amount -> abs (amount - 0.05) < 1e-9)

  it "carries reported usage between headless and interactive resumes (Issue #565)" $
    withSandbox $ \ws ->
      withInferenceFixture
        [ completionWith "headless-first-answer" (Just (usage 10 2 (Just 0.01)))
        , completionWith "interactive-answer" (Just (usage 20 4 (Just 0.02)))
        , completionWith "headless-follow-up" (Just (usage 30 6 (Just 0.03)))
        ] $ \fx -> do
          let args = ["--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "tui-model"]
          first <- runHach (hachRun ws (args ++ ["--print", "start headless"]))
          hrExit first `shouldBe` ExitSuccess
          withTui ws [] (args ++ ["--continue"]) $ \tui -> do
            submit tui "/cost"
            awaitText tui "Session Cumulative: 12 tokens (10 prompt, 2 completion)"
            awaitText tui "Reported API Cost: $0.0100"
            submit tui "continue interactively"
            awaitText tui "interactive-answer"
            submit tui "/cost"
            awaitText tui "Session Cumulative: 36 tokens (30 prompt, 6 completion)"
            awaitText tui "Reported API Cost: $0.0300"
          lastRun <- runHach (hachRun ws (args ++ ["--continue", "--print", "finish headless"]))
          hrExit lastRun `shouldBe` ExitSuccess
          withTui ws [] (args ++ ["--continue"]) $ \tui -> do
            submit tui "/cost"
            awaitText tui "Session Cumulative: 72 tokens (60 prompt, 12 completion)"
            awaitText tui "Reported API Cost: $0.0600"
          length <$> fixtureRequests fx `shouldReturn` 3
  it "reports cost as not reported when the endpoint returns no usage at all" $
    withSandbox $ \ws ->
      withInferenceFixture
        [ completion "fixture-unmetered-answer" ] $ \fx ->
        withTui ws []
          ["--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "tui-model"] $ \tui -> do
            submit tui "what does it cost"
            awaitText tui "fixture-unmetered-answer"
            submit tui "/cost"
            awaitText tui "not reported by the endpoint"
            screenText tui >>= (`shouldNotSatisfy` ("Estimated Cost" `isInfixOf`))
            length <$> fixtureRequests fx `shouldReturn` 1
  it "shows an inference failure without the key the endpoint echoed" $
    withSandbox $ \ws ->
      withInferenceFixture
        [ reply 401 "invalid key sk-tui-echoed-secret" ] $ \fx ->
        withTui ws [("OPENAI_API_KEY", "sk-tui-echoed-secret")]
          ["--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "tui-model"] $ \tui -> do
            submit tui "fail please"
            awaitText tui "HTTP 401"
            awaitText tui "invalid key [REDACTED]"
            screenText tui >>= (`shouldNotSatisfy` ("sk-tui-echoed-secret" `isInfixOf`))
            length <$> fixtureRequests fx `shouldReturn` 1
  it "keeps the saved session resumable after /clear and quit (Issue #440)" $
    withSandbox $ \ws ->
      withInferenceFixture
        [ completionWith "KIWI-ONE" (Just reportedUsage)
        , completionWith "KIWI-TWO" (Just reportedUsage)
        ] $ \fx -> do
          let args = ["--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "tui-model"]
              sessions = sandboxSessionsDir ws >>= listSessions
          withTui ws [] args $ \tui -> do
            submit tui "first turn"
            awaitText tui "KIWI-ONE"
          [initial] <- sessions
          siTurns initial `shouldBe` 1
          withTui ws [] (args ++ ["--continue"]) $ \tui -> do
            awaitText tui "KIWI-ONE"
            submit tui "/clear"
            threadDelay 200000
          dir <- sandboxSessionsDir ws
          Just (afterClearInfo, afterClearMsgs) <- loadSession dir (siId initial)
          siTurns afterClearInfo `shouldBe` 1
          afterClearMsgs `shouldContain` [AssistantMsg (Just "KIWI-ONE") []]
          withTui ws [] (args ++ ["--continue"]) $ \tui -> do
            awaitText tui "KIWI-ONE"
            submit tui "/clear"
            threadDelay 200000
            submit tui "second turn"
            awaitText tui "KIWI-TWO"
          allAfter <- sessions
          case allAfter of
            [newest, oldest] -> do
              siId oldest `shouldBe` siId initial
              siId newest `shouldNotBe` siId initial
              Just (preservedInfo, preservedMsgs) <- loadSession dir (siId initial)
              siTurns preservedInfo `shouldBe` 1
              preservedMsgs `shouldContain` [AssistantMsg (Just "KIWI-ONE") []]
              preservedMsgs `shouldNotContain` [AssistantMsg (Just "KIWI-TWO") []]
              Just (newestInfo, newestMsgs) <- loadSession dir (siId newest)
              siTurns newestInfo `shouldBe` 1
              newestMsgs `shouldContain` [AssistantMsg (Just "KIWI-TWO") []]
              newestMsgs `shouldNotContain` [AssistantMsg (Just "KIWI-ONE") []]
            other -> expectationFailure ("Expected 2 sessions after /clear + new turn, got " <> show (map siId other))

  it "keeps the saved session resumable after unfocused 'c' clear and quit (Issue #440)" $
    withSandbox $ \ws ->
      withInferenceFixture
        [ completionWith "MANGO-ONE" (Just reportedUsage)
        ] $ \fx -> do
          let args = ["--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "tui-model"]
              sessions = sandboxSessionsDir ws >>= listSessions
          withTui ws [] args $ \tui -> do
            submit tui "first turn"
            awaitText tui "MANGO-ONE"
          [initial] <- sessions
          siTurns initial `shouldBe` 1
          withTui ws [] (args ++ ["--continue"]) $ \tui -> do
            awaitText tui "MANGO-ONE"
            sendKeys tui "\t"
            threadDelay 100000
            sendKeys tui "c"
            threadDelay 200000
          dir <- sandboxSessionsDir ws
          Just (afterClearInfo, afterClearMsgs) <- loadSession dir (siId initial)
          siTurns afterClearInfo `shouldBe` 1
          afterClearMsgs `shouldContain` [AssistantMsg (Just "MANGO-ONE") []]

  it "persists completed TUI turns immediately so a killed TUI can be resumed with --continue (Issue #437)" $
    withSandbox $ \ws ->
      withInferenceFixture
        [ completionWith "MANGO" (Just reportedUsage)
        ] $ \fx -> do
          let args = ["--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "tui-model"]
              sessions = sandboxSessionsDir ws >>= listSessions
          withTuiEnding KillTui ws [] args $ \tui -> do
            submit tui "Reply with exactly the word MANGO."
            awaitText tui "MANGO"
            threadDelay 200000
          saved <- sessions
          case saved of
            [info] -> do
              siTurns info `shouldBe` 1
              dir <- sandboxSessionsDir ws
              Just (_, msgs) <- loadSession dir (siId info)
              msgs `shouldContain` [AssistantMsg (Just "MANGO") []]
            other -> expectationFailure ("Expected 1 saved session after killed TUI turn, got " <> show (map siId other))
          withTui ws [] (args ++ ["--continue"]) $ \tui ->
            awaitText tui "MANGO"
  where
    field path req = requestJson req >>= jsonAt path
    messages req = case field ["messages"] req of
      Just (Array xs) -> toList xs
      _ -> []
    content msg = case jsonAt ["content"] msg of
      Just (String text) -> Just text
      _ -> Nothing
    contents = mapMaybe content . messages
    lastUserPrompt req = case reverse (messages req) of
      msg : _ | jsonAt ["role"] msg == Just (String "user") -> content msg
      _ -> Nothing
    goalEnv = trustedGoalEnv "1"
    trustedGoalEnv cap = [("HACH_GOAL_TRUST", "{\"/\":true}"), ("CLAUDE_CODE_STOP_HOOK_BLOCK_CAP", cap)]
    goalArgs fx = ["--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "tui-model"]
    reportedUsage = object
      [ "prompt_tokens" .= (50 :: Int)
      , "completion_tokens" .= (7 :: Int)
      , "total_tokens" .= (57 :: Int)
      , "prompt_tokens_details" .= object ["cached_tokens" .= (12 :: Int)]
      , "cost" .= (0.0123 :: Double)
      ]

--------------------------------------------------------------------------------
-- Pseudo-terminal driver
--------------------------------------------------------------------------------

data Tui = Tui
  { tuiInput  :: !Handle
  , tuiOutput :: !(IORef BS.ByteString)
  }

-- | Run hach on a fresh pseudo-terminal (200x50, xterm-256color), feeding
-- its output into a buffer until the scope ends, then quit it (killing it if
-- it does not exit promptly).
withTui :: FilePath -> [(String, String)] -> [String] -> (Tui -> IO a) -> IO a
withTui = withTuiEnding QuitTui

data TuiEnding = QuitTui | AlreadyQuitTui | KillTui

withTuiEnding :: TuiEnding -> FilePath -> [(String, String)] -> [String] -> (Tui -> IO a) -> IO a
withTuiEnding ending ws extraEnv args action = do
  executable <- hachExecutable
  let terminalEnv = [("TERM", "xterm-256color") | lookup "TERM" extraEnv == Nothing] <> extraEnv
  environment <- sandboxEnvironment ws terminalEnv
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
        chunk <- try (BS.hGetSome masterH 65536) :: IO (Either SomeException BS.ByteString)
        case chunk of
          Right bytes | not (BS.null bytes) -> atomicModifyIORef' buffer (\b -> (b <> bytes, ())) >> pump
          _ -> pure ()
  bracket (createProcess command) (stop masterH) $ \(_, _, _, ph) ->
    withAsync pump $ \_ -> do
      let tui = Tui masterH buffer
      awaitText tui "tui-model"
      result <- action tui
      case ending of
        QuitTui -> do
          sendKeys tui "\DC1"  -- Ctrl+Q
          waitForQuit ph
        AlreadyQuitTui -> waitForQuit ph
        KillTui -> do
          Just pid <- getPid ph
          signalProcess sigKILL pid
          timeout 10000000 (awaitExit ph) `shouldReturn` Just (ExitFailure (negate (fromIntegral sigKILL)))
      pure result
  where
    waitForQuit ph = do
      exited <- timeout 10000000 (awaitExit ph)
      unless (isJust exited) (expectationFailure "hach did not exit after Ctrl+Q")
    stop masterH (_, _, _, ph) = do
      terminateProcess ph
      void (try (hClose masterH) :: IO (Either SomeException ()))
      void (timeout 5000000 (awaitExit ph))
    -- A blocking waitpid stops the PTY reader on the non-threaded test RTS.
    awaitExit ph = getProcessExitCode ph >>= maybe (threadDelay 20000 >> awaitExit ph) pure

sendKeys :: Tui -> BS.ByteString -> IO ()
sendKeys tui keys = BS.hPut (tuiInput tui) keys >> hFlush (tuiInput tui)

-- | Type a line into the prompt and press Enter.
submit :: Tui -> Text -> IO ()
submit tui line = do
  sendKeys tui (BC.pack (T.unpack line))
  sendKeys tui "\r"

-- | Everything rendered so far, with escape sequences removed.
screenText :: Tui -> IO String
screenText tui = stripEscapes . BC.unpack <$> readIORef (tuiOutput tui)

-- | Wait (bounded) until the rendered output contains the text.
awaitText :: Tui -> String -> IO ()
awaitText tui needle = awaitScreen tui (show needle) (needle `isInfixOf`)

awaitScreen :: Tui -> String -> (String -> Bool) -> IO ()
awaitScreen tui expected matches = do
  found <- timeout 30000000 loop
  unless (isJust found) $ do
    screen <- screenText tui
    expectationFailure ("TUI never showed " <> expected <> "; last output:\n" <> lastChars screen)
  where
    loop = do
      screen <- screenText tui
      unless (matches screen) (threadDelay 20000 >> loop)
    lastChars s = drop (length s - 3000) s

awaitOutput :: Tui -> BS.ByteString -> IO ()
awaitOutput tui bytes = do
  found <- timeout 5000000 loop
  found `shouldBe` Just ()
  where
    loop = do
      rendered <- readIORef (tuiOutput tui)
      unless (bytes `BS.isInfixOf` rendered) (threadDelay 20000 >> loop)

-- | Drop CSI, OSC, and two-byte escape sequences.
stripEscapes :: String -> String
stripEscapes = go
  where
    go ('\ESC' : '[' : rest) = go (drop 1 (dropWhile (not . isFinal) rest))
    go ('\ESC' : ']' : rest) = go (drop 1 (dropWhile (/= '\BEL') rest))
    go ('\ESC' : _ : rest) = go rest
    go (c : rest) = c : go rest
    go [] = []
    isFinal c = c >= '@' && c <= '~'
