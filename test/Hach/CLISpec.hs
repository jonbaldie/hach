module Hach.CLISpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, try)
import Hach.CLI
import Hach.GoalCommand
import Hach.Inference (InferenceInterface(..), providerCapabilities)
import Hach.Settings (Settings(..), defaultSettings)
import Hach.ExecutableFixture (hachExecutable)
import Hach.InferenceFixture (FixtureReply, fixtureBaseUrl, fixtureRequests, replyJson, withInferenceFixture, withSandbox)
import Hach.Core
import Hach.Types
import Control.Monad (forM_, when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Data.Map.Strict as Map
import Data.Aeson (object, (.=))
import Data.Either (isLeft, isRight)
import Data.List (intercalate, isPrefixOf, isSuffixOf)
import System.Directory
  ( createDirectoryIfMissing
  , canonicalizePath
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  )
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>), takeDirectory)
import System.IO (hClose, hGetLine)
import System.Posix.Signals (sigINT, sigTERM, signalProcess)
import System.Process
  ( CreateProcess (..)
  , ProcessHandle
  , StdStream (..)
  , callProcess
  , createProcess
  , getPid
  , getProcessExitCode
  , proc
  , readCreateProcessWithExitCode
  , terminateProcess
  )
import System.Timeout (timeout)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Test.Hspec
import Test.QuickCheck (choose, elements, forAll)

spec :: Spec
spec = do
  cliModuleSpec
  headlessCliSpec

headlessCliSpec :: Spec
headlessCliSpec = describe "headless CLI prompt acquisition" $ do
  it "turns closed stdin into the intentional empty-prompt exit" $ do
    executable <- hachExecutable
    withTemporaryWorkspace $ \workspace -> do
      testEnvironment <- isolatedEnvironment workspace
      let command =
            (proc executable ["--no-tui", "--model", "test-model"])
              { cwd = Just workspace
              , env = Just testEnvironment
              }
      (exitCode, stdoutText, stderrText) <- readCreateProcessWithExitCode command ""

      exitCode `shouldBe` ExitFailure 1
      stdoutText `shouldContain` "Empty task prompt provided. Exiting."
      stderrText `shouldNotContain` "Uncaught exception"
      stderrText `shouldNotContain` "hGetLine: end of file"
      stderrText `shouldNotContain` "HasCallStack backtrace"
      listDirectory workspace `shouldReturn` []

  it "creates and enters a requested worktree before headless startup" $ do
    executable <- hachExecutable
    withTemporaryGitWorkspace $ \workspace -> do
      let worktree = workspace </> ".agents" </> "worktrees" </> "feat-test"
          runCli worktreeArgs = do
            testEnvironment <- isolatedEnvironment workspace
            let command =
                  (proc executable worktreeArgs)
                    { cwd = Just workspace
                    , env = Just testEnvironment
                    }
            readCreateProcessWithExitCode command ""

      (firstExit, firstOutput, firstError) <- runCli ["--no-tui", "--worktree", "feat-test"]
      firstExit `shouldBe` ExitFailure 1
      firstError `shouldBe` ""
      firstOutput `shouldContain` ("Workspace: " <> worktree)
      doesDirectoryExist worktree `shouldReturn` True

      (secondExit, secondOutput, secondError) <- runCli ["--no-tui", "-w", "feat-test"]
      secondExit `shouldBe` ExitFailure 1
      secondError `shouldBe` ""
      secondOutput `shouldContain` ("Workspace: " <> worktree)

  it "attaches to an existing branch when requested via -w before startup" $ do
    executable <- hachExecutable
    withTemporaryGitWorkspace $ \workspace -> do
      let worktree = workspace </> ".agents" </> "worktrees" </> "feat-existing"
          runCli worktreeArgs = do
            testEnvironment <- isolatedEnvironment workspace
            let command =
                  (proc executable worktreeArgs)
                    { cwd = Just workspace
                    , env = Just testEnvironment
                    }
            readCreateProcessWithExitCode command ""

      callProcess "git" ["-C", workspace, "branch", "feat-existing"]
      (exitCode, output, err) <- runCli ["--no-tui", "-w", "feat-existing"]
      exitCode `shouldBe` ExitFailure 1
      err `shouldBe` ""
      output `shouldContain` ("Workspace: " <> worktree)
      doesDirectoryExist worktree `shouldReturn` True

  it "reports invalid worktree names before loading configuration" $ do
    executable <- hachExecutable
    withTemporaryWorkspace $ \workspace -> do
      environment <- hachEnvironment
      let command =
            (proc executable ["--no-tui", "--worktree", "../escape"])
              { cwd = Just workspace
              , env = Just environment
              }
      (exitCode, stdoutText, stderrText) <- readCreateProcessWithExitCode command ""

      exitCode `shouldBe` ExitFailure 1
      stdoutText `shouldContain` "Worktree error: Invalid worktree name:"
      stderrText `shouldBe` ""

  it "reports Git-invalid dot-pattern worktree names before creating a worktree" $ do
    executable <- hachExecutable
    forM_ [".", ".hidden", "feat.", "feat.lock"] $ \name ->
      withTemporaryGitWorkspace $ \workspace -> do
        environment <- hachEnvironment
        let command =
              (proc executable ["--no-tui", "--worktree", name])
                { cwd = Just workspace
                , env = Just environment
                }
        (exitCode, stdoutText, stderrText) <- readCreateProcessWithExitCode command ""

        exitCode `shouldBe` ExitFailure 1
        stdoutText `shouldBe`
          "Worktree error: Invalid worktree name: must be alphanumeric and cannot contain path separators, leading dashes, or invalid git ref patterns.\n"
        stderrText `shouldBe` ""

  it "reports when a requested worktree is outside a Git repository" $ do
    executable <- hachExecutable
    withTemporaryWorkspace $ \workspace -> do
      environment <- hachEnvironment
      let command =
            (proc executable ["--no-tui", "--worktree", "feat-outside"])
              { cwd = Just workspace
              , env = Just environment
              }
      (exitCode, stdoutText, stderrText) <- readCreateProcessWithExitCode command ""

      exitCode `shouldBe` ExitFailure 1
      stdoutText `shouldContain` "Worktree error: Failed to create worktree:"
      stderrText `shouldBe` ""

  describe "worktree startup failure (Issue #266)" $ do
    let runWorktreeFailure executable workspace args = do
          environment <- isolatedEnvironment workspace
          let command =
                (proc executable args)
                  { cwd = Just workspace
                  , env = Just environment
                  }
          readCreateProcessWithExitCode command ""
        jsonArgs = ["--print", "--output-format", "json"]
        expectedError =
          "Worktree error: Invalid worktree name: must be alphanumeric and cannot contain path separators, leading dashes, or invalid git ref patterns."
        expectJsonWorktreeError (exitCode, stdoutText, stderrText) = do
          exitCode `shouldBe` ExitFailure 1
          stderrText `shouldBe` ""
          case Aeson.decode (LBS.pack stdoutText) :: Maybe Aeson.Value of
            Just (Aeson.Object obj) ->
              KM.lookup "error" obj `shouldBe` Just (Aeson.String expectedError)
            _ -> expectationFailure ("expected JSON Object with error, got: " <> stdoutText)

    it "emits a JSON error for invalid worktree names under --print --output-format json" $ do
      executable <- hachExecutable
      forM_ ["../escape", "feature/branch"] $ \name ->
        withTemporaryWorkspace $ \workspace ->
          runWorktreeFailure executable workspace
            (jsonArgs <> ["--worktree", name, "hello"])
            >>= expectJsonWorktreeError

    it "keeps plain-text errors under --print text output and --no-tui" $ do
      executable <- hachExecutable
      forM_ [["--print"], ["--no-tui"]] $ \modeArgs ->
        withTemporaryWorkspace $ \workspace -> do
          (exitCode, stdoutText, stderrText) <-
            runWorktreeFailure executable workspace
              (modeArgs <> ["--worktree", "../escape", "hello"])
          exitCode `shouldBe` ExitFailure 1
          stdoutText `shouldBe` T.unpack expectedError <> "\n"
          stderrText `shouldBe` ""

  it "runs --exec in the requested worktree" $ do
    executable <- hachExecutable
    withTemporaryGitWorkspace $ \workspace -> do
      environment <- hachEnvironment
      let worktree = workspace </> ".agents" </> "worktrees" </> "feat-exec"
          command =
            (proc executable ["--worktree", "feat-exec", "--exec", "pwd"])
              { cwd = Just workspace
              , env = Just environment
              }
      (exitCode, stdoutText, stderrText) <- readCreateProcessWithExitCode command ""

      exitCode `shouldBe` ExitSuccess
      stdoutText `shouldBe` worktree <> "\n"
      stderrText `shouldBe` ""

  describe "--exec-timeout end to end (Issue #316)" $ do
    let runExec workspace args = do
          executable <- hachExecutable
          environment <- hachEnvironment
          readCreateProcessWithExitCode
            (proc executable args) { cwd = Just workspace, env = Just environment }
            ""

    it "completes a command that finishes within an explicit timeout" $
      withTemporaryWorkspace $ \workspace -> do
        (exitCode, stdoutText, stderrText) <-
          runExec workspace ["--exec-timeout", "5", "--exec", "sleep 2; echo done; echo warn >&2"]
        exitCode `shouldBe` ExitSuccess
        stdoutText `shouldBe` "done\n"
        stderrText `shouldBe` "warn\n"

    it "stops a longer command with a visible error, non-zero exit and no survivors" $
      withTemporaryWorkspace $ \workspace -> do
        (exitCode, stdoutText, stderrText) <-
          runExec workspace
            [ "--exec-timeout=1", "--exec"
            , "echo $$ > shell.pid; sleep 30 & echo $! > child.pid; wait; echo finished"
            ]
        exitCode `shouldBe` ExitFailure 1
        stdoutText `shouldBe` ""
        stderrText `shouldContain` "Command timed out after 1 seconds"
        stderrText `shouldSatisfy` ("\n" `isSuffixOf`)
        let alive pidFile = do
              pid <- T.unpack . T.strip <$> TIO.readFile (workspace </> pidFile)
              (code, _, _) <- readCreateProcessWithExitCode (proc "kill" ["-0", pid]) ""
              pure (code == ExitSuccess)
        alive "shell.pid" `shouldReturn` False
        alive "child.pid" `shouldReturn` False

    it "keeps the exit status of a command that finishes in time" $
      withTemporaryWorkspace $ \workspace -> do
        (exitCode, _, _) <- runExec workspace ["--exec-timeout", "5", "--exec", "exit 7"]
        exitCode `shouldBe` ExitFailure 7

    it "preserves whole stdout and stderr above the tool capture limit on non-zero exit (issue #521)" $
      withTemporaryWorkspace $ \workspace -> do
        let bigOut = T.unlines [ "cli-out-" <> T.pack (show i) <> " 0123456789abcdefghijklmnopqrstuvwxyz0123456789" | i <- [1 .. 11000 :: Int] ]
            bigErr = T.unlines [ "cli-err-" <> T.pack (show i) <> " abcdefghijklmnopqrstuvwxyz" | i <- [1 .. 1000 :: Int] ]
        TIO.writeFile (workspace </> "big-out.txt") bigOut
        TIO.writeFile (workspace </> "big-err.txt") bigErr
        (exitCode, stdoutText, stderrText) <-
          runExec workspace ["--exec-timeout", "10", "--exec", "cat big-out.txt; cat big-err.txt >&2; exit 5"]
        exitCode `shouldBe` ExitFailure 5
        T.pack stdoutText `shouldBe` bigOut
        T.pack stderrText `shouldBe` bigErr

    it "streams stdout before the child exits instead of buffering until EOF (issue #521)" $
      withTemporaryWorkspace $ \workspace -> do
        executable <- hachExecutable
        environment <- hachEnvironment
        let gate = workspace </> "go.flag"
            command =
              (proc executable
                [ "--exec-timeout", "10", "--exec"
                , "printf 'chunk-1\\n'; while [ ! -f go.flag ]; do sleep 0.05; done; printf 'chunk-2\\n'"
                ])
                { cwd = Just workspace
                , env = Just environment
                , std_in = NoStream
                , std_out = CreatePipe
                , std_err = CreatePipe
                }
            cleanup (_, mOut, mErr, ph) = do
              mapM_ hClose mOut
              mapM_ hClose mErr
              terminateProcess ph
        bracket (createProcess command) cleanup $ \(_, mOut, mErr, ph) -> case (mOut, mErr) of
          (Just hOut, Just _) -> do
            mFirst <- timeout 2000000 (hGetLine hOut)
            mFirst `shouldBe` Just "chunk-1"
            TIO.writeFile gate "ok"
            mSecond <- timeout 5000000 (hGetLine hOut)
            mSecond `shouldBe` Just "chunk-2"
            let awaitExit = getProcessExitCode ph >>= maybe (threadDelay 20000 >> awaitExit) pure
            mExit <- timeout 5000000 awaitExit
            mExit `shouldBe` Just ExitSuccess
          _ -> expectationFailure "Expected stdout and stderr pipes"

    it "rejects an invalid timeout without running the command" $
      withTemporaryWorkspace $ \workspace -> do
        (exitCode, stdoutText, _) <-
          runExec workspace ["--exec-timeout", "0", "--exec", "touch ran"]
        exitCode `shouldBe` ExitFailure 1
        stdoutText `shouldContain` "--exec-timeout requires a whole number of seconds"
        doesFileExist (workspace </> "ran") `shouldReturn` False

  describe "--exec signal cleanup (Issue #325)" $ do
    let alive workspace pidFile = do
          pid <- T.unpack . T.strip <$> TIO.readFile (workspace </> pidFile)
          (code, _, _) <- readCreateProcessWithExitCode (proc "kill" ["-0", pid]) ""
          pure (code == ExitSuccess)
        killLeftover workspace pidFile = do
          exists <- doesFileExist (workspace </> pidFile)
          when exists $ do
            pid <- T.unpack . T.strip <$> TIO.readFile (workspace </> pidFile)
            _ <- try (readCreateProcessWithExitCode (proc "kill" ["-9", pid]) "")
              :: IO (Either SomeException (ExitCode, String, String))
            pure ()
        pidReady workspace pidFile = do
          exists <- doesFileExist (workspace </> pidFile)
          if not exists
            then pure False
            else do
              contents <- T.strip <$> TIO.readFile (workspace </> pidFile)
              pure (not (T.null contents)
                    && all (\c -> '0' <= c && c <= '9') (T.unpack contents))
        awaitPidFiles workspace remaining
          | remaining <= (0 :: Int) = expectationFailure "shell.pid/child.pid were not created"
          | otherwise = do
              shellReady <- pidReady workspace "shell.pid"
              childReady <- pidReady workspace "child.pid"
              if shellReady && childReady
                then pure ()
                else threadDelay 50000 >> awaitPidFiles workspace (remaining - 50000)
        awaitExit :: ProcessHandle -> IO ExitCode
        awaitExit ph = getProcessExitCode ph >>= maybe (threadDelay 20000 >> awaitExit ph) pure
        runSignalled workspace sig = do
          executable <- hachExecutable
          environment <- hachEnvironment
          let command =
                (proc executable
                  [ "--exec-timeout", "100", "--exec"
                  , "echo $$ > shell.pid; sleep 30 & echo $! > child.pid; wait"
                  ])
                  { cwd = Just workspace
                  , env = Just environment
                  , std_in = NoStream
                  , std_out = CreatePipe
                  , std_err = CreatePipe
                  }
              cleanup (_, _, _, ph) = do
                killLeftover workspace "shell.pid"
                killLeftover workspace "child.pid"
                terminateProcess ph
                _ <- timeout 5000000 (awaitExit ph)
                pure ()
          bracket (createProcess command) cleanup $ \(_, _, _, ph) -> do
            awaitPidFiles workspace 5000000
            Just hachPid <- getPid ph
            signalProcess sig hachPid
            mExit <- timeout 10000000 (awaitExit ph)
            case mExit of
              Nothing -> expectationFailure "hach did not exit after the signal"
              Just exitCode -> do
                exitCode `shouldBe` ExitFailure (negate (fromIntegral sig))
                alive workspace "shell.pid" `shouldReturn` False
                alive workspace "child.pid" `shouldReturn` False

    it "kills the --exec process group when hach receives SIGTERM" $
      withTemporaryWorkspace $ \workspace -> runSignalled workspace sigTERM

    it "still kills the --exec process group when hach receives SIGINT" $
      withTemporaryWorkspace $ \workspace -> runSignalled workspace sigINT

  it "rejects worktree case collisions on CLI startup" $ do
    executable <- hachExecutable
    withTemporaryGitWorkspace $ \workspace -> do
      environment <- hachEnvironment
      let cmd1 =
            (proc executable ["--worktree", "CaseName", "--exec", "git branch --show-current"])
              { cwd = Just workspace
              , env = Just environment
              }
      (exitCode1, stdoutText1, stderrText1) <- readCreateProcessWithExitCode cmd1 ""
      exitCode1 `shouldBe` ExitSuccess
      stdoutText1 `shouldContain` "CaseName"
      stderrText1 `shouldBe` ""

      let cmd2 =
            (proc executable ["--worktree", "casename", "--exec", "git branch --show-current"])
              { cwd = Just workspace
              , env = Just environment
              }
      (exitCode2, stdoutText2, _stderrText2) <- readCreateProcessWithExitCode cmd2 ""
      exitCode2 `shouldBe` ExitFailure 1
      stdoutText2 `shouldContain` "Worktree error: Worktree case collision:"

  it "leaves the primary repository git status clean after -w (issue #156)" $ do
    executable <- hachExecutable
    withTemporaryGitWorkspace $ \workspace -> do
      environment <- hachEnvironment
      let worktree = workspace </> ".agents" </> "worktrees" </> "feat-clean"
          command =
            (proc executable ["--worktree", "feat-clean", "--exec", "true"])
              { cwd = Just workspace
              , env = Just environment
              }
      (exitCode, _stdoutText, stderrText) <- readCreateProcessWithExitCode command ""
      exitCode `shouldBe` ExitSuccess
      stderrText `shouldBe` ""
      doesDirectoryExist worktree `shouldReturn` True
      (statusCode, statusOut, _) <-
        readCreateProcessWithExitCode (proc "git" ["-C", workspace, "status", "--porcelain"]) ""
      statusCode `shouldBe` ExitSuccess
      statusOut `shouldBe` ""
      (addCode, _, addErr) <-
        readCreateProcessWithExitCode (proc "git" ["-C", workspace, "add", "-A"]) ""
      addCode `shouldBe` ExitSuccess
      addErr `shouldNotContain` "embedded git repository"

  describe "--print stdout contract (Issue #116)" $ do
    -- A rejected key makes the agent fail on its first request, which drives
    -- agent events through the real renderer without a live model.
    let runPrint executable workspace args = withRejectingEndpoint workspace 1 $ \testEnvironment endpointArgs -> do
          let command =
                (proc executable (endpointArgs <> args <> ["--model", "test-model", "What is 2+2?"]))
                  { cwd = Just workspace
                  , env = Just testEnvironment
                  }
          readCreateProcessWithExitCode command ""

    it "prints only the JSON result with --output-format json" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        (exitCode, stdoutText, stderrText) <-
          runPrint executable workspace ["-p", "--output-format", "json"]

        exitCode `shouldBe` ExitFailure 1
        (Aeson.eitherDecode (LBS.pack stdoutText) :: Either String Aeson.Value)
          `shouldSatisfy` isRight
        stderrText `shouldContain` "[Agent Error]"

    it "prints only the formatted result in text mode" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        (exitCode, stdoutText, _) <- runPrint executable workspace ["--print"]

        exitCode `shouldBe` ExitFailure 1
        stdoutText `shouldNotContain` "[Agent Error]"
        stdoutText `shouldNotContain` "Final Answer"
        stdoutText `shouldSatisfy` (not . isPrefixOf "\n")

    it "returns a failure status for a failed --no-tui agent" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> withRejectingEndpoint workspace 1 $ \testEnvironment endpointArgs -> do
        let command =
              (proc executable (endpointArgs <> ["--no-tui", "--model", "test-model", "Answer in one sentence."]))
                { cwd = Just workspace
                , env = Just testEnvironment
                }
        (exitCode, stdoutText, stderrText) <-
          readCreateProcessWithExitCode command ""

        exitCode `shouldBe` ExitFailure 1
        stdoutText `shouldContain` "Agent failed with error:"
        stderrText `shouldBe` ""

    it "returns a failure status for a failed headless goal loop" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> withRejectingEndpoint workspace 1 $ \testEnvironment endpointArgs -> do
        let command =
              (proc executable $ endpointArgs <>
                [ "--print"
                , "--output-format"
                , "json"
                , "--max-turns"
                , "1"
                , "--model"
                , "test-model"
                , "/goal answer in one sentence"
                ])
                { cwd = Just workspace
                , env = Just testEnvironment
                }
        (exitCode, stdoutText, stderrText) <-
          readCreateProcessWithExitCode command ""

        exitCode `shouldBe` ExitFailure 1
        (Aeson.eitherDecode (LBS.pack stdoutText) :: Either String Aeson.Value)
          `shouldSatisfy` isRight
        stderrText `shouldContain` "Goal cleared after an unrecoverable error (authentication)"

    it "returns a failure status and does not print Task completed for an unmet headless goal (Issue #223)" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> withRejectingEndpoint workspace 1 $ \testEnvironment endpointArgs -> do
        let command =
              (proc executable $ endpointArgs <>
                [ "--no-tui"
                , "--max-turns"
                , "1"
                , "--model"
                , "test-model"
                , "/goal answer in one sentence"
                ])
                { cwd = Just workspace
                , env = Just testEnvironment
                }
        (exitCode, stdoutText, _) <- readCreateProcessWithExitCode command ""

        exitCode `shouldBe` ExitFailure 1
        stdoutText `shouldNotContain` "Task completed."

  describe "headless /goal commands" $ do
    let runInvalidGoal executable workspace args prompt = do
          testEnvironment <- isolatedEnvironment workspace
          let command =
                (proc executable (args <> [prompt]))
                  { cwd = Just workspace
                  , env = Just testEnvironment
                  }
          readCreateProcessWithExitCode command ""

    it "shows status for headless bare /goal" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        (exitCode, stdoutText, _) <- runInvalidGoal executable workspace ["--no-tui"] "/goal"
        exitCode `shouldBe` ExitSuccess
        stdoutText `shouldContain` "No goal set. Usage: /goal <condition>"

    it "allows headless /goal clear when no goal is set" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        (exitCode, stdoutText, _) <- runInvalidGoal executable workspace ["--no-tui"] "/goal clear"
        exitCode `shouldBe` ExitSuccess
        stdoutText `shouldContain` "No goal set"

    it "exits non-zero for headless oversized /goal" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        let oversized = "/goal " <> replicate 4001 'x'
        (exitCode, stdoutText, _) <- runInvalidGoal executable workspace ["--no-tui"] oversized
        exitCode `shouldBe` ExitFailure 1
        stdoutText `shouldContain` "Goal condition is limited to 4000 characters (got 4001)"

    it "emits JSON status for bare /goal under --print --output-format json" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        (exitCode, stdoutText, _) <-
          runInvalidGoal executable workspace ["--print", "--output-format", "json"] "/goal"
        exitCode `shouldBe` ExitSuccess
        let mVal = Aeson.decode (LBS.pack stdoutText) :: Maybe Aeson.Value
        case mVal of
          Just (Aeson.Object obj) ->
            KM.lookup "answer" obj `shouldBe`
              Just (Aeson.String "No goal set. Usage: /goal <condition>")
          _ -> expectationFailure ("expected JSON Object with error, got: " <> stdoutText)

    it "emits JSON confirmation for /goal clear under --print --output-format json" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        (exitCode, stdoutText, _) <-
          runInvalidGoal executable workspace ["--print", "--output-format", "json"] "/goal clear"
        exitCode `shouldBe` ExitSuccess
        let mVal = Aeson.decode (LBS.pack stdoutText) :: Maybe Aeson.Value
        case mVal of
          Just (Aeson.Object obj) ->
            KM.lookup "answer" obj `shouldBe` Just (Aeson.String "No goal set")
          _ -> expectationFailure ("expected JSON Object with error, got: " <> stdoutText)

    it "emits valid JSON error and exits non-zero for oversized /goal under --print --output-format json" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        let oversized = "/goal " <> replicate 4001 'x'
        (exitCode, stdoutText, _) <-
          runInvalidGoal executable workspace ["--print", "--output-format", "json"] oversized
        exitCode `shouldBe` ExitFailure 1
        let mVal = Aeson.decode (LBS.pack stdoutText) :: Maybe Aeson.Value
        case mVal of
          Just (Aeson.Object obj) ->
            KM.lookup "error" obj `shouldBe`
              Just (Aeson.String "Goal condition is limited to 4000 characters (got 4001)")
          _ -> expectationFailure ("expected JSON Object with error, got: " <> stdoutText)

  describe "empty headless task prompt (Issue #258)" $ do
    let runEmptyPrompt executable workspace args stdinText = do
          testEnvironment <- isolatedEnvironment workspace
          let command =
                (proc executable (["--model", "test-model"] <> args))
                  { cwd = Just workspace
                  , env = Just testEnvironment
                  }
          readCreateProcessWithExitCode command stdinText
        expectJsonEmptyPromptError (exitCode, stdoutText, _) = do
          exitCode `shouldBe` ExitFailure 1
          case Aeson.decode (LBS.pack stdoutText) :: Maybe Aeson.Value of
            Just (Aeson.Object obj) ->
              KM.lookup "error" obj `shouldBe`
                Just (Aeson.String "Empty task prompt provided. Exiting.")
            _ -> expectationFailure ("expected JSON Object with error, got: " <> stdoutText)

    it "emits a JSON error for closed stdin under --print --output-format json" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace ->
        runEmptyPrompt executable workspace ["--print", "--output-format", "json"] ""
          >>= expectJsonEmptyPromptError

    it "emits a JSON error for an empty prompt argument under --print --output-format json" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace ->
        runEmptyPrompt executable workspace ["--print", "--output-format", "json", ""] ""
          >>= expectJsonEmptyPromptError

    it "emits a JSON error for a blank piped prompt under --print --output-format json" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace ->
        runEmptyPrompt executable workspace ["--print", "--output-format", "json"] "\n"
          >>= expectJsonEmptyPromptError

    it "keeps the plain-text message under --no-tui" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        (exitCode, stdoutText, _) <- runEmptyPrompt executable workspace ["--no-tui"] ""
        exitCode `shouldBe` ExitFailure 1
        stdoutText `shouldContain` "Empty task prompt provided. Exiting."

  describe "session load failure (Issue #259)" $ do
    let runSessionLoad executable workspace args = do
          testEnvironment <- isolatedEnvironment workspace
          let command =
                (proc executable (["--model", "test-model"] <> args <> ["hello"]))
                  { cwd = Just workspace
                  , env = Just testEnvironment
                  }
          readCreateProcessWithExitCode command ""
        expectJsonSessionError expected (exitCode, stdoutText, _) = do
          exitCode `shouldBe` ExitFailure 1
          case Aeson.decode (LBS.pack stdoutText) :: Maybe Aeson.Value of
            Just (Aeson.Object obj) ->
              KM.lookup "error" obj `shouldBe` Just (Aeson.String expected)
            _ -> expectationFailure ("expected JSON Object with error, got: " <> stdoutText)

    it "emits a JSON error for an unknown --session-id under --print --output-format json" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace ->
        runSessionLoad executable workspace ["--print", "--output-format", "json", "--session-id", "bad-id"]
          >>= expectJsonSessionError "No stored session found for session ID: bad-id"

    it "emits a JSON error for --continue without a stored session under --print --output-format json" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace ->
        runSessionLoad executable workspace ["--print", "--output-format", "json", "--continue"]
          >>= expectJsonSessionError "No stored session found in workspace."

    it "emits a JSON error for --resume without a stored session under --print --output-format json" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace ->
        runSessionLoad executable workspace ["--print", "--output-format", "json", "--resume"]
          >>= expectJsonSessionError "No stored session found in workspace."

    it "keeps the plain-text message under --no-tui" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        (exitCode, stdoutText, _) <- runSessionLoad executable workspace ["--no-tui", "--session-id", "bad-id"]
        exitCode `shouldBe` ExitFailure 1
        stdoutText `shouldContain` "No stored session found for session ID: bad-id"

  describe "configuration failure (Issue #265)" $ do
    let runConfig executable workspace adjustEnv args = do
          testEnvironment <- adjustEnv <$> isolatedEnvironment workspace
          let command =
                (proc executable (args <> ["hello"]))
                  { cwd = Just workspace
                  , env = Just testEnvironment
                  }
          readCreateProcessWithExitCode command ""
        jsonArgs = ["--print", "--output-format", "json"]
        withoutKey = filter ((/= "OPENROUTER_API_KEY") . fst)
        writeProjectSettings workspace content = do
          createDirectoryIfMissing True (workspace </> ".hach")
          writeFile (workspace </> ".hach" </> "settings.json") content
        expectJsonConfigError fragment (exitCode, stdoutText, _) = do
          exitCode `shouldBe` ExitFailure 1
          case Aeson.decode (LBS.pack stdoutText) :: Maybe Aeson.Value of
            Just (Aeson.Object obj) -> case KM.lookup "error" obj of
              Just (Aeson.String err) -> do
                T.unpack err `shouldStartWith` "Configuration error: "
                T.unpack err `shouldContain` fragment
              other -> expectationFailure ("expected string error, got: " <> show other)
            _ -> expectationFailure ("expected JSON Object with error, got: " <> stdoutText)

    it "emits a JSON error for an unknown provider under --print --output-format json" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace ->
        runConfig executable workspace id (jsonArgs <> ["--provider", "invalid-provider"])
          >>= expectJsonConfigError "unknown provider \"invalid-provider\""

    it "emits a JSON error for a missing API key under --print --output-format json" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace ->
        runConfig executable workspace withoutKey jsonArgs
          >>= expectJsonConfigError "OPENROUTER_API_KEY is missing"

    it "emits a JSON error for a /chat/completions base URL under --print --output-format json" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace ->
        runConfig executable workspace id
          (jsonArgs <> [ "--provider", "openai-compatible", "-m", "test-model"
                       , "--base-url", "http://localhost:8080/v1/chat/completions" ])
          >>= expectJsonConfigError "Invalid base URL"

    it "emits a JSON error for a malformed settings.json under --print --output-format json" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        writeProjectSettings workspace "{ invalid json }"
        runConfig executable workspace id jsonArgs
          >>= expectJsonConfigError "could not be loaded"

    it "emits a JSON error for an unsupported effort_level under --print --output-format json" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        writeProjectSettings workspace "{\"effort_level\": \"ultra\"}"
        runConfig executable workspace id jsonArgs
          >>= expectJsonConfigError "Unsupported effort_level: ultra"

    it "keeps the plain-text message under --print text output and --no-tui" $ do
      executable <- hachExecutable
      forM_ [["--print"], ["--no-tui"]] $ \modeArgs ->
        withTemporaryWorkspace $ \workspace -> do
          (exitCode, stdoutText, _) <- runConfig executable workspace withoutKey modeArgs
          exitCode `shouldBe` ExitFailure 1
          stdoutText `shouldStartWith` "Configuration error: OPENROUTER_API_KEY is missing"
          stdoutText `shouldContain` "Run hach --help for the inference configuration options."

  describe "--init (Issue #118)" $ do
    let initEnvironment = do
          environment <- getEnvironment
          pure (limitHachRts (filter ((/= "OPENROUTER_API_KEY") . fst) environment))
        runInit executable workspace args = do
          environment <- initEnvironment
          let command =
                (proc executable args)
                  { cwd = Just workspace
                  , env = Just environment
                  }
          readCreateProcessWithExitCode command ""

    it "creates CLAUDE.md and exits cleanly without credentials" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        (exitCode, stdoutText, stderrText) <-
          runInit executable workspace ["--init", "--no-tui"]

        exitCode `shouldBe` ExitSuccess
        stderrText `shouldBe` ""
        stdoutText `shouldContain` "CLAUDE.md"
        doesFileExist (workspace </> "CLAUDE.md") `shouldReturn` True
        TIO.readFile (workspace </> "CLAUDE.md") >>= \content ->
          T.strip content `shouldNotBe` ""

    it "creates CLAUDE.md without --no-tui" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        (exitCode, _stdoutText, stderrText) <-
          runInit executable workspace ["--init"]

        exitCode `shouldBe` ExitSuccess
        stderrText `shouldBe` ""
        doesFileExist (workspace </> "CLAUDE.md") `shouldReturn` True

    it "leaves an existing CLAUDE.md untouched" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        let existing = "# Keep this file\n"
        writeFile (workspace </> "CLAUDE.md") existing
        (exitCode, stdoutText, stderrText) <-
          runInit executable workspace ["--init", "--no-tui"]

        exitCode `shouldBe` ExitSuccess
        stderrText `shouldBe` ""
        stdoutText `shouldContain` "already exists"
        readFile (workspace </> "CLAUDE.md") `shouldReturn` existing

  describe "--help (Issue #153)" $ do
    let runHelp executable workspace args = do
          environment <- getEnvironment
          let command =
                (proc executable args)
                  { cwd = Just workspace
                  , env = Just (limitHachRts (filter ((/= "OPENROUTER_API_KEY") . fst) environment))
                  }
          readCreateProcessWithExitCode command ""

    forM_ ["--help", "-h"] $ \flag ->
      it ("prints every option and exits 0 for " <> flag) $ do
        executable <- hachExecutable
        withTemporaryWorkspace $ \workspace -> do
          (exitCode, stdoutText, stderrText) <- runHelp executable workspace [flag]

          exitCode `shouldBe` ExitSuccess
          stderrText `shouldBe` ""
          forM_ ["--model", "--print", "--max-budget-usd", "--add-dir", "--session-id", "--permission-mode"] $
            \option -> stdoutText `shouldContain` option
          listDirectory workspace `shouldReturn` []

    it "points at --help after an argument error" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        (exitCode, stdoutText, _) <- runHelp executable workspace ["--bogus"]

        exitCode `shouldBe` ExitFailure 1
        stdoutText `shouldContain` "Unknown flag: --bogus"
        stdoutText `shouldContain` "hach --help"

  describe "CLI numeric limits" $ do
    forM_ [ ("--max-turns", "18446744073709551617", "positive integer")
          , ("--max-budget-usd", "Infinity", "positive number")
          , ("--max-budget-usd", "1e400", "positive number")
          ] $ \(flag, value, requirement) ->
      forM_ [([flag, value], flag), ([flag <> "=" <> value], flag <> "=")] $ \(args, name) ->
        it ("rejects " <> unwords args <> " before requesting inference") $ do
          executable <- hachExecutable
          withTemporaryWorkspace $ \workspace -> withRejectingEndpoint workspace 0 $ \envVars endpointArgs -> do
            let command = (proc executable (endpointArgs <> args <> ["--print", "hello"]))
                  { cwd = Just workspace, env = Just envVars }
            (exitCode, stdoutText, _) <- readCreateProcessWithExitCode command ""
            exitCode `shouldBe` ExitFailure 1
            stdoutText `shouldContain` ("Argument error: " <> name <> " requires a " <> requirement)

  describe "--max-budget-usd enforcement (Issue #150)" $ do
    let runBudget executable workspace requests args = withRejectingEndpoint workspace requests $ \testEnvironment endpointArgs -> do
          let command =
                (proc executable (endpointArgs <> args))
                  { cwd = Just workspace
                  , env = Just testEnvironment
                  }
          readCreateProcessWithExitCode command ""
        namesBudget combined =
          any (`T.isInfixOf` T.toLower (T.pack combined))
            ["budget", "spending limit"]

    it "stops --print --max-budget-usd 0 before any billable request" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        (exitCode, stdoutText, stderrText) <-
          runBudget executable workspace 0
            ["--print", "--max-budget-usd", "0", "--model", "test-model", "Reply with exactly the word pong"]

        exitCode `shouldBe` ExitFailure 1
        namesBudget (stdoutText <> stderrText) `shouldBe` True
        stdoutText `shouldNotContain` "OpenRouter API error"
        stderrText `shouldNotContain` "OpenRouter API error"
        stdoutText `shouldNotContain` "pong"

    it "reports the budget abort as JSON under --output-format json" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        (exitCode, stdoutText, stderrText) <-
          runBudget executable workspace 0
            [ "--print"
            , "--output-format"
            , "json"
            , "--max-budget-usd"
            , "0"
            , "--model"
            , "test-model"
            , "Reply with exactly the word pong"
            ]

        exitCode `shouldBe` ExitFailure 1
        stderrText `shouldNotContain` "OpenRouter API error"
        (Aeson.eitherDecode (LBS.pack stdoutText) :: Either String Aeson.Value)
          `shouldSatisfy` isRight
        stdoutText `shouldContain` "max_budget"

    it "honours max_budget_usd from settings.json the same way as the flag" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        createDirectoryIfMissing True (workspace </> ".hach")
        writeFile (workspace </> ".hach" </> "settings.json") "{\"max_budget_usd\": 0}\n"
        (exitCode, stdoutText, stderrText) <-
          runBudget executable workspace 0
            ["--print", "--model", "test-model", "Reply with exactly the word pong"]

        exitCode `shouldBe` ExitFailure 1
        namesBudget (stdoutText <> stderrText) `shouldBe` True
        stdoutText `shouldNotContain` "OpenRouter API error"

    it "keeps --max-turns aborts distinct when no budget is set" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        (exitCode, stdoutText, stderrText) <-
          runBudget executable workspace 1
            ["--print", "--max-turns", "1", "--model", "test-model", "Reply with exactly the word pong"]

        exitCode `shouldBe` ExitFailure 1
        namesBudget (stdoutText <> stderrText) `shouldBe` False
        (stdoutText <> stderrText) `shouldContain` "OpenRouter API error"

  describe "unparseable settings files (Issue #165)" $ do
    let runWithSettings executable workspace requests settings args = do
          createDirectoryIfMissing True (workspace </> ".hach")
          writeFile (workspace </> ".hach" </> "settings.json") settings
          withRejectingEndpoint workspace requests $ \testEnvironment endpointArgs -> do
            let command =
                  (proc executable (endpointArgs <> args))
                    { cwd = Just workspace
                    , env = Just testEnvironment
                    }
            readCreateProcessWithExitCode command ""
        denyRule =
          "\"permission_rules\":[{\"action\":\"deny\",\"tool\":\"write_file\",\"path\":\"**/secret.txt\"}]"

    forM_
      [ ("a trailing comma", "{" <> denyRule <> ",}\n")
      , ("a stray closing brace", "{" <> denyRule <> "}}\n")
      , ("a field of the wrong shape", "{\"permission_rules\":7}\n")
      ] $ \(label, settings) ->
      it ("refuses to start when settings.json has " <> label) $ do
        executable <- hachExecutable
        withTemporaryWorkspace $ \workspace -> do
          (exitCode, stdoutText, stderrText) <-
            runWithSettings executable workspace 0 settings
              ["--no-tui", "--permission-mode", "acceptEdits", "Write CHANGED to secret.txt"]
          let combined = stdoutText <> stderrText

          exitCode `shouldBe` ExitFailure 1
          combined `shouldContain` (".hach" </> "settings.json")
          combined `shouldNotContain` "Starting agent loop"
          combined `shouldNotContain` "OpenRouter API error"

    it "still starts when the settings file parses" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        (exitCode, stdoutText, stderrText) <-
          runWithSettings executable workspace 1 ("{" <> denyRule <> "}\n")
            ["--no-tui", "--max-turns", "1", "--model", "test-model", "Write CHANGED to secret.txt"]
        let combined = stdoutText <> stderrText

        exitCode `shouldBe` ExitFailure 1
        combined `shouldNotContain` "settings.json"
        combined `shouldContain` "Starting agent loop"

  describe "session persistence and continuation (Issue #151)" $ do
    let runWithEnv executable workspace requests args = withRejectingEndpoint workspace requests $ \testEnvironment endpointArgs -> do
          let command =
                (proc executable (endpointArgs <> args))
                  { cwd = Just workspace
                  , env = Just testEnvironment
                  }
          readCreateProcessWithExitCode command ""

    it "fails with an explicit error when --continue is used without stored sessions" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        (exitCode, stdoutText, _stderrText) <-
          runWithEnv executable workspace 0 ["--no-tui", "-c", "continue previous task"]
        exitCode `shouldBe` ExitFailure 1
        stdoutText `shouldContain` "No stored session found"
        stdoutText `shouldNotContain` "Prompting LLM"

    it "fails with an explicit error when --session-id is used with nonexistent id" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        (exitCode, stdoutText, _stderrText) <-
          runWithEnv executable workspace 0 ["--no-tui", "--session-id", "nonexistent-sess-id", "do task"]
        exitCode `shouldBe` ExitFailure 1
        stdoutText `shouldContain` "No stored session found"
        stdoutText `shouldNotContain` "Prompting LLM"

    it "restores prior history when continuing a session via -c" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        let sessionsDir = workspace </> ".agents" </> "sessions"
        createDirectoryIfMissing True sessionsDir
        writeFile (sessionsDir </> "sess-1.meta.json")
          "{\"id\":\"sess-1\",\"created_at\":\"2026-09-18T09:00:00Z\",\"model\":\"test-model\",\"turns\":1,\"cost_usd\":0.0}"
        writeFile (sessionsDir </> "sess-1.jsonl")
          "{\"role\":\"user\",\"content\":\"Codeword PLATYPUS\"}\n{\"role\":\"assistant\",\"content\":\"Acknowledged.\"}\n"

        (_exitCode, stdoutText, _) <-
          runWithEnv executable workspace 1 ["--no-tui", "-c", "What was the codeword?"]
        stdoutText `shouldContain` "Prompting LLM with 4 messages in context"

    it "restores specific prior history when resumed via --session-id" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        let sessionsDir = workspace </> ".agents" </> "sessions"
        createDirectoryIfMissing True sessionsDir
        writeFile (sessionsDir </> "sess-specific.meta.json")
          "{\"id\":\"sess-specific\",\"created_at\":\"2026-09-18T09:00:00Z\",\"model\":\"test-model\",\"turns\":1,\"cost_usd\":0.0}"
        writeFile (sessionsDir </> "sess-specific.jsonl")
          "{\"role\":\"user\",\"content\":\"Codeword PLATYPUS\"}\n{\"role\":\"assistant\",\"content\":\"Acknowledged.\"}\n"

        (_exitCode, stdoutText, _) <-
          runWithEnv executable workspace 1 ["--no-tui", "--session-id", "sess-specific", "What was the codeword?"]
        stdoutText `shouldContain` "Prompting LLM with 4 messages in context"

  -- The endpoint rejects every model request, so these runs also show that the lifecycle hooks fire on a run that ends in failure.
  describe "lifecycle hooks (Issue #168)" $ do
    let recordingHook event =
          "{\"handler\":{\"type\":\"command\",\"command\":\"{ printf '"
            <> event <> " '; cat; echo; } >> hooks.log\"}}"
        hooksSettings entries =
          "{\"hooks\":[" <> intercalate "," entries <> "]}\n"
        entry event handlers = "[\"" <> event <> "\",[" <> intercalate "," handlers <> "]]"
        runWithHooks executable workspace requests settings args = do
          createDirectoryIfMissing True (workspace </> ".hach")
          writeFile (workspace </> ".hach" </> "settings.json") settings
          root <- canonicalizePath workspace
          let trust = LBS.unpack (Aeson.encode (Map.singleton root True))
          withRejectingEndpoint workspace requests $ \testEnvironment endpointArgs -> do
            let command =
                  (proc executable (endpointArgs <> args))
                    { cwd = Just workspace
                    , env = Just (("HACH_GOAL_TRUST", trust) : testEnvironment)
                    }
            readCreateProcessWithExitCode command ""
        hookLog workspace = lines <$> readFile (workspace </> "hooks.log")
        eventOf = takeWhile (/= ' ')
        payloadOf = drop 1 . dropWhile (/= ' ')

    it "runs session_start, user_prompt_submit and stop hooks in order" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        let settings = hooksSettings
              [ entry "session_start" [recordingHook "session_start"]
              , entry "user_prompt_submit" [recordingHook "user_prompt_submit"]
              , entry "stop" [recordingHook "stop"]
              ]
        _ <- runWithHooks executable workspace 1 settings
          ["--no-tui", "--max-turns", "1", "--model", "test-model", "Say hello world"]
        entries <- hookLog workspace

        map eventOf entries `shouldBe` ["session_start", "user_prompt_submit", "stop"]
        let payloads = map (Aeson.decode . LBS.pack . payloadOf) entries :: [Maybe Aeson.Value]
        payloads `shouldSatisfy` all (/= Nothing)
        (entries !! 1) `shouldContain` "\"prompt\":\"Say hello world\""

    it "does not reach the model when a user_prompt_submit hook blocks the prompt" $ do
      executable <- hachExecutable
      withTemporaryWorkspace $ \workspace -> do
        let blocking =
              "{\"handler\":{\"type\":\"command\",\"command\":\"echo prompt rejected by policy; exit 2\"}}"
            settings = hooksSettings [entry "user_prompt_submit" [blocking]]
        (exitCode, stdoutText, stderrText) <- runWithHooks executable workspace 0 settings
          ["--no-tui", "--model", "test-model", "Say hello world"]
        let combined = stdoutText <> stderrText

        exitCode `shouldBe` ExitFailure 1
        combined `shouldContain` "prompt rejected by policy"
        combined `shouldNotContain` "OpenRouter API error"

-- | Process environment for a spawned hach: stub credentials, and a user
-- settings layer pointed at a directory that does not exist, so the
-- developer's own ~/.config/hach/settings.json cannot reach the run.
isolatedEnvironment :: FilePath -> IO [(String, String)]
isolatedEnvironment workspace = do
  environment <- getEnvironment
  pure $ limitHachRts $
    ("OPENROUTER_API_KEY", "test")
      : ("OPENROUTER_MODEL", "test-model")
      : ("HOME", takeDirectory workspace)
      : filter (not . overridden . fst) environment
  where
    overridden name =
      name `elem` ["OPENROUTER_API_KEY", "OPENROUTER_MODEL", "HOME", "HACH_PROVIDER"]
        || "OPENAI_" `isPrefixOf` name

-- | Run in the default OpenRouter mode, with the isolated environment and
-- the given @--base-url@ arguments pointing at a loopback endpoint that
-- rejects every request as the real service rejects a stub key; then check
-- that exactly the expected number of requests reached it.
withRejectingEndpoint :: FilePath -> Int -> ([(String, String)] -> [String] -> IO a) -> IO a
withRejectingEndpoint workspace requests action =
  withInferenceFixture (replicate requests rejectedKey) $ \fixture -> do
    environment <- isolatedEnvironment workspace
    let loopback = [("NO_PROXY", "*"), ("no_proxy", "*")]
    result <- action
      (loopback <> filter ((`notElem` map fst loopback) . fst) environment)
      ["--base-url", T.unpack (fixtureBaseUrl fixture)]
    length <$> fixtureRequests fixture `shouldReturn` requests
    pure result

rejectedKey :: FixtureReply
rejectedKey =
  replyJson 401 (object ["error" .= object ["message" .= ("User not found." :: T.Text), "code" .= (401 :: Int)]])

hachEnvironment :: IO [(String, String)]
hachEnvironment = limitHachRts <$> getEnvironment

limitHachRts :: [(String, String)] -> [(String, String)]
limitHachRts environment =
  ("GHCRTS", "-N2") : filter ((/= "GHCRTS") . fst) environment

withTemporaryWorkspace :: (FilePath -> IO a) -> IO a
withTemporaryWorkspace = withSandbox

withTemporaryGitWorkspace :: (FilePath -> IO a) -> IO a
withTemporaryGitWorkspace action =
  withTemporaryWorkspace $ \workspace -> do
    canonicalWorkspace <- canonicalizePath workspace
    callProcess "git" ["-C", canonicalWorkspace, "init", "-q"]
    callProcess "git" ["-C", canonicalWorkspace, "config", "user.name", "Hach Test"]
    callProcess "git" ["-C", canonicalWorkspace, "config", "user.email", "hach-test@example.invalid"]
    callProcess "git" ["-C", canonicalWorkspace, "commit", "--allow-empty", "-q", "-m", "init"]
    action canonicalWorkspace


cliModuleSpec :: Spec
cliModuleSpec = do
  describe "parseCliArgs" $ do
    it "parses session effort in both forms, including explicit auto" $ do
      forM_ [ ("max", EffortMax), ("xhigh", EffortXHigh), ("high", EffortHigh)
            , ("medium", EffortMedium), ("low", EffortLow)
            , ("minimal", EffortMinimal), ("none", EffortNone) ] $ \(raw, level) -> do
        parseCliArgs ["--effort", raw] `shouldBe`
          Right defaultCliOptions { optEffort = Just (Just level) }
        parseCliArgs ["--effort=" <> raw] `shouldBe`
          Right defaultCliOptions { optEffort = Just (Just level) }
      parseCliArgs ["--effort=auto"] `shouldBe`
        Right defaultCliOptions { optEffort = Just Nothing }
      parseCliArgs [] `shouldBe` Right defaultCliOptions

    it "reports missing and invalid --effort values with the flag name" $ do
      let rejects args needle = case parseCliArgs args of
            Left err -> err `shouldContain` needle
            Right opts -> expectationFailure ("expected a parse error, got " <> show opts)
      rejects ["--effort"] "--effort requires an argument"
      rejects ["--effort", "--print"] "--effort requires a non-flag argument"
      rejects ["--effort="] "--effort requires a non-empty argument"
      rejects ["--effort", "turbo"] "--effort: Unsupported effort_level: turbo"

    it "parses --model with separate argument" $ do
      let args = ["--model", "~google/gemini-flash-latest", "do", "something"]
      parseCliArgs args `shouldBe` Right defaultCliOptions
        { optModel = Just "~google/gemini-flash-latest"
        , optPrompt = Just "do something"
        , optNoTui = False
        }

    it "parses --model= syntax" $ do
      let args = ["--model=~anthropic/claude-sonnet-latest", "run", "all", "tests"]
      parseCliArgs args `shouldBe` Right defaultCliOptions
        { optModel = Just "~anthropic/claude-sonnet-latest"
        , optPrompt = Just "run all tests"
        , optNoTui = False
        }

    it "parses short flag -m" $ do
      let args = ["-m", "~openai/gpt-mini-latest", "hello"]
      parseCliArgs args `shouldBe` Right defaultCliOptions
        { optModel = Just "~openai/gpt-mini-latest"
        , optPrompt = Just "hello"
        , optNoTui = False
        }

    it "parses flag positioned between prompt words" $ do
      let args = ["hello", "--model", "meta/muse-glimmer-30b", "world"]
      parseCliArgs args `shouldBe` Right defaultCliOptions
        { optModel = Just "meta/muse-glimmer-30b"
        , optPrompt = Just "hello world"
        , optNoTui = False
        }

    it "parses --no-tui flag" $ do
      let args = ["--no-tui", "echo", "hello"]
      parseCliArgs args `shouldBe` Right defaultCliOptions
        { optModel = Nothing
        , optPrompt = Just "echo hello"
        , optNoTui = True
        }

    it "treats --no-tui as a value when a value-taking option consumes it" $ do
      forM_ ["-w", "--worktree", "--session-id", "--add-dir", "--append-system-prompt"] $ \flag ->
        fmap optNoTui (parseCliArgs [flag, "--no-tui"]) `shouldBe` Right False
      fmap optNoTui (parseCliArgs ["-w", "branch", "--no-tui"]) `shouldBe` Right True
      fmap optNoTui (parseCliArgs ["--", "--no-tui"]) `shouldBe` Right False

    it "parses arguments when no model flag is provided" $ do
      let args = ["run", "my", "task"]
      parseCliArgs args `shouldBe` Right defaultCliOptions
        { optModel = Nothing
        , optPrompt = Just "run my task"
        , optNoTui = False
        }

    it "parses empty arguments" $ do
      parseCliArgs [] `shouldBe` Right defaultCliOptions
        { optModel = Nothing
        , optPrompt = Nothing
        , optNoTui = False
        }

    it "treats whitespace-only arguments as Nothing for optPrompt" $ do
      parseCliArgs ["", "   "] `shouldBe` Right defaultCliOptions
        { optModel = Nothing
        , optPrompt = Nothing
        , optNoTui = False
        }

    it "fails when --model has no argument" $ do
      case parseCliArgs ["--model"] of
        Left _ -> pure ()
        Right _ -> expectationFailure "Expected parseCliArgs to fail when --model has no argument"

    it "fails when --model= is empty" $ do
      case parseCliArgs ["--model="] of
        Left _ -> pure ()
        Right _ -> expectationFailure "Expected parseCliArgs to fail when --model= is empty"

    it "rejects flag-like values as --model argument" $ do
      case parseCliArgs ["--model", "--no-tui"] of
        Left _  -> pure ()
        Right _ -> expectationFailure "Expected parseCliArgs to reject --no-tui as model value"

    it "rejects flag-like values as -m argument" $ do
      case parseCliArgs ["-m", "--verbose"] of
        Left _  -> pure ()
        Right _ -> expectationFailure "Expected parseCliArgs to reject --verbose as model value"

    it "parses --print and -p flags" $ do
      parseCliArgs ["--print", "hi"] `shouldBe` Right defaultCliOptions
        { optPrint = True
        , optNoTui = True
        , optPrompt = Just "hi"
        }
      parseCliArgs ["-p", "hi"] `shouldBe` Right defaultCliOptions
        { optPrint = True
        , optNoTui = True
        , optPrompt = Just "hi"
        }

    it "parses --output-format json and text" $ do
      parseCliArgs ["--output-format", "json"] `shouldBe` Right defaultCliOptions
        { optOutputFormat = OutputJson }
      parseCliArgs ["--output-format=text"] `shouldBe` Right defaultCliOptions
        { optOutputFormat = OutputText }

    it "parses --continue / -c and --resume / -r" $ do
      parseCliArgs ["--continue"] `shouldBe` Right defaultCliOptions { optContinue = True }
      parseCliArgs ["-c"] `shouldBe` Right defaultCliOptions { optContinue = True }
      parseCliArgs ["--resume"] `shouldBe` Right defaultCliOptions { optResume = True }
      parseCliArgs ["-r"] `shouldBe` Right defaultCliOptions { optResume = True }

    it "parses --session-id" $ do
      parseCliArgs ["--session-id", "sess-123"] `shouldBe` Right defaultCliOptions
        { optSessionId = Just "sess-123" }

    it "parses --max-turns and --max-budget-usd" $ do
      parseCliArgs ["--max-turns", "50", "--max-budget-usd", "5.25"] `shouldBe` Right defaultCliOptions
        { optMaxTurns = Just 50
        , optMaxBudgetUsd = Just 5.25
        }

    it "parses --worktree / -w" $ do
      parseCliArgs ["--worktree", "feat-1"] `shouldBe` Right defaultCliOptions
        { optWorktree = Just "feat-1" }
      parseCliArgs ["-w", "feat-2"] `shouldBe` Right defaultCliOptions
        { optWorktree = Just "feat-2" }

    it "parses --permission-mode" $ do
      parseCliArgs ["--permission-mode", "acceptEdits"] `shouldBe` Right defaultCliOptions
        { optPermissionMode = Just ModeAcceptEdits }
      parseCliArgs ["--permission-mode=plan"] `shouldBe` Right defaultCliOptions
        { optPermissionMode = Just ModePlan }

    it "parses --dangerously-skip-permissions" $ do
      parseCliArgs ["--dangerously-skip-permissions"] `shouldBe` Right defaultCliOptions
        { optDangerouslySkipPerms = True }

    it "parses --append-system-prompt flag with separate argument" $ do
      let args = ["--append-system-prompt", "Always reply in uppercase", "hello"]
      parseCliArgs args `shouldBe` Right defaultCliOptions
        { optAppendSystemPrompt = Just "Always reply in uppercase"
        , optPrompt = Just "hello"
        , optNoTui = False
        }

    it "parses --append-system-prompt= syntax" $ do
      let args = ["--append-system-prompt=Always reply in uppercase", "hello"]
      parseCliArgs args `shouldBe` Right defaultCliOptions
        { optAppendSystemPrompt = Just "Always reply in uppercase"
        , optPrompt = Just "hello"
        , optNoTui = False
        }

    it "fails when --append-system-prompt has no argument" $ do
      case parseCliArgs ["--append-system-prompt"] of
        Left err -> err `shouldContain` "requires an argument"
        Right _  -> expectationFailure "Expected failure when --append-system-prompt has no argument"

    it "parses --exec and implies --no-tui" $ do
      parseCliArgs ["--exec", "echo hello"] `shouldBe` Right defaultCliOptions
        { optExec = Just "echo hello"
        , optNoTui = True
        }
      parseCliArgs ["--exec=ls -la"] `shouldBe` Right defaultCliOptions
        { optExec = Just "ls -la"
        , optNoTui = True
        }

    it "fails when --exec has no argument" $ do
      case parseCliArgs ["--exec"] of
        Left err -> err `shouldContain` "requires an argument"
        Right _  -> expectationFailure "Expected failure when --exec has no argument"

    describe "--exec-timeout (Issue #316)" $ do
      let rejects args needle = case parseCliArgs args of
            Left err -> err `shouldContain` needle
            Right opts -> expectationFailure ("expected a parse error, got " ++ show opts)

      it "leaves the timeout unset by default" $
        fmap optExecTimeout (parseCliArgs ["--exec", "true"]) `shouldBe` Right Nothing

      it "accepts separate and equals forms, before or after --exec" $ do
        parseCliArgs ["--exec-timeout", "600", "--exec", "make"] `shouldBe` Right defaultCliOptions
          { optExec = Just "make", optNoTui = True, optExecTimeout = Just 600 }
        parseCliArgs ["--exec", "make", "--exec-timeout=1"] `shouldBe` Right defaultCliOptions
          { optExec = Just "make", optNoTui = True, optExecTimeout = Just 1 }

      it "accepts the documented maximum" $
        fmap optExecTimeout (parseCliArgs ["--exec", "true", "--exec-timeout", show maxExecTimeoutSeconds])
          `shouldBe` Right (Just maxExecTimeoutSeconds)

      it "rejects zero, negative, non-integer, overflow and missing values" $ do
        forM_ ["0", "-5", "1.5", "abc", "", "60s", " 2", "(2)", "0x10", "+5", "99999999999999999999999", show (maxExecTimeoutSeconds + 1)] $ \v -> do
          rejects ["--exec", "true", "--exec-timeout", v] "--exec-timeout requires a whole number of seconds"
          rejects ["--exec", "true", "--exec-timeout=" ++ v] "--exec-timeout requires a whole number of seconds"
        rejects ["--exec", "true", "--exec-timeout"] "--exec-timeout requires an argument"

      it "rejects --exec-timeout without --exec" $
        rejects ["--exec-timeout", "5", "hello"] "--exec-timeout only applies to --exec"

      it "does not block --version" $
        fmap startupIntent (parseCliArgs ["--exec-timeout", "5", "--version"])
          `shouldBe` Right IntentVersion

      it "documents the unit, default and maximum in --help" $
        forM_ ["--exec-timeout SECONDS", "default 60", show maxExecTimeoutSeconds] $ \needle ->
          cliHelpText `shouldContain` needle

    describe "--autocompact" $ do
      let getLimit = fmap optAutoCompactLimit . parseCliArgs
          largest = maxBound :: Int
          accepted base suffix factor =
            getLimit ["--autocompact=" <> show base <> suffix] `shouldBe` Right (Just (base * factor))

      it "accepts plain counts and unit suffixes in both flag forms" $ do
        getLimit [] `shouldBe` Right Nothing
        getLimit ["--autocompact", "150k"] `shouldBe` Right (Just 150000)
        getLimit ["--autocompact=2M", "--autocompact", "00042"] `shouldBe` Right (Just 42)

      it "accepts the largest count for each multiplier and rejects the next count" $ do
        forM_ [("", 1), ("k", 1000), ("m", 1000000)] $ \(suffix, factor) -> do
          let base = largest `quot` factor
          accepted base suffix factor
          let overflow = show (toInteger base + 1) <> suffix
          getLimit ["--autocompact", overflow] `shouldSatisfy` isLeft

      it "rejects missing values and anything outside the ASCII count syntax" $ do
        getLimit ["--autocompact"] `shouldSatisfy` isLeft
        forM_ ["", "0", "0M", "k", "+1", "-1", "1.5k", "0x10", "1_000", "1km", "1kb",
               " 1", "1 ", "1\n", "1k\t", "\x0661", "\xFF11k", "--print", replicate 200000 '9'] $ \val -> do
          getLimit ["--autocompact", val] `shouldSatisfy` isLeft
          getLimit ["--autocompact=" <> val] `shouldSatisfy` isLeft

      it "handles a long run of leading zeroes" $
        getLimit ["--autocompact", replicate 200000 '0' <> "1K"] `shouldBe` Right (Just 1000)

      it "scales any in-range positive base exactly" $
        forAll (elements [("", 1), ("k", 1000), ("K", 1000), ("m", 1000000), ("M", 1000000)]) $ \(suffix, factor) ->
          forAll (choose (1, largest `quot` factor)) $ \base ->
            getLimit ["--autocompact", show base <> suffix] == Right (Just (base * factor))

    it "fails on unknown flag" $ do
      case parseCliArgs ["--some-bogus-flag"] of
        Left err -> err `shouldContain` "Unknown flag"
        Right _  -> expectationFailure "Expected failure on unknown flag"

  describe "--provider / --base-url (Issue #246)" $ do
    let parsesTo args expected = parseCliArgs args `shouldBe` Right expected
        rejects args needle = case parseCliArgs args of
          Left err -> err `shouldContain` needle
          Right opts -> expectationFailure ("expected a parse error, got " ++ show opts)

    it "accepts separate and equals forms" $ do
      ["--provider", "openai-compatible", "--base-url", "http://127.0.0.1:8080/v1"]
        `parsesTo` defaultCliOptions
          { optProvider = Just "openai-compatible", optBaseUrl = Just "http://127.0.0.1:8080/v1" }
      ["--provider=openrouter", "--base-url=http://h/v1"]
        `parsesTo` defaultCliOptions { optProvider = Just "openrouter", optBaseUrl = Just "http://h/v1" }

    it "keeps the raw value so resolution can validate it after precedence" $
      ["--provider", "bogus", "--version"]
        `parsesTo` defaultCliOptions { optProvider = Just "bogus", optVersion = True }

    it "takes the last value when repeated" $
      ["--provider", "openrouter", "--provider=openai-compatible", "--base-url", "http://a", "--base-url=http://b"]
        `parsesTo` defaultCliOptions { optProvider = Just "openai-compatible", optBaseUrl = Just "http://b" }

    it "rejects missing, blank, and flag-shaped values" $ do
      rejects ["--provider"] "--provider requires an argument"
      rejects ["--base-url"] "--base-url requires an argument"
      rejects ["--provider", "--model", "m"] "--provider requires a non-flag argument"
      rejects ["--base-url", "--print"] "--base-url requires a non-flag argument"
      rejects ["--provider", "-p", "hi"] "--provider requires a non-flag argument"
      rejects ["--base-url", "-m", "m"] "--base-url requires a non-flag argument"
      rejects ["--provider", "  "] "--provider requires a non-empty argument"
      rejects ["--provider="] "--provider= requires a non-empty argument"
      rejects ["--base-url="] "--base-url= requires a non-empty argument"

    it "leaves the flags as prompt text after --" $
      ["--", "--provider", "openrouter"]
        `parsesTo` defaultCliOptions { optPrompt = Just "--provider openrouter" }

    it "uses the last profile flag and stops interpreting profile flags after --" $ do
      ["--slimline", "--extended"] `parsesTo` defaultCliOptions { optToolProfile = Just StandardTools }
      ["--extended", "--slimline"] `parsesTo` defaultCliOptions { optToolProfile = Just Slimline }
      ["--extended", "--", "--slimline"] `parsesTo`
        defaultCliOptions { optToolProfile = Just StandardTools, optPrompt = Just "--slimline" }

  describe "--help / -h (Issue #153)" $ do
    let everyAcceptedFlag =
          [ "-h", "--help", "-v", "--version", "-m", "--model", "--no-tui", "--slimline", "--extended"
          , "-p", "--print", "--output-format", "-c", "--continue"
          , "-r", "--resume", "--session-id", "--effort", "--max-turns", "--max-budget-usd", "--autocompact"
          , "--append-system-prompt", "--add-dir", "-w", "--worktree"
          , "--init", "--exec", "--exec-timeout", "--permission-mode"
          , "--dangerously-skip-permissions", "--provider", "--base-url", "--usage-log"
          , "--critic-provider", "--critic-model", "--critic-effort", "--critic-base-url", "--"
          ]
        documentedFlags = concatMap cliFlagNames cliFlags

    it "parses --help and -h without a prompt" $ do
      parseCliArgs ["--help"] `shouldBe` Right defaultCliOptions { optHelp = True }
      parseCliArgs ["-h"] `shouldBe` Right defaultCliOptions { optHelp = True }

    it "maps --help to the help intent, ahead of --version and --exec" $ do
      fmap startupIntent (parseCliArgs ["-h"]) `shouldBe` Right IntentHelp
      fmap startupIntent (parseCliArgs ["--exec", "ls", "--version", "--help"])
        `shouldBe` Right IntentHelp

    it "short-circuits so later arguments cannot turn help into an error" $ do
      fmap startupIntent (parseCliArgs ["--help", "--some-bogus-flag"])
        `shouldBe` Right IntentHelp
      fmap startupIntent (parseCliArgs ["--help", "--max-turns"])
        `shouldBe` Right IntentHelp

    it "short-circuits before a later --no-tui flag" $ do
      parseCliArgs ["-h", "--no-tui"]
        `shouldBe` Right defaultCliOptions { optHelp = True }

    it "treats --help after -- as prompt text" $ do
      parseCliArgs ["--", "--help"] `shouldBe` Right defaultCliOptions
        { optPrompt = Just "--help" }

    it "documents every flag the parser accepts" $ do
      mapM_ (\flag -> documentedFlags `shouldContain` [flag]) everyAcceptedFlag
      mapM_ (\flag -> cliHelpText `shouldContain` flag) everyAcceptedFlag

    it "documents only flags the parser accepts" $ do
      let unknown flag = case parseCliArgs [flag] of
            Left err -> "Unknown flag" `T.isInfixOf` T.pack err
            Right _  -> False
      filter unknown documentedFlags `shouldBe` []

    it "explains provider selection, credentials, defaults, precedence and the base URL" $
      forM_
        [ "HACH_PROVIDER", "openrouter", "openai-compatible", "chatgpt", "antigravity"
        , "hach auth login antigravity", "hach auth models antigravity"
        , "OPENROUTER_API_KEY", "OPENROUTER_MODEL"
        , "OPENAI_BASE_URL", "OPENAI_API_KEY", "OPENAI_MODEL"
        , "llm_provider", "llm_base_url", "https://openrouter.ai/api/v1", "https://api.openai.com/v1"
        , "/chat/completions", "flag > process environment > .env > settings.json"
        ] $ \needle -> cliHelpText `shouldContain` needle

    it "points the error-path usage line at --help" $ do
      cliUsageHint `shouldContain` "--help"

  describe "startupIntent" $ do
    it "runs --exec instead of the headless agent loop" $ do
      case parseCliArgs ["--exec", "echo hello"] of
        Left err -> expectationFailure err
        Right opts -> startupIntent opts `shouldBe` IntentExec "echo hello"

    it "runs --exec= the same way" $ do
      case parseCliArgs ["--exec=ls -la"] of
        Left err -> expectationFailure err
        Right opts -> startupIntent opts `shouldBe` IntentExec "ls -la"

    it "prefers --version over --exec" $ do
      case parseCliArgs ["--exec", "ls", "--version"] of
        Left err -> expectationFailure err
        Right opts -> startupIntent opts `shouldBe` IntentVersion

    it "falls through to headless when --no-tui is set without --exec" $ do
      case parseCliArgs ["--no-tui"] of
        Left err -> expectationFailure err
        Right opts -> startupIntent opts `shouldBe` IntentHeadless

    it "maps --init to the init intent instead of the TUI (Issue #118)" $ do
      case parseCliArgs ["--init"] of
        Left err -> expectationFailure err
        Right opts -> startupIntent opts `shouldBe` IntentInit

    it "maps --init to the init intent even alongside --no-tui" $ do
      case parseCliArgs ["--init", "--no-tui"] of
        Left err -> expectationFailure err
        Right opts -> startupIntent opts `shouldBe` IntentInit

    it "prefers --version over --init" $ do
      case parseCliArgs ["--init", "--version"] of
        Left err -> expectationFailure err
        Right opts -> startupIntent opts `shouldBe` IntentVersion

    it "prefers --exec over --init" $ do
      case parseCliArgs ["--init", "--exec", "ls"] of
        Left err -> expectationFailure err
        Right opts -> startupIntent opts `shouldBe` IntentExec "ls"

    it "starts the TUI by default" $ do
      startupIntent defaultCliOptions `shouldBe` IntentTui

  describe "print mode (--print / -p)" $ do
    it "suppresses banners and verbose events when --print is set" $ do
      case parseCliArgs ["-p", "What is 2 + 2?"] of
        Left err -> expectationFailure err
        Right opts -> do
          optPrint opts `shouldBe` True
          headlessEmitsBanners opts `shouldBe` False
          headlessVerbose opts `shouldBe` False

    it "keeps banners and verbose events for --no-tui without --print" $ do
      case parseCliArgs ["--no-tui", "What is 2 + 2?"] of
        Left err -> expectationFailure err
        Right opts -> do
          optPrint opts `shouldBe` False
          headlessEmitsBanners opts `shouldBe` True
          headlessVerbose opts `shouldBe` True

    it "prints the agent answer instead of the completion banner" $ do
      let out = formatPrintResult OutputText (AgentCompleted "4")
      out `shouldBe` "4"
      out `shouldNotSatisfy` T.isInfixOf "Task successfully completed"
      out `shouldNotSatisfy` T.isInfixOf "Haskell Agentic"

    it "emits JSON containing the answer when --output-format json" $ do
      let out = formatPrintResult OutputJson (AgentCompleted "4")
          decoded = Aeson.decode (LBS.fromStrict (TE.encodeUtf8 out))
      decoded `shouldBe` Just (Aeson.object ["answer" .= ("4" :: T.Text)])

    it "escapes quotes in JSON print output" $ do
      let ans = "say \"hi\""
          out = formatPrintResult OutputJson (AgentCompleted ans)
          decoded = Aeson.decode (LBS.fromStrict (TE.encodeUtf8 out))
      decoded `shouldBe` Just (Aeson.object ["answer" .= ans])

    it "prints failure text without interactive banners" $ do
      let out = formatPrintResult OutputText (AgentFailed "boom")
      out `shouldBe` "boom"
      out `shouldNotSatisfy` T.isInfixOf "Agent failed with error"

    it "prints a budget exceeded message naming the ceiling" $ do
      let out = formatPrintResult OutputText (AgentBudgetExceeded 0 0)
      out `shouldBe` "Agent reached the spending budget of $0.00 (spent $0.00)."

    it "emits JSON containing max_budget when the spending ceiling is hit" $ do
      let out = formatPrintResult OutputJson (AgentBudgetExceeded 0.6 0.5)
          decoded = Aeson.decode (LBS.fromStrict (TE.encodeUtf8 out))
      decoded `shouldBe` Just (Aeson.object
        [ "error" .= ("max_budget" :: T.Text)
        , "spent" .= (0.6 :: Double)
        , "budget" .= (0.5 :: Double)
        ])

  describe "headless exit decision (Issue #223)" $ do
    it "is non-zero for a goal that was not achieved and zero for GoalAchieved" $ do
      let gsActive = (initialGoalState "unicorn.txt exists") { gsStatus = GoalActive }
          gsFailed = (initialGoalState "unicorn.txt exists") { gsStatus = GoalFailed }
          gsAchieved = (initialGoalState "unicorn.txt exists") { gsStatus = GoalAchieved }
      resolveHeadlessExitCode (AgentCompleted "done") (Just gsActive) `shouldBe` ExitFailure 1
      resolveHeadlessExitCode (AgentCompleted "done") (Just gsFailed) `shouldBe` ExitFailure 1
      resolveHeadlessExitCode (AgentCompleted "done") (Just gsAchieved) `shouldBe` ExitSuccess

      isHeadlessGoalSuccess (AgentCompleted "done") gsActive `shouldBe` False
      isHeadlessGoalSuccess (AgentCompleted "done") gsFailed `shouldBe` False
      isHeadlessGoalSuccess (AgentCompleted "done") gsAchieved `shouldBe` True

    it "is non-zero when agent itself failed even if goal was marked achieved" $ do
      let gsAchieved = (initialGoalState "unicorn.txt exists") { gsStatus = GoalAchieved }
      resolveHeadlessExitCode (AgentFailed "err") (Just gsAchieved) `shouldBe` ExitFailure 1
      isHeadlessGoalSuccess (AgentFailed "err") gsAchieved `shouldBe` False

    it "exits zero for normal agent completion without goal" $ do
      resolveHeadlessExitCode (AgentCompleted "done") Nothing `shouldBe` ExitSuccess

    it "exits non-zero for normal agent failure without goal" $ do
      resolveHeadlessExitCode (AgentFailed "err") Nothing `shouldBe` ExitFailure 1

  describe "run outcome classification (Issue #232)" $ do
    let goal status = (initialGoalState "unicorn.txt exists")
          { gsStatus = status, gsLastReason = Just "unicorn.txt is missing" }

    it "succeeds for a completed run without a goal or with an achieved goal" $ do
      runOutcome (AgentCompleted "done") Nothing `shouldBe` RunSucceeded "done"
      runOutcome (AgentCompleted "done") (Just (goal GoalAchieved)) `shouldBe` RunSucceeded "done"

    it "fails with the evaluator's reason for a completed run whose goal was not achieved" $ do
      runOutcome (AgentCompleted "done") (Just (goal GoalFailed))
        `shouldBe` RunFailed (GoalNotMet "unicorn.txt is missing")
      runOutcome (AgentCompleted "done") (Just (goal GoalActive))
        `shouldBe` RunFailed (GoalNotMet "unicorn.txt is missing")

    it "stops, rather than succeeds, at the turn and budget limits" $ do
      runOutcome (AgentMaxTurnsReached 3) (Just (goal GoalAchieved)) `shouldBe` RunStopped (StopMaxTurns 3)
      runOutcome (AgentBudgetExceeded 0.6 0.5) Nothing `shouldBe` RunStopped (StopBudget 0.6 0.5)

    it "renders the same text for --print and the other front-ends" $ do
      let unmet = goal GoalFailed
      formatPrintGoalResult OutputText unmet (AgentCompleted "done")
        `shouldBe` renderRunOutcome (runOutcome (AgentCompleted "done") (Just unmet))
      formatPrintResult OutputText (AgentMaxTurnsReached 3)
        `shouldBe` renderRunOutcome (RunStopped (StopMaxTurns 3))
      renderRunOutcome (RunFailed (GoalNotMet "unicorn.txt is missing"))
        `shouldBe` "Goal not met: unicorn.txt is missing"

  describe "headless goal outcome and print formatting (Issue #223)" $ do
    it "renders Task completed. for GoalAchieved" $ do
      let gs = (initialGoalState "unicorn.txt exists") { gsStatus = GoalAchieved }
      formatHeadlessGoalOutcome gs (AgentCompleted "done") `shouldBe` "Task completed."

    it "renders Goal not met: <reason> instead of Task completed for unachieved goal" $ do
      let gs = (initialGoalState "unicorn.txt exists")
                 { gsStatus = GoalActive
                 , gsLastReason = Just "unicorn.txt is missing"
                 }
      formatHeadlessGoalOutcome gs (AgentCompleted "done")
        `shouldBe` "Goal not met: unicorn.txt is missing"

    it "formats --print text as Goal not met for unachieved goal" $ do
      let gs = (initialGoalState "unicorn.txt exists")
                 { gsStatus = GoalActive
                 , gsLastReason = Just "unicorn.txt is missing"
                 }
      formatPrintGoalResult OutputText gs (AgentCompleted "done")
        `shouldBe` "Goal not met: unicorn.txt is missing"

    it "formats --output-format json carrying goal status and error for unachieved goal" $ do
      let gs = (initialGoalState "unicorn.txt exists")
                 { gsStatus = GoalActive
                 , gsLastReason = Just "unicorn.txt is missing"
                 }
          out = formatPrintGoalResult OutputJson gs (AgentCompleted "unfinished")
          decoded = Aeson.decode (LBS.fromStrict (TE.encodeUtf8 out)) :: Maybe Aeson.Value
      case decoded of
        Just (Aeson.Object obj) -> do
          KM.lookup "status" obj `shouldBe` Just (Aeson.String "active")
          KM.lookup "goal_status" obj `shouldBe` Just (Aeson.String "active")
          KM.lookup "error" obj `shouldBe` Just (Aeson.String "Goal not met: unicorn.txt is missing")
          KM.lookup "reason" obj `shouldBe` Just (Aeson.String "unicorn.txt is missing")
          KM.lookup "answer" obj `shouldBe` Just (Aeson.String "unfinished")
        _ -> expectationFailure ("expected JSON Object, got " <> show decoded)

    it "formats --output-format json carrying goal status for achieved goal" $ do
      let gs = (initialGoalState "unicorn.txt exists") { gsStatus = GoalAchieved }
          out = formatPrintGoalResult OutputJson gs (AgentCompleted "created unicorn.txt")
          decoded = Aeson.decode (LBS.fromStrict (TE.encodeUtf8 out)) :: Maybe Aeson.Value
      case decoded of
        Just (Aeson.Object obj) -> do
          KM.lookup "status" obj `shouldBe` Just (Aeson.String "achieved")
          KM.lookup "goal_status" obj `shouldBe` Just (Aeson.String "achieved")
          KM.lookup "answer" obj `shouldBe` Just (Aeson.String "created unicorn.txt")
        _ -> expectationFailure ("expected JSON Object, got " <> show decoded)

  describe "goal commands" $ do
    it "recognizes only the complete command name" $ do
      parseGoalCommand "  /goal   " `shouldBe` Just GoalStatusQuery
      parseGoalCommand "/goals" `shouldBe` Nothing
    it "distinguishes a clear alias from a condition beginning with it" $ do
      parseGoalCommand "/goal\tCANCEL" `shouldBe` Just ClearGoal
      parseGoalCommand "/goal  stop the server " `shouldBe` Just (SetGoal "stop the server")
    it "counts supplementary characters the same way as Pi" $ do
      let condition = T.replicate 2000 "🦋"
      parseGoalCommand ("/goal " <> condition) `shouldBe` Just (SetGoal condition)
      parseGoalCommand ("/goal " <> condition <> "!") `shouldBe`
        Just (InvalidGoal "Goal condition is limited to 4000 characters (got 4001)")

  describe "validateProviderOptions" $ do
    let agyCaps = providerCapabilities InterfaceAntigravity
        openRouterCaps = providerCapabilities InterfaceOpenRouter
        compatCaps = providerCapabilities InterfaceOpenAICompatible
        chatgptCaps = providerCapabilities InterfaceChatGPT
        sampleRule = PermissionRule RuleAllow (Just "bash") Nothing
        sampleHook = HookHandler (HookCommand "true") Nothing False

    it "rejects every unsupported CLI flag and Hach-owned setting for Antigravity" $ do
      let rejects opts settings needle = case validateProviderOptions agyCaps opts settings of
            Left err -> err `shouldContain` needle
            Right () -> expectationFailure ("Expected rejection containing " <> show needle)
      rejects defaultCliOptions { optBaseUrl = Just "http://localhost:8080/v1" } defaultSettings "--base-url"
      rejects defaultCliOptions { optMaxBudgetUsd = Just 1.0 } defaultSettings "--max-budget-usd"
      rejects defaultCliOptions defaultSettings { setMaxBudgetUsd = Just 1.0 } "max_budget_usd"
      rejects defaultCliOptions { optAutoCompactLimit = Just 10000 } defaultSettings "--autocompact"
      rejects defaultCliOptions defaultSettings { setAutoCompactLimit = Just 10000 } "auto_compact_limit"
      rejects defaultCliOptions { optToolProfile = Just Slimline } defaultSettings "--slimline"
      rejects defaultCliOptions { optToolProfile = Just StandardTools } defaultSettings "--extended"
      rejects defaultCliOptions { optAppendSystemPrompt = Just "extra" } defaultSettings "--append-system-prompt"
      rejects defaultCliOptions { optAddDir = ["/tmp"] } defaultSettings "--add-dir"
      rejects defaultCliOptions defaultSettings { setWorkingDirs = ["/tmp"] } "working_directories"
      rejects defaultCliOptions { optMaxTurns = Just 3 } defaultSettings "--max-turns"
      rejects defaultCliOptions { optEffort = Just (Just EffortHigh) } defaultSettings "--effort"
      rejects defaultCliOptions { optEffort = Just Nothing } defaultSettings "--effort"
      rejects defaultCliOptions defaultSettings { setEffortLevel = Just "high" } "effort_level"
      rejects defaultCliOptions { optPermissionMode = Just ModePlan } defaultSettings "--permission-mode plan"
      rejects defaultCliOptions defaultSettings { setPermissionMode = Just ModePlan } "permission_mode=\"plan\""
      rejects defaultCliOptions defaultSettings { setPermissionRules = [sampleRule] } "permission_rules"
      rejects defaultCliOptions defaultSettings { setHooks = Map.singleton HookPreToolUse [sampleHook] } "hooks"

    it "allows supported permission modes and empty hook maps for Antigravity" $ do
      forM_ [ModeDefault, ModeAcceptEdits, ModeDontAsk, ModeAuto, ModeBypassPermissions] $ \mode ->
        validateProviderOptions agyCaps defaultCliOptions { optPermissionMode = Just mode } defaultSettings
          `shouldBe` Right ()
      validateProviderOptions agyCaps defaultCliOptions { optDangerouslySkipPerms = True }
        defaultSettings { setHooks = Map.singleton HookPreToolUse [] }
        `shouldBe` Right ()

    it "allows standard options on Hach-owned providers and checks ChatGPT base URL" $ do
      let fullOpts = defaultCliOptions
            { optBaseUrl = Just "http://localhost:8080/v1"
            , optMaxBudgetUsd = Just 2.0
            , optAutoCompactLimit = Just 50000
            , optToolProfile = Just Slimline
            , optAppendSystemPrompt = Just "be concise"
            , optAddDir = ["/tmp"]
            , optMaxTurns = Just 5
            , optPermissionMode = Just ModePlan
            }
          fullSettings = defaultSettings
            { setMaxBudgetUsd = Just 2.0
            , setAutoCompactLimit = Just 50000
            , setWorkingDirs = ["/tmp"]
            , setPermissionMode = Just ModePlan
            , setPermissionRules = [sampleRule]
            , setHooks = Map.singleton HookPreToolUse [sampleHook]
            }
      validateProviderOptions openRouterCaps fullOpts fullSettings `shouldBe` Right ()
      validateProviderOptions compatCaps fullOpts fullSettings `shouldBe` Right ()
      validateProviderOptions chatgptCaps fullOpts { optBaseUrl = Nothing } fullSettings `shouldBe` Right ()
      validateProviderOptions chatgptCaps fullOpts fullSettings `shouldSatisfy` isLeft
