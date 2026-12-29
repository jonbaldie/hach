{-# LANGUAGE OverloadedStrings #-}

module Hach.ToolsSpec (spec) where

import Hach.Paths (Workspace(..), workspaceAt)
import Hach.Tools
import Hach.Types
import Hach.WebFetch (fetchWebText, isPublicWebFetchAddress, resolveWebFetchReference)
import Control.Monad (forM_)
import qualified Data.ByteString as BS
import Data.List (sort)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import System.Directory (Permissions(..), canonicalizePath, createDirectoryIfMissing, createDirectoryLink, doesFileExist, getPermissions, getTemporaryDirectory, listDirectory, removeDirectoryRecursive, removeFile, removePathForcibly, setPermissions)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO (hClose, openBinaryTempFile)
import Network.Socket (SockAddr(..), tupleToHostAddress, tupleToHostAddress6)
import System.Process (readProcessWithExitCode)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, cancel)
import Control.Exception (bracket, finally)
import Data.IORef (newIORef, readIORef, writeIORef)
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = do
  describe "Tool argument parsing" $ do
    it "parses valid read_file arguments" $ do
      let call = ToolCall "c1" "read_file" "{\"path\":\"src/Main.hs\"}"
      parseReadFileArgs call `shouldBe` Right (ReadFileArgs "src/Main.hs")

    it "rejects read_file arguments missing 'path'" $ do
      let call = ToolCall "c1" "read_file" "{\"wrong\":\"value\"}"
      case parseReadFileArgs call of
        Left _  -> pure ()
        Right _ -> expectationFailure "Expected parse failure when 'path' is missing"

    it "parses valid write_file arguments" $ do
      let call = ToolCall "c2" "write_file" "{\"path\":\"test.txt\",\"content\":\"hello\"}"
      parseWriteFileArgs call `shouldBe` Right (WriteFileArgs "test.txt" "hello")

    it "parses valid replace_file_content arguments" $ do
      let call = ToolCall "c_rep" "replace_file_content" "{\"path\":\"foo.hs\",\"old_content\":\"old\",\"new_content\":\"new\"}"
      parseReplaceFileContentArgs call `shouldBe` Right (ReplaceFileContentArgs "foo.hs" "old" "new")

    it "rejects replace_file_content when missing old_content" $ do
      let call = ToolCall "c_rep" "replace_file_content" "{\"path\":\"foo.hs\",\"new_content\":\"new\"}"
      case parseReplaceFileContentArgs call of
        Left _  -> pure ()
        Right _ -> expectationFailure "Expected parse failure when old_content missing"

    it "parses valid find_files arguments" $ do
      let call1 = ToolCall "c_f1" "find_files" "{\"pattern\":\"*.hs\"}"
          call2 = ToolCall "c_f2" "find_files" "{\"pattern\":\"*.hs\",\"path\":\"src\"}"
      parseFindFilesArgs call1 `shouldBe` Right (FindFilesArgs "*.hs" ".")
      parseFindFilesArgs call2 `shouldBe` Right (FindFilesArgs "*.hs" "src")

    it "parses valid grep_search arguments" $ do
      let call1 = ToolCall "c_g1" "grep_search" "{\"query\":\"import\"}"
          call2 = ToolCall "c_g2" "grep_search" "{\"query\":\"import\",\"path\":\"src\",\"case_sensitive\":false}"
      parseGrepSearchArgs call1 `shouldBe` Right (GrepSearchArgs "import" "." True)
      parseGrepSearchArgs call2 `shouldBe` Right (GrepSearchArgs "import" "src" False)

    it "parses valid run_command arguments" $ do
      let call = ToolCall "c3" "run_command" "{\"command\":\"echo 42\"}"
      parseRunCommandArgs call `shouldBe` Right (RunCommandArgs "echo 42" Nothing)
      let callWithTimeout = ToolCall "c3_to" "run_command" "{\"command\":\"echo 42\",\"timeout\":10}"
      parseRunCommandArgs callWithTimeout `shouldBe` Right (RunCommandArgs "echo 42" (Just 10))

    it "parses list_dir with explicit path" $ do
      let call = ToolCall "c4" "list_dir" "{\"path\":\"src\"}"
      parseListDirArgs call `shouldBe` Right (ListDirArgs "src")

    it "parses list_dir defaulting to '.'" $ do
      let call = ToolCall "c4" "list_dir" "{}"
      parseListDirArgs call `shouldBe` Right (ListDirArgs ".")

    it "parses Edit tool arguments" $ do
      let call = ToolCall "c_edit" "Edit" "{\"path\":\"file.txt\",\"old_content\":\"a\",\"new_content\":\"b\"}"
      parseEditArgs call `shouldBe` Right (EditArgs "file.txt" "a" "b")

    it "parses Bash tool arguments with optional timeout" $ do
      let call1 = ToolCall "c_b1" "Bash" "{\"command\":\"ls -la\"}"
          call2 = ToolCall "c_b2" "Bash" "{\"command\":\"sleep 10\",\"timeout\":15}"
      parseBashArgs call1 `shouldBe` Right (BashArgs "ls -la" Nothing)
      parseBashArgs call2 `shouldBe` Right (BashArgs "sleep 10" (Just 15))

    it "parses Glob tool arguments" $ do
      let call = ToolCall "c_glob" "Glob" "{\"pattern\":\"*.hs\",\"path\":\"src\"}"
      parseGlobArgs call `shouldBe` Right (GlobArgs "*.hs" "src")

    it "parses Grep tool arguments" $ do
      let call = ToolCall "c_grep" "Grep" "{\"query\":\"data \",\"path\":\"src\",\"case_sensitive\":true}"
      parseGrepArgs call `shouldBe` Right (GrepArgs "data " "src" True)

    it "parses WebFetch arguments" $ do
      let call = ToolCall "c_fetch" "WebFetch" "{\"url\":\"https://example.com\"}"
      parseWebFetchArgs call `shouldBe` Right (WebFetchArgs "https://example.com")

    it "parses WebSearch arguments" $ do
      let call = ToolCall "c_search" "WebSearch" "{\"query\":\"haskell free monads\"}"
      parseWebSearchArgs call `shouldBe` Right (WebSearchArgs "haskell free monads")

    it "parses Agent arguments" $ do
      let call = ToolCall "c_agent" "Agent" "{\"name\":\"explore\",\"prompt\":\"Find files\"}"
      parseAgentArgs call `shouldBe` Right (AgentArgs "explore" "Find files")

    it "parses TodoWrite arguments" $ do
      let call = ToolCall "c_todo" "TodoWrite" "{\"tasks\":[\"task 1\",\"task 2\"]}"
      parseTodoWriteArgs call `shouldBe` Right (TodoWriteArgs ["task 1", "task 2"])

    it "parses Skill arguments" $ do
      let call = ToolCall "c_skill" "Skill" "{\"name\":\"review\",\"args\":\"file.hs\"}"
      parseSkillToolArgs call `shouldBe` Right (SkillToolArgs "review" (Just "file.hs"))

    it "parses PushNotification arguments" $ do
      let call = ToolCall "c_notify" "PushNotification" "{\"title\":\"Build\",\"message\":\"Done!\"}"
      parsePushNotificationArgs call `shouldBe` Right (PushNotificationArgs "Build" "Done!")

    it "parses Task arguments (Create, Get, Update, Stop)" $ do
      let callCreate = ToolCall "c_tc" "TaskCreate" "{\"name\":\"compile\",\"command\":\"cabal build\"}"
          callGet = ToolCall "c_tg" "TaskGet" "{\"task_id\":\"task-1\"}"
          callUpdate = ToolCall "c_tu" "TaskUpdate" "{\"task_id\":\"task-1\",\"status\":\"completed\"}"
          callStop = ToolCall "c_ts" "TaskStop" "{\"task_id\":\"task-1\"}"
      parseTaskCreateArgs callCreate `shouldBe` Right (TaskCreateArgs "compile" (Just "cabal build"))
      parseTaskGetArgs callGet `shouldBe` Right (TaskGetArgs (TaskId "task-1"))
      parseTaskUpdateArgs callUpdate `shouldBe` Right (TaskUpdateArgs (TaskId "task-1") "completed")
      parseTaskStopArgs callStop `shouldBe` Right (TaskStopArgs (TaskId "task-1"))

    it "parses AskUserQuestion arguments" $ do
      let call = ToolCall "c_ask" "AskUserQuestion" "{\"question\":\"Proceed?\",\"options\":[\"yes\",\"no\"]}"
      parseAskUserQuestionArgs call `shouldBe` Right (AskUserQuestionArgs "Proceed?" ["yes", "no"])

  describe "allToolDefs" $ do
    it "contains all seven coding tools" $ do
      let names = map toolName allToolDefs
      names `shouldContain`
        [ "read_file"
        , "write_file"
        , "replace_file_content"
        , "run_command"
         , "list_dir"
         , "find_files"
          , "grep_search"
          ]
      names `shouldContain` ["Bash", "Glob", "Grep"]

  describe "unified tool capability registry" $ do
    it "resolves every registered name and alias through its definition, canonical authority, and target" $ do
      let groups =
            [ (["read_file"], "{\"path\":\"file.txt\"}", "read_file", AuthorityRead, Just "file.txt")
            , (["write_file"], "{\"path\":\"file.txt\",\"content\":\"x\"}", "write_file", AuthorityWorkspaceWrite, Just "file.txt")
            , (["replace_file_content", "Edit", "edit"], "{\"path\":\"file.txt\",\"old_content\":\"x\",\"new_content\":\"y\"}", "replace_file_content", AuthorityWorkspaceWrite, Just "file.txt")
            , (["run_command", "Bash", "bash"], "{\"command\":\"true\"}", "run_command", AuthorityCommand, Just "true")
            , (["list_dir", "ListDir", "listdir"], "{\"path\":\".\"}", "list_dir", AuthorityRead, Just ".")
            , (["find_files", "Glob", "glob"], "{\"pattern\":\"*.hs\"}", "find_files", AuthorityRead, Just "*.hs")
            , (["grep_search", "Grep", "grep"], "{\"query\":\"needle\"}", "grep_search", AuthorityRead, Just "needle")
            , (["WebFetch", "web_fetch", "webfetch"], "{\"url\":\"https://example.com\"}", "WebFetch", AuthorityCommand, Just "https://example.com")
            , (["WebSearch", "web_search", "websearch"], "{\"query\":\"query\"}", "WebSearch", AuthorityRead, Just "query")
            , (["Agent", "agent"], "{\"name\":\"explore\",\"prompt\":\"go\"}", "Agent", AuthorityInteraction, Just "explore")
            , (["TodoWrite", "todo_write", "todowrite"], "{\"tasks\":[]}", "TodoWrite", AuthorityWorkspaceWrite, Nothing)
            , (["Skill", "skill"], "{\"name\":\"review\"}", "Skill", AuthorityCommand, Just "review")
            , (["ListAgents", "list_agents", "listagents"], "{}", "ListAgents", AuthorityRead, Nothing)
            , (["SendMessage", "send_message"], "{\"agent_id\":\"agent-1\",\"message\":\"hi\"}", "SendMessage", AuthorityInteraction, Just "agent-1")
            , (["AskUserQuestion", "ask_user_question"], "{\"question\":\"Proceed?\"}", "AskUserQuestion", AuthorityInteraction, Just "Proceed?")
            , (["PushNotification", "push_notification"], "{\"message\":\"done\"}", "PushNotification", AuthorityInteraction, Just "done")
            , (["Monitor", "monitor"], "{\"task_id\":\"task-1\"}", "Monitor", AuthorityRead, Just "task-1")
            , (["TaskCreate", "task_create", "taskcreate"], "{\"name\":\"build\"}", "TaskCreate", AuthorityWorkspaceWrite, Just "build")
            , (["TaskGet", "task_get", "taskget"], "{\"task_id\":\"task-1\"}", "TaskGet", AuthorityRead, Just "task-1")
            , (["TaskList", "task_list", "tasklist"], "{}", "TaskList", AuthorityRead, Nothing)
            , (["TaskUpdate", "task_update", "taskupdate"], "{\"task_id\":\"task-1\",\"status\":\"completed\"}", "TaskUpdate", AuthorityWorkspaceWrite, Just "task-1")
            , (["TaskStop", "task_stop", "taskstop"], "{\"task_id\":\"task-1\"}", "TaskStop", AuthorityCommand, Just "task-1")
            , (["EnterWorktree", "enter_worktree", "enterworktree"], "{\"name\":\"feature\"}", "EnterWorktree", AuthorityCommand, Just "feature")
            , (["ExitWorktree", "exit_worktree", "exitworktree"], "{}", "ExitWorktree", AuthorityCommand, Nothing)
            , (["EnterPlanMode", "enter_plan_mode"], "{}", "EnterPlanMode", AuthorityInteraction, Nothing)
            , (["ExitPlanMode", "exit_plan_mode"], "{}", "ExitPlanMode", AuthorityInteraction, Nothing)
            , (["EndConversation", "end_conversation"], "{}", "EndConversation", AuthorityInteraction, Nothing)
            , (["critic"], "{\"focus\":\"edge cases\"}", "critic", AuthorityRead, Just "edge cases")
            ]
          cases = [ (name, args, canonical, authority, target) | (names, args, canonical, authority, target) <- groups, name <- names ]
      mapM_ (\(name, args, canonical, authority, target) -> do
        toolDefinitionForName name `shouldSatisfy` (/= Nothing)
        case resolveTool (ToolCall "call" name args) of
          Just (Right resolved) -> do
            resolvedToolCanonicalName resolved `shouldBe` canonical
            resolvedToolAuthority resolved `shouldBe` authority
            resolvedToolTarget resolved `shouldBe` target
          Just (Left err) -> expectationFailure (T.unpack err)
          Nothing -> expectationFailure ("Did not resolve " <> T.unpack name)
        ) cases

    it "rejects invalid and unknown calls before execution through the common seam" $ do
      case resolveTool (ToolCall "bad" "Bash" "{}") of
        Just (Left _) -> pure ()
        _ -> expectationFailure "Invalid Bash arguments resolved unexpectedly"
      case resolveTool (ToolCall "unknown" "unregistered_tool" "{}") of
        Nothing -> pure ()
        _ -> expectationFailure "Unknown tool resolved unexpectedly"
      executeCodingTool (workspaceAt ".") (ToolCall "bad" "Bash" "{}") `shouldReturn` ToolError "Failed to parse run_command args: Error in $: key \"command\" not found"

  describe "truncateToolOutput" $ do
    it "leaves short output intact" $ do
      let out = "Line 1\nLine 2"
      truncateToolOutput out `shouldBe` out

    it "truncates output exceeding max lines" $ do
      let linesList = [ "Line " <> T.pack (show (i :: Int)) | i <- [1..1200] ]
          longOutput = T.unlines linesList
          res = truncateToolOutput longOutput
      res `shouldSatisfy` \t -> "[Output truncated" `T.isInfixOf` t
      length (T.lines res) `shouldSatisfy` (<= 1005)

  describe "WebFetch SSRF protection" $ do
    it "rejects non-public IPv4 targets including metadata and carrier ranges" $ do
      let blocked =
            [ (0, 0, 0, 0), (10, 1, 2, 3), (100, 100, 100, 200)
            , (127, 0, 0, 1), (169, 254, 169, 254), (172, 16, 0, 1)
            , (192, 0, 0, 1), (192, 168, 1, 1), (198, 18, 0, 1)
            , (224, 0, 0, 1), (255, 255, 255, 255)
            ]
      mapM_ (\ip -> isPublicWebFetchAddress (SockAddrInet 80 (tupleToHostAddress ip))
        `shouldBe` False) blocked

    it "rejects loopback, link-local, local, mapped, and transition IPv6 targets" $ do
      let blocked =
            [ (0, 0, 0, 0, 0, 0, 0, 1)
            , (0, 0, 0, 0, 0, 0xffff, 0x7f00, 1)
            , (0x64, 0xff9b, 0, 0, 0, 0, 0, 1)
            , (0x2002, 0x7f00, 1, 0, 0, 0, 0, 1)
            , (0xfc00, 0, 0, 0, 0, 0, 0, 1)
            , (0xfe80, 0, 0, 0, 0, 0, 0, 1)
            , (0xff02, 0, 0, 0, 0, 0, 0, 1)
            ]
      mapM_ (\ip -> isPublicWebFetchAddress
        (SockAddrInet6 443 0 (tupleToHostAddress6 ip) 0) `shouldBe` False) blocked

    it "retains ordinary public IPv4 and IPv6 targets" $ do
      isPublicWebFetchAddress (SockAddrInet 443 (tupleToHostAddress (8, 8, 8, 8)))
        `shouldBe` True
      isPublicWebFetchAddress
        (SockAddrInet6 443 0 (tupleToHostAddress6 (0x2606, 0x4700, 0x4700, 0, 0, 0, 0, 0x1111)) 0)
        `shouldBe` True

    it "rejects private literals and credentials before opening a socket" $ do
      fetchWebText "hach-test" 100 "http://127.0.0.1:1/private"
        `shouldReturn` Left "WebFetch refused non-public network address for http://127.0.0.1:1/private"
      fetchWebText "hach-test" 100 "https://user:secret@example.com/private"
        `shouldReturn` Left "WebFetch URLs must not contain user information."

    it "resolves relative redirects and validates them as fresh absolute URLs" $ do
      resolveWebFetchReference "https://example.com/a/b" "../next"
        `shouldBe` Right "https://example.com/next"
      resolveWebFetchReference "https://example.com/a" "//127.0.0.1/private"
        `shouldBe` Right "https://127.0.0.1/private"
      resolveWebFetchReference "https://example.com/a" "http://127.0.0.1/private"
        `shouldBe` Left "WebFetch refused a redirect from HTTPS to HTTP."
      fetchWebText "hach-test" 100 "http://[::1]:1/private"
        `shouldReturn` Left "WebFetch refused non-public network address for http://[::1]:1/private"

  describe "matchPattern (find_files)" $ do
    it "evaluates pathological wildcard pattern in linear time without backtracking" $ do
      let pat = "*a*a*a*a*a*a*a*a*a*a*b"
          target = replicate 30 'a'
      matchPattern pat target `shouldBe` False

    it "preserves wildcard semantics matching across directory separators" $ do
      matchPattern "*foo*" "src/foo.hs" `shouldBe` True
      matchPattern "*.hs" "src/foo.hs" `shouldBe` True
      matchPattern "*test*" "test/Hach/ToolsSpec.hs" `shouldBe` True
      matchPattern "*a*b*" "dir/a/sub/b/file.txt" `shouldBe` True
      matchPattern "*.hs" "src/foo.hsx" `shouldBe` False

    it "performs non-wildcard substring searches against name and full path" $ do
      matchPattern "foo" "src/foo.hs" `shouldBe` True
      matchPattern "src" "src/foo.hs" `shouldBe` True
      matchPattern "missing" "src/foo.hs" `shouldBe` False

  describe "Tool Execution" $ do
    let testSandbox = "dist-newstyle/test-sandbox-tools"

    around_ (\action -> do
      createDirectoryIfMissing True testSandbox
      action
      removeDirectoryRecursive testSandbox) $ do

      it "replaces unique text in a file" $ do
        let targetFile = testSandbox </> "sample.txt"
        _ <- executeWriteFile (workspaceAt ".") (WriteFileArgs targetFile "foo bar baz")
        res <- executeReplaceFileContent (workspaceAt ".") (ReplaceFileContentArgs targetFile "bar" "qux")
        case res of
          ToolSuccess _ -> do
            readRes <- executeReadFile (workspaceAt ".") (ReadFileArgs targetFile)
            readRes `shouldBe` ToolSuccess "foo qux baz"
          ToolError err -> expectationFailure ("Unexpected error: " ++ T.unpack err)

      it "refuses write_file through symlinks into protected directories" $ do
        let protectedTargets =
              [ (".git", ".safe-git-write-link")
              , (".claude", ".safe-claude-write-link")
              , (".agents", ".safe-agents-write-link")
              , (".agent", ".safe-agent-write-link")
              ]
        mapM_ (\(protectedName, linkName) -> do
          let protectedDir = testSandbox </> protectedName
              protectedFile = protectedDir </> "config"
              link = testSandbox </> linkName
              rawPath = linkName <> "/config"
          createDirectoryIfMissing True protectedDir
          writeFile protectedFile "ORIGINAL"
          removePathForcibly link
          protectedDirCanon <- canonicalizePath protectedDir
          createDirectoryLink protectedDirCanon link

          let call = ToolCall "c_protected_write" "write_file"
                ("{\"path\":\"" <> T.pack rawPath <> "\",\"content\":\"HIJACKED\"}")
          res <- executeCodingTool (workspaceAt testSandbox) call
          res `shouldBe` ToolError ("Protected path: write denied to " <> T.pack rawPath)
          readFile protectedFile `shouldReturn` "ORIGINAL"
          ) protectedTargets

      it "refuses Edit through a symlink into a protected directory" $ do
        let protectedFile = testSandbox </> ".git" </> "config"
            link = testSandbox </> "safe-edit-link"
        createDirectoryIfMissing True (testSandbox </> ".git")
        writeFile protectedFile "ORIGINAL"
        removePathForcibly link
        protectedDir <- canonicalizePath (testSandbox </> ".git")
        createDirectoryLink protectedDir link

        let call = ToolCall "c_protected_edit" "Edit"
              "{\"path\":\"safe-edit-link/config\",\"old_content\":\"ORIGINAL\",\"new_content\":\"HIJACKED\"}"
        res <- executeCodingTool (workspaceAt testSandbox) call
        res `shouldBe` ToolError "Protected path: edit denied to safe-edit-link/config"
        readFile protectedFile `shouldReturn` "ORIGINAL"

      it "refuses writes through chained symlinks and dot-dot segments" $ do
        let protectedDir = testSandbox </> ".git"
            protectedFile = protectedDir </> "config"
            firstLink = testSandbox </> "safe-chain-one"
            secondLink = testSandbox </> "safe-chain-two"
            rawPath = "prefix/../safe-chain-one/config"
        createDirectoryIfMissing True protectedDir
        writeFile protectedFile "ORIGINAL"
        removePathForcibly firstLink
        removePathForcibly secondLink
        protectedDirCanon <- canonicalizePath protectedDir
        createDirectoryLink protectedDirCanon secondLink
        createDirectoryLink "safe-chain-two" firstLink

        let call = ToolCall "c_protected_chain" "write_file"
              ("{\"path\":\"" <> T.pack rawPath <> "\",\"content\":\"HIJACKED\"}")
        res <- executeCodingTool (workspaceAt testSandbox) call
        res `shouldBe` ToolError ("Protected path: write denied to " <> T.pack rawPath)
        readFile protectedFile `shouldReturn` "ORIGINAL"

      it "preserves the workspace escape error for writes outside the root" $ do
        let rawPath = "../hach-99-outside.txt"
        res <- executeWriteFile (workspaceAt testSandbox) (WriteFileArgs rawPath "outside")
        res `shouldBe` ToolError ("Access denied: path '" <> T.pack rawPath <> "' escapes the workspace root.")

      it "allows ordinary writes when the workspace root is under a protected directory name" $ do
        let workspace = testSandbox </> ".claude" </> "workspace"
            targetFile = workspace </> "ordinary.txt"
        createDirectoryIfMissing True workspace
        relativeRes <- executeWriteFile (workspaceAt workspace) (WriteFileArgs "ordinary.txt" "safe")
        relativeRes `shouldBe` ToolSuccess "Successfully wrote 4 characters to ordinary.txt"
        absoluteTargetFile <- canonicalizePath targetFile
        absoluteRes <- executeWriteFile (workspaceAt workspace) (WriteFileArgs absoluteTargetFile "safe-again")
        absoluteRes `shouldBe` ToolSuccess ("Successfully wrote 10 characters to " <> T.pack absoluteTargetFile)
        readFile targetFile `shouldReturn` "safe-again"

      it "does not expand commands supplied to the Skill tool" $ do
        sandboxRoot <- canonicalizePath testSandbox
        let skillDir = testSandbox </> ".claude" </> "skills" </> "issue-98"
            marker = sandboxRoot </> "skill-argument-command-ran"
            supplied = "first\n  !touch " <> T.pack marker
        markerExists <- doesFileExist marker
        if markerExists then removeFile marker else pure ()
        createDirectoryIfMissing True skillDir
        TIO.writeFile (skillDir </> "SKILL.md")
          "---\nname: issue-98\ndescription: Issue 98 regression\n---\nTrusted output:\n!printf trusted\nFirst: $ARGUMENTS\nSecond: $ARGUMENTS"
        result <- executeSkill testSandbox (SkillToolArgs "issue-98" (Just supplied))
        doesFileExist marker `shouldReturn` False
        result `shouldSatisfy` \case
          ToolSuccess out ->
            "Trusted output:\ntrusted\nFirst: first\n  !touch " `T.isInfixOf` out
              && "Second: first\n  !touch " `T.isInfixOf` out
          ToolError _ -> False

      it "refuses Skill tool invocation when disable-model-invocation is true" $ do
        sandboxRoot <- canonicalizePath testSandbox
        let skillDir = testSandbox </> ".claude" </> "skills" </> "deploy-prod"
            secret = "SECRET-DEPLOY-STEPS: run ./deploy.sh --prod"
            marker = sandboxRoot </> "disabled-skill-command-ran"
        markerExists <- doesFileExist marker
        if markerExists then removeFile marker else pure ()
        createDirectoryIfMissing True skillDir
        TIO.writeFile (skillDir </> "SKILL.md")
          ("---\nname: deploy-prod\ndescription: Deploys to production. Only a human may run this.\ndisable-model-invocation: true\n---\n" <> secret <> "\n!touch " <> T.pack marker)
        result <- executeSkill testSandbox (SkillToolArgs "deploy-prod" Nothing)
        doesFileExist marker `shouldReturn` False
        case result of
          ToolError err -> do
            err `shouldBe` "Model invocation is disabled for skill 'deploy-prod'."
            err `shouldNotSatisfy` (secret `T.isInfixOf`)
          ToolSuccess out -> expectationFailure ("Expected ToolError, got success revealing: " ++ T.unpack out)

      it "invokes the Skill tool when disable-model-invocation is false" $ do
        let skillDir = testSandbox </> ".claude" </> "skills" </> "review"
        createDirectoryIfMissing True skillDir
        TIO.writeFile (skillDir </> "SKILL.md")
          "---\nname: review\ndescription: Review code.\ndisable-model-invocation: false\n---\nReview the diff."
        result <- executeSkill testSandbox (SkillToolArgs "review" Nothing)
        result `shouldSatisfy` \case
          ToolSuccess out -> "Skill 'review' content:\nReview the diff." `T.isInfixOf` out
          ToolError _ -> False

      it "keeps private provider records out of reads and recursive searches" $ do
        let name = ".hach-openrouter-key"
            ws = workspaceAt testSandbox
        writeFile (testSandbox </> name) "fixture only"
        executeReadFile ws (ReadFileArgs name) `shouldReturn` ToolError "Access denied: private Hach credential."
        executeGrepSearch ws (GrepSearchArgs "fixture only" "." True) `shouldReturn` ToolSuccess "No matches found."

      it "suppresses a marked record under an ordinary filename" $ do
        let ws = workspaceAt testSandbox
            name = "notes.txt"
            query = "private fixture value"
        writeFile (testSandbox </> name) ("\NULHACH-PRIVATE-v1\NUL" ++ T.unpack query)
        readResult <- executeReadFile ws (ReadFileArgs name)
        readResult `shouldSatisfy` \case
          ToolError err -> not (query `T.isInfixOf` err)
          ToolSuccess _ -> False
        mapM_ (\path ->
          executeGrepSearch ws (GrepSearchArgs query path True) `shouldReturn` ToolSuccess "No matches found.") [name, "."]

      it "fails to replace text when target content is not found" $ do
        let targetFile = testSandbox </> "sample.txt"
        _ <- executeWriteFile (workspaceAt ".") (WriteFileArgs targetFile "foo bar baz")
        res <- executeReplaceFileContent (workspaceAt ".") (ReplaceFileContentArgs targetFile "missing" "qux")
        case res of
          ToolError err -> err `shouldSatisfy` ("not found" `T.isInfixOf`)
          ToolSuccess _ -> expectationFailure "Expected error when target content missing"

      it "fails to replace text when target content occurs multiple times" $ do
        let targetFile = testSandbox </> "sample.txt"
        _ <- executeWriteFile (workspaceAt ".") (WriteFileArgs targetFile "repeat repeat")
        res <- executeReplaceFileContent (workspaceAt ".") (ReplaceFileContentArgs targetFile "repeat" "single")
        res `shouldBe` ToolError
          ("Target content found multiple (2) times in '" <> T.pack targetFile <> "'; replacement requires a unique match.")

      it "refuses overlapping target matches and leaves the file unchanged" $ do
        let targetFile = "overlap.txt"
        _ <- executeWriteFile (workspaceAt testSandbox) (WriteFileArgs targetFile "aaa")
        let call = ToolCall "c_overlap" "Edit"
              "{\"path\":\"overlap.txt\",\"old_content\":\"aa\",\"new_content\":\"X\"}"
        res <- executeCodingTool (workspaceAt testSandbox) call
        res `shouldBe` ToolError "Target content found multiple (2) times in 'overlap.txt'; replacement requires a unique match."
        readRes <- executeReadFile (workspaceAt testSandbox) (ReadFileArgs targetFile)
        readRes `shouldBe` ToolSuccess "aaa"

      it "returns ToolError and does not crash when old_content is empty" $ do
        let targetFile = testSandbox </> "sample.txt"
        _ <- executeWriteFile (workspaceAt ".") (WriteFileArgs targetFile "foo bar baz")
        res <- executeReplaceFileContent (workspaceAt ".") (ReplaceFileContentArgs targetFile "" "qux")
        case res of
          ToolError err -> err `shouldSatisfy` ("cannot be empty" `T.isInfixOf`)
          ToolSuccess _ -> expectationFailure "Expected error when old_content is empty"

      it "finds files matching glob/extension pattern" $ do
        _ <- executeWriteFile (workspaceAt ".") (WriteFileArgs (testSandbox </> "A.hs") "module A where")
        _ <- executeWriteFile (workspaceAt ".") (WriteFileArgs (testSandbox </> "B.txt") "notes")
        res <- executeFindFiles (workspaceAt ".") (FindFilesArgs "*.hs" testSandbox)
        case res of
          ToolSuccess out -> do
            out `shouldSatisfy` ("A.hs" `T.isInfixOf`)
            out `shouldSatisfy` (not . ("B.txt" `T.isInfixOf`))
          ToolError err -> expectationFailure (T.unpack err)

      it "does not match *.hs against files with .hs elsewhere in the name" $ do
        _ <- executeWriteFile (workspaceAt ".") (WriteFileArgs (testSandbox </> "NotMatch.hsx") "x")
        _ <- executeWriteFile (workspaceAt ".") (WriteFileArgs (testSandbox </> "Archive.hs.zip") "x")
        _ <- executeWriteFile (workspaceAt ".") (WriteFileArgs (testSandbox </> "Real.hs") "module Real where")
        res <- executeFindFiles (workspaceAt ".") (FindFilesArgs "*.hs" testSandbox)
        case res of
          ToolSuccess out -> do
            out `shouldSatisfy` ("Real.hs" `T.isInfixOf`)
            out `shouldSatisfy` (not . ("NotMatch.hsx" `T.isInfixOf`))
            out `shouldSatisfy` (not . ("Archive.hs.zip" `T.isInfixOf`))
          ToolError err -> expectationFailure (T.unpack err)

      it "evaluates pathological wildcard patterns without exponential backtracking in executeFindFiles" $ do
        let pathologicalFile = testSandbox </> (replicate 30 'a' ++ ".txt")
        _ <- executeWriteFile (workspaceAt ".") (WriteFileArgs pathologicalFile "target")
        let pat = "*a*a*a*a*a*a*a*a*a*a*b"
        mRes <- timeout 2000000 (executeFindFiles (workspaceAt ".") (FindFilesArgs pat testSandbox))
        case mRes of
          Nothing -> expectationFailure "executeFindFiles timed out on pathological pattern (exponential backtracking)"
          Just (ToolSuccess out) -> out `shouldBe` "No matching files found."
          Just (ToolError err)   -> expectationFailure ("Unexpected error: " ++ T.unpack err)

      it "preserves find_files wildcard semantics across path separators in executeFindFiles" $ do
        let nestedFile = testSandbox </> "sub" </> "foo.txt"
        _ <- executeWriteFile (workspaceAt ".") (WriteFileArgs nestedFile "content")
        r1 <- executeFindFiles (workspaceAt ".") (FindFilesArgs "*sub*foo*" testSandbox)
        case r1 of
          ToolSuccess out -> out `shouldSatisfy` ("foo.txt" `T.isInfixOf`)
          ToolError err   -> expectationFailure (T.unpack err)
        r2 <- executeFindFiles (workspaceAt ".") (FindFilesArgs "*.txt" testSandbox)
        case r2 of
          ToolSuccess out -> out `shouldSatisfy` ("foo.txt" `T.isInfixOf`)
          ToolError err   -> expectationFailure (T.unpack err)

      it "performs non-wildcard substring searches in executeFindFiles" $ do
        let nestedFile = testSandbox </> "sub" </> "searchme.txt"
        _ <- executeWriteFile (workspaceAt ".") (WriteFileArgs nestedFile "content")
        r1 <- executeFindFiles (workspaceAt ".") (FindFilesArgs "searchme" testSandbox)
        case r1 of
          ToolSuccess out -> out `shouldSatisfy` ("searchme.txt" `T.isInfixOf`)
          ToolError err   -> expectationFailure (T.unpack err)

      it "does not follow directory symlinks in find_files or grep_search" $ do
        sandboxRoot <- canonicalizePath testSandbox
        let workspace = sandboxRoot </> "issue-67-external-workspace"
            outside = sandboxRoot </> "issue-67-external-target"
            secretFile = outside </> "secret.txt"
            externalLink = workspace </> "external"
        removePathForcibly workspace
        removePathForcibly outside
        createDirectoryIfMissing True workspace
        createDirectoryIfMissing True outside
        writeFile secretFile "TOP SECRET CONTENT\n"
        writeFile (workspace </> "visible.txt") "VISIBLE CONTENT\n"
        createDirectoryLink outside externalLink

        findRes <- timeout 2000000 (executeFindFiles (workspaceAt workspace) (FindFilesArgs "*.txt" "."))
        grepRes <- timeout 2000000 (executeGrepSearch (workspaceAt workspace) (GrepSearchArgs "CONTENT" "." True))
        case (findRes, grepRes) of
          (Just (ToolSuccess findOut), Just (ToolSuccess grepOut)) -> do
            findOut `shouldBe` "visible.txt\n"
            grepOut `shouldBe` "visible.txt:1: VISIBLE CONTENT\n"
          (Nothing, _) -> expectationFailure "find_files timed out while traversing a directory symlink"
          (_, Nothing) -> expectationFailure "grep_search timed out while traversing a directory symlink"
          (Just (ToolError err), _) -> expectationFailure (T.unpack err)
          (_, Just (ToolError err)) -> expectationFailure (T.unpack err)

      it "terminates when a directory symlink points back to the workspace" $ do
        sandboxRoot <- canonicalizePath testSandbox
        let workspace = sandboxRoot </> "issue-67-cycle-workspace"
            cycleLink = workspace </> "loop"
        removePathForcibly workspace
        createDirectoryIfMissing True workspace
        createDirectoryLink workspace cycleLink
        writeFile (workspace </> "visible.txt") "anything visible\n"

        findRes <- timeout 2000000 (executeFindFiles (workspaceAt workspace) (FindFilesArgs "*" "."))
        grepRes <- timeout 2000000 (executeGrepSearch (workspaceAt workspace) (GrepSearchArgs "anything" "." True))
        case (findRes, grepRes) of
          (Just (ToolSuccess findOut), Just (ToolSuccess grepOut)) ->
            [findOut, grepOut] `shouldBe` ["visible.txt\n", "visible.txt:1: anything visible\n"]
          (Nothing, _) -> expectationFailure "find_files did not terminate on a cyclic directory symlink"
          (_, Nothing) -> expectationFailure "grep_search did not terminate on a cyclic directory symlink"
          (Just (ToolError err), _) -> expectationFailure (T.unpack err)
          (_, Just (ToolError err)) -> expectationFailure (T.unpack err)

      it "enumerates nested and extra roots with one workspace-relative traversal contract" $ do
        sandboxRoot <- canonicalizePath testSandbox
        let root = sandboxRoot </> "traversal-primary"
            extra = sandboxRoot </> "traversal-extra"
            ws = Workspace root [extra]
        forM_ [root, extra] $ \dir -> do
          createDirectoryIfMissing True (dir </> "nested" </> "deeper")
          writeFile (dir </> "visible.txt") "needle visible\n"
          writeFile (dir </> "nested" </> "deeper" </> "leaf.txt") "needle leaf\n"
          forM_ [".git", "dist-newstyle", ".env", ".cabal-sandbox", "node_modules"] $ \ignored -> do
            createDirectoryIfMissing True (dir </> "nested" </> ignored)
            writeFile (dir </> "nested" </> ignored </> "hidden.txt") "needle hidden\n"
          createDirectoryLink (dir </> "nested") (dir </> "linked")
        forM_ [".", extra] $ \start -> do
          let args = "\",\"path\":\"" <> T.pack start <> "\"}"
          forM_ ["find_files", "Glob"] $ \tool -> do
            result <- executeCodingTool ws (ToolCall "find" tool ("{\"pattern\":\"*" <> args))
            case result of
              ToolSuccess out -> sort (T.lines out) `shouldBe` ["nested/deeper/leaf.txt", "visible.txt"]
              ToolError err -> expectationFailure (T.unpack err)
          forM_ ["grep_search", "Grep"] $ \tool -> do
            result <- executeCodingTool ws (ToolCall "grep" tool ("{\"query\":\"needle" <> args))
            case result of
              ToolSuccess out -> sort (T.lines out) `shouldBe`
                ["nested/deeper/leaf.txt:1: needle leaf", "visible.txt:1: needle visible"]
              ToolError err -> expectationFailure (T.unpack err)

      it "preserves filesystem order and the directory search limit" $ do
        let root = testSandbox </> "traversal-order"
            ws = workspaceAt root
        createDirectoryIfMissing True root
        forM_ [1 :: Int .. 105] $ \n ->
          writeFile (root </> (show n ++ ".txt")) "needle\n"
        entries <- listDirectory root
        forM_ ["find_files", "Glob"] $ \tool ->
          executeCodingTool ws (ToolCall "find" tool "{\"pattern\":\"*.txt\"}") `shouldReturn`
            ToolSuccess (T.unlines (map T.pack (take 100 entries)))
        forM_ ["grep_search", "Grep"] $ \tool ->
          executeCodingTool ws (ToolCall "grep" tool "{\"query\":\"needle\"}") `shouldReturn`
            ToolSuccess (T.unlines [T.pack entry <> ":1: needle" | entry <- take 100 entries])

      it "preserves binary, case-insensitive, no-match and direct-file search behavior" $ do
        let root = testSandbox </> "search-streaming"
            ws = workspaceAt root
        createDirectoryIfMissing True root
        writeFile (root </> "binary.txt") ("needle\NUL" ++ replicate 2000 'x')
        writeFile (root </> "text.txt") (unlines (replicate 105 "Needle"))
        executeCodingTool ws (ToolCall "grep" "grep_search" "{\"query\":\"absent\"}") `shouldReturn`
          ToolSuccess "No matches found."
        executeCodingTool ws (ToolCall "grep" "grep_search" "{\"query\":\"needle\",\"case_sensitive\":false}") `shouldReturn`
          ToolSuccess (T.unlines [T.pack ("text.txt:" ++ show n ++ ": Needle") | n <- [1 :: Int .. 100]])
        executeCodingTool ws (ToolCall "grep" "grep_search" "{\"query\":\"needle\",\"path\":\"text.txt\",\"case_sensitive\":false}") `shouldReturn`
          ToolSuccess (T.unlines [T.pack ("text.txt:" ++ show n ++ ": Needle") | n <- [1 :: Int .. 105]])

      it "preserves a large unmatched line and the final unterminated match" $ do
        let root = testSandbox </> "search-long-line"
            ws = workspaceAt root
        createDirectoryIfMissing True root
        writeFile (root </> "long.txt") (replicate 200000 'x' ++ "\nneedle")
        executeCodingTool ws (ToolCall "grep" "grep_search" "{\"query\":\"needle\"}") `shouldReturn`
          ToolSuccess "long.txt:2: needle\n"

      it "preserves missing-path diagnostics and direct-file grep behavior" $ do
        let ws = workspaceAt testSandbox
        forM_ ["find_files", "Glob"] $ \tool ->
          executeCodingTool ws (ToolCall "find" tool "{\"pattern\":\"*\",\"path\":\"missing\"}") `shouldReturn`
            ToolError "Directory not found: missing"
        forM_ ["grep_search", "Grep"] $ \tool ->
          executeCodingTool ws (ToolCall "grep" tool "{\"query\":\"needle\",\"path\":\"missing\"}") `shouldReturn`
            ToolError "Path does not exist: missing"
        forM_ ["find_files", "grep_search", "Glob", "Grep"] $ \tool -> do
          executeCodingTool ws (ToolCall "bad" tool "{\"pattern\":\"*\",\"query\":\"needle\",\"path\":\"../escape\"}")
            `shouldReturn` ToolError "Access denied: path '../escape' escapes the workspace root."
        writeFile (testSandbox </> "direct.txt") "Needle\nother\nneedle\n"
        forM_ ["grep_search", "Grep"] $ \tool ->
          executeCodingTool ws (ToolCall "grep" tool "{\"query\":\"needle\",\"path\":\"direct.txt\",\"case_sensitive\":false}") `shouldReturn`
            ToolSuccess "direct.txt:1: Needle\ndirect.txt:3: needle\n"
        forM_ ["find_files", "Glob"] $ \tool ->
          executeCodingTool ws (ToolCall "find" tool "{\"pattern\":\"*\",\"path\":\"direct.txt\"}") `shouldReturn`
            ToolError "Directory not found: direct.txt"

      it "executes find_files via executeCodingTool and reports accurate error on parse failure" $ do
        let nestedFile = testSandbox </> "sub" </> "alpha.txt"
        _ <- executeWriteFile (workspaceAt ".") (WriteFileArgs nestedFile "alpha")
        let call = ToolCall "c_ff" "find_files" ("{\"pattern\":\"*.txt\",\"path\":\"" <> T.pack testSandbox <> "\"}")
        rSuccess <- executeCodingTool (workspaceAt ".") call
        case rSuccess of
          ToolSuccess out -> out `shouldSatisfy` ("alpha.txt" `T.isInfixOf`)
          ToolError err   -> expectationFailure ("find_files failed: " ++ T.unpack err)
        let badCall = ToolCall "c_bad" "find_files" "{}"
        rBad <- executeCodingTool (workspaceAt ".") badCall
        case rBad of
          ToolError err   -> err `shouldSatisfy` ("Failed to parse find_files args" `T.isInfixOf`)
          ToolSuccess out -> expectationFailure ("Expected parse error, got: " ++ T.unpack out)

      it "greps files for matching pattern and reports line number" $ do
        let targetFile = testSandbox </> "Code.hs"
        _ <- executeWriteFile (workspaceAt ".") (WriteFileArgs targetFile "line 1\nsearchTarget here\nline 3")
        res <- executeGrepSearch (workspaceAt ".") (GrepSearchArgs "searchTarget" testSandbox True)
        case res of
          ToolSuccess out -> do
            out `shouldSatisfy` ("Code.hs:2: searchTarget here" `T.isInfixOf`)
          ToolError err -> expectationFailure (T.unpack err)

      it "executes Edit tool via executeCodingTool" $ do
        let targetFile = testSandbox </> "edit_target.txt"
        _ <- executeWriteFile (workspaceAt ".") (WriteFileArgs targetFile "apple banana cherry")
        let call = ToolCall "c_e" "Edit" ("{\"path\":\"" <> T.pack targetFile <> "\",\"old_content\":\"banana\",\"new_content\":\"orange\"}")
        res <- executeCodingTool (workspaceAt ".") call
        case res of
          ToolSuccess _ -> do
            readRes <- executeReadFile (workspaceAt ".") (ReadFileArgs targetFile)
            readRes `shouldBe` ToolSuccess "apple orange cherry"
          ToolError err -> expectationFailure ("Edit execution failed: " ++ T.unpack err)

      let captureExec root mTimeout cmd = do
            tmp <- getTemporaryDirectory
            bracket (openBinaryTempFile tmp "hach-exec-out-") (\(p, h) -> hClose h >> removePathForcibly p) $ \(outPath, outH) ->
              bracket (openBinaryTempFile tmp "hach-exec-err-") (\(p, h) -> hClose h >> removePathForcibly p) $ \(errPath, errH) -> do
                code <- runExecCommand root mTimeout cmd outH errH
                hClose outH
                hClose errH
                out <- TE.decodeUtf8 <$> BS.readFile outPath
                err <- TE.decodeUtf8 <$> BS.readFile errPath
                pure (code, out, err)

      it "runExecCommand runs the command in the workspace and returns its status" $ do
        (code, out, err) <- captureExec testSandbox Nothing "echo hello-from-exec"
        code `shouldBe` ExitSuccess
        out `shouldSatisfy` ("hello-from-exec" `T.isInfixOf`)
        err `shouldBe` ""

      it "runExecCommand propagates a non-zero exit status" $ do
        (code, _, _) <- captureExec testSandbox Nothing "sh -c 'exit 7'"
        code `shouldBe` ExitFailure 7

      it "runExecCommand leniently decodes non-UTF-8 output and keeps the exit status (issue #240)" $ do
        (code, out, err) <- captureExec testSandbox Nothing "printf 'hello \\377\\376 world\\n'; printf 'e\\377\\n' >&2; exit 3"
        code `shouldBe` ExitFailure 3
        out `shouldBe` "hello \xFFFD\xFFFD world\n"
        err `shouldBe` "e\xFFFD\n"

      it "runExecCommand preserves whole stdout and stderr above the tool capture bound on non-zero exit (issue #521)" $ do
        let bigOut = T.unlines [ "exec-out-" <> T.pack (show i) <> " 0123456789abcdefghijklmnopqrstuvwxyz0123456789" | i <- [1 .. 11000 :: Int] ]
            bigErr = T.unlines [ "exec-err-" <> T.pack (show i) <> " abcdefghijklmnopqrstuvwxyz" | i <- [1 .. 1000 :: Int] ]
            outFile = testSandbox </> "exec-big-out.txt"
            errFile = testSandbox </> "exec-big-err.txt"
        TIO.writeFile outFile bigOut
        TIO.writeFile errFile bigErr
        (code, out, err) <- captureExec testSandbox Nothing "cat exec-big-out.txt; cat exec-big-err.txt >&2; exit 5"
          `finally` (removePathForcibly outFile >> removePathForcibly errFile)
        code `shouldBe` ExitFailure 5
        out `shouldBe` bigOut
        err `shouldBe` bigErr

      it "run_command returns leniently decoded non-UTF-8 output (issue #240)" $ do
        root <- canonicalizePath testSandbox
        res <- executeRunCommand root (RunCommandArgs "printf 'hello \\377\\376 world\\n'" Nothing)
        case res of
          ToolSuccess out -> do
            out `shouldSatisfy` ("Exit Code: 0" `T.isInfixOf`)
            out `shouldSatisfy` ("hello \xFFFD\xFFFD world" `T.isInfixOf`)
          ToolError err -> expectationFailure ("run_command failed: " ++ T.unpack err)

      it "executes Bash command via executeCodingTool" $ do
        let call = ToolCall "c_b" "Bash" "{\"command\":\"echo hello-bash\"}"
        res <- executeCodingTool (workspaceAt ".") call
        case res of
          ToolSuccess out -> out `shouldSatisfy` ("hello-bash" `T.isInfixOf`)
          ToolError err   -> expectationFailure ("Bash failed: " ++ T.unpack err)

      it "respects timeout in Bash tool calls via executeCodingTool" $ do
        let call = ToolCall "c_b_to" "Bash" "{\"command\":\"sleep 2\",\"timeout\":1}"
        res <- executeCodingTool (workspaceAt ".") call
        case res of
          ToolError err   -> err `shouldSatisfy` ("Command timed out after 1 seconds" `T.isInfixOf`)
          ToolSuccess out -> expectationFailure ("Expected timeout error, but succeeded: " ++ T.unpack out)

      it "respects timeout in run_command tool calls via executeCodingTool" $ do
        let call = ToolCall "c_rc_to" "run_command" "{\"command\":\"sleep 2\",\"timeout\":1}"
        res <- executeCodingTool (workspaceAt ".") call
        case res of
          ToolError err   -> err `shouldSatisfy` ("Command timed out after 1 seconds" `T.isInfixOf`)
          ToolSuccess out -> expectationFailure ("Expected timeout error, but succeeded: " ++ T.unpack out)

      it "terminates the shell and its background children when a command times out" $ do
        root <- canonicalizePath testSandbox
        let cmd = "echo $$ > shell.pid; sleep 30 & echo $! > child.pid; wait"
        res <- executeRunCommand root (RunCommandArgs cmd (Just 1))
        case res of
          ToolError err   -> err `shouldSatisfy` ("Command timed out after 1 seconds" `T.isInfixOf`)
          ToolSuccess out -> expectationFailure ("Expected timeout error, but succeeded: " ++ T.unpack out)
        threadDelay 200000
        let alive pidFile = do
              pid <- T.unpack . T.strip <$> TIO.readFile (root </> pidFile)
              (code, _, _) <- readProcessWithExitCode "kill" ["-0", pid] ""
              pure (code == ExitSuccess)
        alive "shell.pid" `shouldReturn` False
        alive "child.pid" `shouldReturn` False

      it "kills the process group when the calling thread is cancelled" $ do
        root <- canonicalizePath testSandbox
        let marker = "cancelled-should-not-exist.txt"
            cmd = "echo $$ > shell.pid; sleep 8; touch cancelled-should-not-exist.txt"
        continued <- newIORef False
        worker <- async $ do
          _ <- executeRunCommand root (RunCommandArgs cmd (Just 30))
          writeIORef continued True
        let waitForPid remaining
              | remaining <= (0 :: Int) = expectationFailure "shell.pid was not created"
              | otherwise = do
                  exists <- doesFileExist (root </> "shell.pid")
                  if exists
                    then pure ()
                    else threadDelay 50000 >> waitForPid (remaining - 50000)
        waitForPid 2000000
        cancelled <- timeout 2000000 (cancel worker)
        cancelled `shouldBe` Just ()
        threadDelay 200000
        let alive pidFile = do
              pid <- T.unpack . T.strip <$> TIO.readFile (root </> pidFile)
              (code, _, _) <- readProcessWithExitCode "kill" ["-0", pid] ""
              pure (code == ExitSuccess)
        alive "shell.pid" `shouldReturn` False
        doesFileExist (root </> marker) `shouldReturn` False
        readIORef continued `shouldReturn` False

      it "executes Glob tool via executeCodingTool" $ do
        _ <- executeWriteFile (workspaceAt ".") (WriteFileArgs (testSandbox </> "sub" </> "foo.txt") "content")
        let call = ToolCall "c_g" "Glob" ("{\"pattern\":\"*.txt\",\"path\":\"" <> T.pack testSandbox <> "\"}")
        res <- executeCodingTool (workspaceAt ".") call
        case res of
          ToolSuccess out -> out `shouldSatisfy` ("foo.txt" `T.isInfixOf`)
          ToolError err   -> expectationFailure ("Glob failed: " ++ T.unpack err)

      it "executes EnterPlanMode and enter_plan_mode" $ do
        r1 <- executeCodingTool (workspaceAt ".") (ToolCall "p1" "EnterPlanMode" "{}")
        r1 `shouldBe` ToolSuccess "Entered plan mode. The agent is now in read-only planning mode."
        r2 <- executeCodingTool (workspaceAt ".") (ToolCall "p2" "enter_plan_mode" "{}")
        r2 `shouldBe` ToolSuccess "Entered plan mode. The agent is now in read-only planning mode."

      it "executes ExitPlanMode and exit_plan_mode" $ do
        r1 <- executeCodingTool (workspaceAt ".") (ToolCall "p1" "ExitPlanMode" "{}")
        r1 `shouldBe` ToolSuccess "Exited plan mode."
        r2 <- executeCodingTool (workspaceAt ".") (ToolCall "p2" "exit_plan_mode" "{}")
        r2 `shouldBe` ToolSuccess "Exited plan mode."

      it "returns ToolError for ExitWorktree and exit_worktree when not in a worktree" $ do
        r1 <- executeCodingTool (workspaceAt testSandbox) (ToolCall "w1" "ExitWorktree" "{}")
        r1 `shouldBe` ToolError "Not currently inside a worktree."
        r2 <- executeCodingTool (workspaceAt testSandbox) (ToolCall "w2" "exit_worktree" "{}")
        r2 `shouldBe` ToolError "Not currently inside a worktree."

      it "reports that the subagent tools are not implemented" $ do
        let calls =
              [ (["Agent", "agent"], "{\"name\":\"reviewer\",\"prompt\":\"summarize the meeting\"}")
              , (["ListAgents", "list_agents", "listagents"], "{}")
              , (["SendMessage", "send_message"], "{\"agent_id\":\"reviewer\",\"message\":\"hello\"}")
              ]
        mapM_ (\(names, args) -> mapM_ (\name ->
          executeCodingTool (workspaceAt ".") (ToolCall "agent-test" name args)
            `shouldReturn` ToolError "Subagents are not implemented.") names) calls

      it "reports that EndConversation is not implemented" $ do
        mapM_ (\name -> executeCodingTool (workspaceAt ".") (ToolCall "end-test" name "{}")
          `shouldReturn` ToolError "Ending the conversation via this tool is not implemented.")
          ["EndConversation", "end_conversation"]

      it "manages tasks via TaskCreate and TaskList" $ do
        r1 <- executeCodingTool (workspaceAt ".") (ToolCall "t1" "TaskCreate" "{\"name\":\"Build feature\"}")
        r1 `shouldSatisfy` \case ToolSuccess out -> "Build feature" `T.isInfixOf` out; _ -> False
        r2 <- executeCodingTool (workspaceAt ".") (ToolCall "t2" "TaskList" "{}")
        r2 `shouldSatisfy` \case ToolSuccess out -> "Build feature" `T.isInfixOf` out; _ -> False

      it "writes todos via TodoWrite" $ do
        r <- executeCodingTool (workspaceAt testSandbox) (ToolCall "tw" "TodoWrite" "{\"tasks\":[\"Step 1\",\"Step 2\"]}")
        r `shouldSatisfy` \case ToolSuccess out -> "2 todo items" `T.isInfixOf` out; _ -> False
        TIO.readFile (testSandbox </> ".claude" </> "todos.json") `shouldReturn` "[\"Step 1\",\"Step 2\"]"

      it "returns ToolError when TodoWrite cannot write the workspace" $ do
        originalPermissions <- getPermissions testSandbox
        let readOnlyPermissions = originalPermissions { writable = False }
        setPermissions testSandbox readOnlyPermissions
        (do
          result <- executeCodingTool (workspaceAt testSandbox) (ToolCall "tw-read-only" "TodoWrite" "{\"tasks\":[]}")
          result `shouldSatisfy` \case
            ToolError err -> "TodoWrite error: " `T.isPrefixOf` err
            ToolSuccess _ -> False
          ) `finally` setPermissions testSandbox originalPermissions

      it "returns ToolError when TodoWrite cannot write its todo file" $ do
        let todoDir = testSandbox </> ".claude"
        createDirectoryIfMissing True todoDir
        originalPermissions <- getPermissions todoDir
        let readOnlyPermissions = originalPermissions { writable = False }
        setPermissions todoDir readOnlyPermissions
        (do
          result <- executeCodingTool (workspaceAt testSandbox) (ToolCall "tw-file-read-only" "TodoWrite" "{\"tasks\":[]}")
          result `shouldSatisfy` \case
            ToolError err -> "TodoWrite error: " `T.isPrefixOf` err
            ToolSuccess _ -> False
          ) `finally` setPermissions todoDir originalPermissions

      it "collects public TaskCreate stdout/stderr in observed order and keeps final output for Monitor" $ do
        let command = "printf 'stdout-1\\n'; printf 'stderr-1\\n' >&2; sleep 0.2; printf 'stdout-final\\n'; printf 'stderr-final\\n' >&2"
            call name args = ToolCall name "TaskCreate" args
        created <- executeCodingTool (workspaceAt testSandbox)
          (call "tc-public-streams" ("{\"name\":\"public-streams\",\"command\":" <> T.pack (show command) <> "}"))
        taskId <- case created of
          ToolSuccess out -> do
            let prefix = "Created background task "
            out `shouldSatisfy` (prefix `T.isInfixOf`)
            pure (TaskId (T.takeWhile (/= ' ') (T.drop (T.length prefix) out)))
          ToolError err -> expectationFailure (T.unpack err) >> pure (TaskId "")
        before <- executeMonitor (MonitorArgs taskId)
        before `shouldSatisfy` (\case ToolSuccess _ -> True; ToolError _ -> False)
        let waitForOutput tid = do
              output <- executeMonitor (MonitorArgs tid)
              case output of
                ToolSuccess out | "stdout-final" `T.isInfixOf` out && "stderr-final" `T.isInfixOf` out -> pure output
                _ -> threadDelay 20000 >> waitForOutput tid
            indexOf needle haystack = T.length (fst (T.breakOn needle haystack))
        result <- timeout 5000000 (waitForOutput taskId)
        result `shouldSatisfy` (/= Nothing)
        case result of
          Just (ToolSuccess out) -> do
            mapM_ (\needle -> out `shouldSatisfy` T.isInfixOf needle)
              ["stdout-1", "stderr-1", "stdout-final", "stderr-final"]
            indexOf "stdout-1" out `shouldSatisfy` (< indexOf "stdout-final" out)
            indexOf "stderr-1" out `shouldSatisfy` (< indexOf "stderr-final" out)
          Just (ToolError err) -> expectationFailure (T.unpack err)
          Nothing -> expectationFailure "Timed out waiting for final background output"
      it "cancels a public TaskCreate and preserves output below the retention limit" $ do
        let marker = testSandbox </> "large-output-emitted"
            command = "python3 -c 'import sys,time; [sys.stdout.write(\"x\"*100+\"\\n\") for _ in range(200)]; sys.stdout.flush(); open(\"large-output-emitted\",\"w\").write(\"ok\"); time.sleep(30)'"
            args = "{\"name\":\"large-output\",\"command\":" <> T.pack (show command) <> "}"
            waitForMarker = do
              exists <- doesFileExist marker
              if exists then pure True else threadDelay 20000 >> waitForMarker
            cleanupMarker = do
              exists <- doesFileExist marker
              if exists then removeFile marker else pure ()
        cleanupMarker
        doesFileExist marker `shouldReturn` False
        let run = do
              created <- executeCodingTool (workspaceAt testSandbox) (ToolCall "tc-large" "TaskCreate" args)
              taskIdText <- case created of
                ToolSuccess out -> do
                  out `shouldSatisfy` T.isInfixOf "Created background task"
                  pure (T.takeWhile (/= ' ') (T.drop (T.length "Created background task ") out))
                ToolError err -> expectationFailure (T.unpack err) >> pure ""
              let taskId = TaskId taskIdText
              emitted <- timeout 10000000 waitForMarker
              emitted `shouldBe` Just True
              stopped <- timeout 10000000 (executeTaskStop (TaskStopArgs taskId))
              case stopped of
                Just (ToolSuccess out) -> out `shouldBe` ("Stopped task " <> taskIdText)
                Just (ToolError err) -> expectationFailure (T.unpack err)
                Nothing -> expectationFailure "Timed out stopping large-output task"
              output <- executeMonitor (MonitorArgs taskId)
              case output of
                ToolSuccess out -> do
                  let completeLines = filter (== T.replicate 100 "x") (T.lines out)
                  length completeLines `shouldBe` 200
                  out `shouldNotSatisfy` T.isInfixOf "[Earlier background output discarded]"
                ToolError err -> expectationFailure (T.unpack err)
        run `finally` cleanupMarker

      it "manages background tasks with consistent IDs and error handling (BUG-6)" $ do
        r1 <- executeCodingTool (workspaceAt ".") (ToolCall "t1" "TaskCreate" "{\"name\":\"compile-bg\",\"command\":\"sleep 0.1\"}")
        taskId <- case r1 of
          ToolSuccess out -> do
            out `shouldSatisfy` ("Created background task bg-" `T.isInfixOf`)
            pure (T.takeWhile (/= ' ') (T.drop (T.length "Created background task ") out))
          ToolError err -> expectationFailure ("TaskCreate failed: " ++ T.unpack err) >> pure ""

        rList <- executeCodingTool (workspaceAt ".") (ToolCall "tl" "TaskList" "{}")
        case rList of
          ToolSuccess out -> out `shouldSatisfy` ("compile-bg" `T.isInfixOf`)
          ToolError err   -> expectationFailure ("TaskList failed: " ++ T.unpack err)

        rGet <- executeCodingTool (workspaceAt ".") (ToolCall "tg" "TaskGet" ("{\"task_id\":\"" <> taskId <> "\"}"))
        case rGet of
          ToolSuccess out -> out `shouldSatisfy` ("compile-bg" `T.isInfixOf`)
          ToolError err   -> expectationFailure ("TaskGet failed: " ++ T.unpack err)

        rUpdate <- executeCodingTool (workspaceAt ".") (ToolCall "tu" "TaskUpdate" ("{\"task_id\":\"" <> taskId <> "\",\"status\":\"completed\"}"))
        case rUpdate of
          ToolSuccess out -> out `shouldSatisfy` (("Updated task " <> taskId <> " status to completed") `T.isInfixOf`)
          ToolError err   -> expectationFailure ("TaskUpdate failed: " ++ T.unpack err)

        rUpdateMissing <- executeCodingTool (workspaceAt ".") (ToolCall "tu2" "TaskUpdate" "{\"task_id\":\"nonexistent-id\",\"status\":\"completed\"}")
        case rUpdateMissing of
          ToolError err   -> err `shouldSatisfy` ("Task not found: nonexistent-id" `T.isInfixOf`)
          ToolSuccess out -> expectationFailure ("Expected error on nonexistent task update, got: " ++ T.unpack out)

        rStop <- executeCodingTool (workspaceAt ".") (ToolCall "ts" "TaskStop" ("{\"task_id\":\"" <> taskId <> "\"}"))
        case rStop of
          ToolSuccess out -> out `shouldSatisfy` (("Stopped task " <> taskId) `T.isInfixOf`)
          ToolError err   -> expectationFailure ("TaskStop failed: " ++ T.unpack err)
