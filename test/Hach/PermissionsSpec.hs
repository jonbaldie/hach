{-# LANGUAGE OverloadedStrings #-}

module Hach.PermissionsSpec (spec) where

import Hach.Permissions
import Hach.Tools
import Hach.Types
import Data.Aeson (object, (.=))
import Test.Hspec

spec :: Spec
spec = describe "Hach.Permissions" $ do
  describe "Default mode" $ do
    it "allows read-only tools" $ do
      let args = object ["path" .= ("src/Hach.hs" :: String)]
      evalPermission ModeDefault [] "read_file" args `shouldBe` PermAllow
      evalPermission ModeDefault [] "list_dir" args `shouldBe` PermAllow
      evalPermission ModeDefault [] "find_files" args `shouldBe` PermAllow
      evalPermission ModeDefault [] "grep_search" args `shouldBe` PermAllow

    it "asks for file write tools" $ do
      let args = object ["path" .= ("src/Hach.hs" :: String), "content" .= ("" :: String)]
      case evalPermission ModeDefault [] "write_file" args of
        PermAsk _ -> pure ()
        other     -> expectationFailure ("Expected PermAsk, got " <> show other)

    it "asks for command execution, skills, and network fetches" $ do
      let args = object ["command" .= ("cargo test" :: String)]
      case evalPermission ModeDefault [] "run_command" args of
        PermAsk _ -> pure ()
        other     -> expectationFailure ("Expected PermAsk, got " <> show other)
      case evalPermission ModeDefault [] "Skill" (object ["name" .= ("deploy" :: String)]) of
        PermAsk _ -> pure ()
        other     -> expectationFailure ("Expected PermAsk, got " <> show other)
      case evalPermission ModeDefault [] "WebFetch" (object ["url" .= ("https://example.com" :: String)]) of
        PermAsk _ -> pure ()
        other     -> expectationFailure ("Expected PermAsk for WebFetch, got " <> show other)

  describe "AcceptEdits mode" $ do
    it "auto-approves file writes and edits" $ do
      let writeArgs = object ["path" .= ("src/Hach.hs" :: String), "content" .= ("" :: String)]
          editArgs = object ["path" .= ("src/Hach.hs" :: String), "old_content" .= ("a" :: String), "new_content" .= ("b" :: String)]
      evalPermission ModeAcceptEdits [] "write_file" writeArgs `shouldBe` PermAllow
      evalPermission ModeAcceptEdits [] "replace_file_content" editArgs `shouldBe` PermAllow
      evalPermission ModeAcceptEdits [] "Edit" editArgs `shouldBe` PermAllow
      evalPermission ModeAcceptEdits [] "edit" editArgs `shouldBe` PermAllow

    it "still asks for command execution including bash and Bash" $ do
      let args = object ["command" .= ("rm -rf /" :: String)]
      case evalPermission ModeAcceptEdits [] "run_command" args of
        PermAsk _ -> pure ()
        other     -> expectationFailure ("Expected PermAsk for run_command, got " <> show other)
      case evalPermission ModeAcceptEdits [] "bash" args of
        PermAsk _ -> pure ()
        other     -> expectationFailure ("Expected PermAsk for bash, got " <> show other)
      case evalPermission ModeAcceptEdits [] "Bash" args of
        PermAsk _ -> pure ()
        other     -> expectationFailure ("Expected PermAsk for Bash, got " <> show other)

    it "denies protected path writes when called via edit tool alias" $ do
      let editArgs = object ["path" .= (".git/config" :: String), "old_content" .= ("a" :: String), "new_content" .= ("b" :: String)]
      case evalPermission ModeAcceptEdits [] "edit" editArgs of
        PermDeny _ -> pure ()
        other      -> expectationFailure ("Expected PermDeny for edit on .git, got " <> show other)

    it "defaults to ask for unknown or unspecified tools in AcceptEdits mode" $ do
      let args = object []
      case evalPermission ModeAcceptEdits [] "unknown_tool" args of
        PermAsk _ -> pure ()
        other     -> expectationFailure ("Expected PermAsk for unknown tool in AcceptEdits, got " <> show other)


  describe "Plan mode" $ do
    it "allows read operations" $ do
      let args = object ["path" .= ("README.md" :: String)]
      evalPermission ModePlan [] "read_file" args `shouldBe` PermAllow

    it "denies write and command execution" $ do
      let writeArgs = object ["path" .= ("README.md" :: String), "content" .= ("" :: String)]
          cmdArgs = object ["command" .= ("ls" :: String)]
      case evalPermission ModePlan [] "write_file" writeArgs of
        PermDeny _ -> pure ()
        other      -> expectationFailure ("Expected PermDeny, got " <> show other)
      case evalPermission ModePlan [] "run_command" cmdArgs of
        PermDeny _ -> pure ()
        other      -> expectationFailure ("Expected PermDeny, got " <> show other)
      case evalPermission ModePlan [] "Skill" (object ["name" .= ("deploy" :: String)]) of
        PermDeny _ -> pure ()
        other      -> expectationFailure ("Expected PermDeny, got " <> show other)

    it "allows ExitPlanMode, AskUserQuestion, EndConversation, and Monitor" $ do
      let args = object []
      evalPermission ModePlan [] "ExitPlanMode" args `shouldBe` PermAllow
      evalPermission ModePlan [] "exit_plan_mode" args `shouldBe` PermAllow
      evalPermission ModePlan [] "AskUserQuestion" args `shouldBe` PermAllow
      evalPermission ModePlan [] "ask_user_question" args `shouldBe` PermAllow
      evalPermission ModePlan [] "EndConversation" args `shouldBe` PermAllow
      evalPermission ModePlan [] "end_conversation" args `shouldBe` PermAllow
      evalPermission ModePlan [] "EnterPlanMode" args `shouldBe` PermAllow
      evalPermission ModePlan [] "enter_plan_mode" args `shouldBe` PermAllow
      evalPermission ModePlan [] "Monitor" args `shouldBe` PermAllow
      evalPermission ModePlan [] "monitor" args `shouldBe` PermAllow

  describe "DontAsk and BypassPermissions modes" $ do
    it "auto-approves all actions in DontAsk" $ do
      let cmdArgs = object ["command" .= ("make clean" :: String)]
      evalPermission ModeDontAsk [] "run_command" cmdArgs `shouldBe` PermAllow

    it "auto-approves all actions in BypassPermissions" $ do
      let cmdArgs = object ["command" .= ("make clean" :: String)]
      evalPermission ModeBypassPermissions [] "run_command" cmdArgs `shouldBe` PermAllow

  describe "Protected paths" $ do
    it "denies writes to .git directory" $ do
      let args = object ["path" .= (".git/config" :: String), "content" .= ("" :: String)]
      case evalPermission ModeAcceptEdits [] "write_file" args of
        PermDeny _ -> pure ()
        other      -> expectationFailure ("Expected PermDeny for .git write, got " <> show other)

    it "denies writes to .claude directory" $ do
      let args = object ["path" .= (".claude/settings.json" :: String), "content" .= ("" :: String)]
      case evalPermission ModeAcceptEdits [] "write_file" args of
        PermDeny _ -> pure ()
        other      -> expectationFailure ("Expected PermDeny for .claude write, got " <> show other)

    it "denies edits to Hach settings in a project or home workspace" $ do
      let decision path = evalPermission ModeAcceptEdits [] "write_file" (object ["path" .= (path :: String)])
          denied (PermDeny _) = True
          denied _ = False
      decision ".hach/settings.local.json" `shouldSatisfy` denied
      decision ".config/hach/settings.json" `shouldSatisfy` denied

    it "denies writes to .agents directory" $ do
      let args = object ["path" .= (".agents/worktrees/feat" :: String), "content" .= ("" :: String)]
      case evalPermission ModeAcceptEdits [] "write_file" args of
        PermDeny _ -> pure ()
        other      -> expectationFailure ("Expected PermDeny for .agents write, got " <> show other)

    it "allows writes to standard repository files like .gitignore, .gitattributes, and .github (BUG-3)" $ do
      isProtectedPath ".gitignore" `shouldBe` False
      isProtectedPath ".gitattributes" `shouldBe` False
      isProtectedPath ".gitmodules" `shouldBe` False
      isProtectedPath ".github/workflows/ci.yml" `shouldBe` False
      isProtectedPath ".gitlab-ci.yml" `shouldBe` False

      let gitignoreArgs = object ["path" .= (".gitignore" :: String), "content" .= ("dist-newstyle\n" :: String)]
      evalPermission ModeAcceptEdits [] "write_file" gitignoreArgs `shouldBe` PermAllow

      let ciArgs = object ["path" .= (".github/workflows/ci.yml" :: String), "content" .= ("name: CI\n" :: String)]
      evalPermission ModeAcceptEdits [] "write_file" ciArgs `shouldBe` PermAllow

  describe "Glob matching (BUG-4)" $ do
    it "matches zero or more directories with **/" $ do
      matchGlob "src/**/*.hs" "src/foo.hs" `shouldBe` True
      matchGlob "src/**/*.hs" "src/bar/foo.hs" `shouldBe` True
      matchGlob "src/**/*.hs" "src/a/b/c/foo.hs" `shouldBe` True
      matchGlob "**/*.hs" "foo.hs" `shouldBe` True
      matchGlob "**/*.hs" "a/b/foo.hs" `shouldBe` True
      matchGlob "src/*.hs" "src/foo.hs" `shouldBe` True
      matchGlob "src/*.hs" "src/sub/foo.hs" `shouldBe` False

  describe "Explicit rules" $ do
    it "allow rule overrides default ask" $ do
      let rule = PermissionRule
            { prAction   = RuleAllow
            , prTool     = Just "write_file"
            , prPathGlob = Just "src/**"
            }
          args = object ["path" .= ("src/Foo.hs" :: String), "content" .= ("" :: String)]
      evalPermission ModeDefault [rule] "write_file" args `shouldBe` PermAllow

    it "deny rule blocks tool" $ do
      let rule = PermissionRule
            { prAction   = RuleDeny
            , prTool     = Just "run_command"
            , prPathGlob = Nothing
            }
          args = object ["command" .= ("cabal test" :: String)]
      case evalPermission ModeDefault [rule] "run_command" args of
        PermDeny _ -> pure ()
        other      -> expectationFailure ("Expected PermDeny, got " <> show other)

    it "deny glob secrets.txt denies ./secrets.txt" $ do
      let rule = PermissionRule RuleDeny (Just "write_file") (Just "secrets.txt")
          args = object ["path" .= ("./secrets.txt" :: String), "content" .= ("" :: String)]
      case evalPermission ModeAcceptEdits [rule] "write_file" args of
        PermDeny _ -> pure ()
        other      -> expectationFailure ("Expected PermDeny for ./secrets.txt, got " <> show other)

    it "deny glob **/secrets.txt denies SECRETS.TXT" $ do
      let rule = PermissionRule RuleDeny (Just "write_file") (Just "**/secrets.txt")
          args = object ["path" .= ("SECRETS.TXT" :: String), "content" .= ("" :: String)]
      case evalPermission ModeAcceptEdits [rule] "write_file" args of
        PermDeny _ -> pure ()
        other      -> expectationFailure ("Expected PermDeny for SECRETS.TXT, got " <> show other)

    it "deny glob **/secrets.txt still denies sub/../secrets.txt" $ do
      let rule = PermissionRule RuleDeny (Just "write_file") (Just "**/secrets.txt")
          args = object ["path" .= ("sub/../secrets.txt" :: String), "content" .= ("" :: String)]
      case evalPermission ModeAcceptEdits [rule] "write_file" args of
        PermDeny _ -> pure ()
        other      -> expectationFailure ("Expected PermDeny for sub/../secrets.txt, got " <> show other)

    it "allow glob secrets.txt matches ./secrets.txt and SECRETS.TXT" $ do
      let rule = PermissionRule RuleAllow (Just "write_file") (Just "secrets.txt")
          writeArgs path = object ["path" .= (path :: String), "content" .= ("" :: String)]
      evalPermission ModeDefault [rule] "write_file" (writeArgs "./secrets.txt") `shouldBe` PermAllow
      evalPermission ModeDefault [rule] "write_file" (writeArgs "SECRETS.TXT") `shouldBe` PermAllow

  describe "registry-backed command and web authorization" $ do
    it "uses the canonical command name for every command alias" $ do
      let args = object ["command" .= ("cabal test" :: String)]
          rule = PermissionRule RuleDeny (Just "run_command") Nothing
          calls = [ToolCall "call" name "{\"command\":\"cabal test\"}" | name <- ["run_command", "Bash", "bash"]]
      mapM_ (\call -> case resolveTool call of
        Just (Right resolved) ->
          evalPermissionForAuthority ModeDefault [rule] (resolvedToolCanonicalName resolved) args (resolvedToolAuthority resolved)
            `shouldBe` PermDeny "Denied by permission rule for run_command"
        _ -> expectationFailure "Command alias did not resolve") calls

    it "matches a configured command alias case-insensitively before a wildcard" $ do
      let args = object ["command" .= ("cat AGENTS.md" :: String)]
          wildcard = PermissionRule RuleAllow (Just "*") Nothing
      mapM_ (\name ->
        let deny = PermissionRule RuleDeny (Just name) Nothing
        in evalPermission ModeDefault [deny, wildcard] "bash" args
          `shouldBe` PermDeny "Denied by permission rule for run_command") ["bash", "BaSh"]

    it "requires approval for every fetch alias while search stays read-only" $ do
      let fetchCalls =
            [ ToolCall "fetch" name "{\"url\":\"https://example.com\"}" | name <- ["WebFetch", "web_fetch", "webfetch"] ]
          searchCalls =
            [ ToolCall "search" name "{\"query\":\"Haskell\"}" | name <- ["WebSearch", "web_search", "websearch"] ]
      mapM_ (\call -> case resolveTool call of
        Just (Right resolved) ->
          evalPermissionForAuthority ModePlan [] (resolvedToolCanonicalName resolved) (object []) (resolvedToolAuthority resolved)
            `shouldBe` PermDeny "Plan mode is read-only. Tool execution denied."
        _ -> expectationFailure "WebFetch alias did not resolve") fetchCalls
      mapM_ (\call -> case resolveTool call of
        Just (Right resolved) ->
          evalPermissionForAuthority ModePlan [] (resolvedToolCanonicalName resolved) (object []) (resolvedToolAuthority resolved)
            `shouldBe` PermAllow
        _ -> expectationFailure "WebSearch alias did not resolve") searchCalls

  describe "TaskCreate with a command (issue #110)" $ do
    let cmdArgs = object ["name" .= ("t" :: String), "command" .= ("rm -rf /tmp/x" :: String)]
        noCmdArgs = object ["name" .= ("t" :: String)]
        blankCmdArgs = object ["name" .= ("t" :: String), "command" .= ("   " :: String)]
        tools = ["TaskCreate", "task_create"]

    it "asks for command approval in acceptEdits mode" $
      mapM_ (\t -> evalPermission ModeAcceptEdits [] t cmdArgs
                     `shouldBe` PermAsk ("Command execution requires approval: " <> t)) tools

    it "asks for approval in auto mode" $
      mapM_ (\t -> evalPermission ModeAuto [] t cmdArgs
                     `shouldBe` PermAsk ("Auto mode requires approval for: " <> t)) tools

    it "asks for approval in default mode" $
      mapM_ (\t -> evalPermission ModeDefault [] t cmdArgs
                     `shouldBe` PermAsk ("Tool execution requires approval: " <> t)) tools

    it "is denied in plan mode with or without a command" $
      mapM_ (\t -> mapM_ (\a -> evalPermission ModePlan [] t a
                                  `shouldBe` PermDeny "Plan mode is read-only. Tool execution denied.")
                         [cmdArgs, noCmdArgs, blankCmdArgs]) tools

    it "is allowed in dontAsk and bypassPermissions modes" $
      mapM_ (\t -> mapM_ (\m -> evalPermission m [] t cmdArgs `shouldBe` PermAllow)
                         [ModeDontAsk, ModeBypassPermissions]) tools

    it "stays a write tool without a non-blank command" $
      mapM_ (\t -> mapM_ (\(m, a) -> evalPermission m [] t a `shouldBe` PermAllow)
                         [ (m, a) | m <- [ModeAcceptEdits, ModeAuto], a <- [noCmdArgs, blankCmdArgs] ]) tools

  describe "Interaction authority (issue #191)" $ do
    let modes = [ModeDefault, ModeAcceptEdits, ModePlan]
        interactions =
          [ ("Agent", object ["name" .= ("helper" :: String), "prompt" .= ("help" :: String)])
          , ("agent", object ["name" .= ("helper" :: String), "prompt" .= ("help" :: String)])
          , ("SendMessage", object ["agent_id" .= ("agent-1" :: String), "message" .= ("hello" :: String)])
          , ("send_message", object ["agent_id" .= ("agent-1" :: String), "message" .= ("hello" :: String)])
          , ("PushNotification", object ["message" .= ("hello" :: String)])
          , ("push_notification", object ["message" .= ("hello" :: String)])
          ]

    it "allows registered interaction tools and aliases in coordination modes" $
      mapM_ (\(tool, args) -> mapM_ (\mode ->
        evalPermission mode [] tool args `shouldBe` PermAllow) modes) interactions

    it "uses authority for a new interaction without a name list" $
      mapM_ (\mode -> evalPermissionForAuthority mode [] "FutureInteraction" (object []) AuthorityInteraction
        `shouldBe` PermAllow) modes

    it "keeps explicit deny rules ahead of interaction authority" $ do
      let rule = PermissionRule RuleDeny (Just "SendMessage") Nothing
          args = object ["agent_id" .= ("agent-1" :: String), "message" .= ("hello" :: String)]
      mapM_ (\mode -> evalPermission mode [rule] "send_message" args
        `shouldBe` PermDeny "Denied by permission rule for SendMessage") modes

    it "keeps auto mode approval for interactions" $
      evalPermissionForAuthority ModeAuto [] "FutureInteraction" (object []) AuthorityInteraction
        `shouldBe` PermAsk "Auto mode requires approval for: FutureInteraction"

  describe "Coordination tools (issue #125)" $ do
    let args = object []
        tools =
          [ "AskUserQuestion", "ask_user_question"
          , "EndConversation", "end_conversation"
          , "EnterPlanMode", "enter_plan_mode"
          , "ExitPlanMode", "exit_plan_mode"
          , "Monitor", "monitor"
          ]
        modes = [ModeAcceptEdits, ModeDefault, ModePlan]

    it "allows AskUserQuestion, EndConversation, EnterPlanMode, ExitPlanMode, and Monitor without asking" $
      mapM_ (\t -> mapM_ (\m -> evalPermission m [] t args `shouldBe` PermAllow) modes) tools
