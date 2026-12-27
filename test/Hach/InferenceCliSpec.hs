{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Executable acceptance tests for OpenAI-compatible inference (Issue #246).
-- Every example runs the real @hach@ binary against the loopback fixture in
-- "Hach.InferenceFixture" and asserts on the requests it actually sent.
module Hach.InferenceCliSpec (spec) where

import Control.Concurrent.Async (wait, withAsync)
import Control.Concurrent.MVar (newEmptyMVar, putMVar)
import Control.Exception (bracket_)
import Control.Monad (forM_, when)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy.Char8 as LBC
import Data.Foldable (toList)
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Network.Socket
import System.Directory (canonicalizePath, doesFileExist, listDirectory, doesDirectoryExist, createDirectoryIfMissing, copyFile, createDirectory, createDirectoryLink, createFileLink, removeDirectory, removeDirectoryLink, removeFile, renameDirectory, renameFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>), dropExtension, takeDirectory, takeFileName)
import System.Posix.Files (setFileMode)
import System.Posix.User (getEffectiveUserID, getUserEntryForID, homeDirectory)
import System.Process (CreateProcess(..), proc, readCreateProcessWithExitCode)
import Test.Hspec

import Hach.ExecutableFixture
import Hach.GoldenSpec (assertGolden)
import Hach.InferenceFixture
import Hach.Sessions (listSessions)

spec :: Spec
spec = describe "hach against an inference fixture" $ do
  chatGPTSelectionSpec
  textJourneySpec
  precedenceSpec
  baseUrlSpec
  requestShapeSpec
  toolCycleSpec
  planPermissionSpec
  slimlineSpec
  checklistSpec
  responseSpec
  failureSpec
  describe "TUI startup with piped stdin" $
    forM_ [("without a prompt", []), ("with a positional prompt", ["hello"])] $ \(label, args) ->
      it ("reports how to run headless " <> label) $
        withSandbox $ \ws -> withInferenceFixture [] $ \fx -> do
          result <- runWith ws []
            (["--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "fixture"] <> args)
          hrExit result `shouldNotBe` ExitSuccess
          hrStderr result `shouldContain` "terminal"
          hrStderr result `shouldContain` "--no-tui"
          output result `shouldNotContain` "Uncaught exception"
          output result `shouldNotContain` "HasCallStack"
          shouldHaveNoRequests fx
  workingDirsStartupSpec
  goalSpec
  goalTrustSpec
  untrustedWorkspaceSpec
  sessionSpec
  budgetSpec
  localOnlySpec
  evaluatorOverrideSpec
  criticCliAcceptanceSpec

--------------------------------------------------------------------------------
-- Helpers
--------------------------------------------------------------------------------

chatGPTSelectionSpec :: Spec
chatGPTSelectionSpec = describe "ChatGPT subscription routing" $ do
  it "rejects a base URL before loading credentials or sending a request" $
    withSandbox $ \ws -> withInferenceFixture [completion "unexpected"] $ \fx -> do
      result <- runWith ws [("OPENAI_API_KEY", "billing-canary")]
        ["--print", "--provider", "chatgpt", "--model", "example", "--base-url", T.unpack (fixtureBaseUrl fx), "hello"]
      hrExit result `shouldNotBe` ExitSuccess
      output result `shouldSatisfy` isInfixOf "--base-url cannot be used with the ChatGPT plan"
      output result `shouldNotSatisfy` isInfixOf "billing-canary"
      shouldHaveNoRequests fx

  it "does not choose a billed provider's model from environment or dotenv" $
    withSandbox $ \ws -> withInferenceFixture [completion "unexpected"] $ \fx -> do
      writeDotenv ws ["OPENROUTER_API_KEY=billing-canary", "OPENROUTER_MODEL=billed-model"]
      result <- runWith ws [("OPENAI_MODEL", "billed-model"), ("OPENAI_BASE_URL", T.unpack (fixtureBaseUrl fx))]
        ["--print", "--provider", "chatgpt", "hello"]
      hrExit result `shouldNotBe` ExitSuccess
      output result `shouldContain` "ChatGPT"
      shouldNotLeak "billing-canary" result
      shouldHaveNoRequests fx

planPermissionSpec :: Spec
planPermissionSpec = describe "plan mode with allow rules" $ do
  let profiles =
        [ ("Extended", ["--extended"], "write_file", "write_file",
            object ["path" .= ("marker.txt" :: Text), "content" .= ("CHECK" :: Text)])
        , ("Slimline", [], "bash", "run_command",
            object ["command" .= ("printf CHECK > marker.txt" :: Text)])
        ]
  forM_ profiles $ \(profile, flags, toolName, ruleName, args) ->
    forM_ ["plan", "default"] $ \mode ->
      it (profile <> " applies " <> mode <> " mode to an explicitly allowed mutation") $
        withSandbox $ \ws -> withInferenceFixture
          [toolCallCompletion [toolCall "mutation" toolName args] Nothing, completion "done"] $ \fx -> do
            writeWorkspaceFile ws ".hach/settings.json" $
              "{\"permission_rules\":[{\"action\":\"allow\",\"tool\":\"" <> ruleName <> "\"}]}"
            result <- runTrusted ws [] (compatible fx <> flags <> ["--permission-mode", mode, "create marker.txt"])
            hrExit result `shouldBe` ExitSuccess
            let marker = ws </> "marker.txt"
            if mode == "plan"
              then do
                doesFileExist marker `shouldReturn` False
                [_, second] <- fixtureRequests fx
                lookup "mutation" (toolResults second) `shouldBe`
                  Just "Plan mode is read-only. Tool execution denied."
              else BS.readFile marker `shouldReturn` "CHECK"

slimlineSpec :: Spec
slimlineSpec = describe "default Slimline profile" $ do
  it "keeps a fresh prefix under 350 UTF-8 bytes even with a large instructions file" $
    withSandbox $ \ws -> withInferenceFixture [completion "done"] $ \fx -> do
      writeWorkspaceFile ws "AGENTS.md" (T.replicate 5000 "guideline ")
      result <- runWith ws [] (compatible fx <> ["task"])
      hrExit result `shouldBe` ExitSuccess
      req <- singleRequest fx
      Just (Array msgs) <- pure (field ["messages"] req)
      [sys, _] <- pure (toList msgs)
      Just (String prompt) <- pure (jsonAt ["content"] sys)
      prompt `shouldSatisfy` T.isInfixOf "AGENTS.md"
      Just tools <- pure (field ["tools"] req)
      map (jsonAt ["function", "name"]) (arrayItems tools) `shouldBe` [Just (String "bash")]
      BS.length (TE.encodeUtf8 prompt) + fromIntegral (LBC.length (Aeson.encode tools)) `shouldSatisfy` (< 350)

  it "runs Bash syntax but rejects unoffered tools and shell aliases before they can write" $
    withSandbox $ \ws -> do
      writeWorkspaceFile ws ".hach/settings.json" $
        "{\"permission_rules\":[{\"action\":\"allow\",\"tool\":\"write_file\"},{\"action\":\"allow\",\"tool\":\"run_command\"}]}"
      withInferenceFixture
        [ toolCallCompletion
            [ toolCall "write" "write_file" (object ["path" .= ("denied" :: Text), "content" .= ("no" :: Text)])
            , toolCall "alias" "run_command" (object ["command" .= ("touch alias-denied" :: Text)])
            , toolCall "old-alias" "Bash" (object ["command" .= ("touch old-alias-denied" :: Text)])
            , toolCall "allowed" "bash" (object ["command" .= ("a=(real bash); printf '%s' \"${a[1]}\" > allowed" :: Text)])
            ] Nothing
        , completion "done"
        ] $ \fx -> do
        result <- runTrusted ws [] (compatible fx <> ["--permission-mode", "dontAsk", "--append-system-prompt", "custom instruction", "task"])
        hrExit result `shouldBe` ExitSuccess
        [first, second] <- fixtureRequests fx
        bodyText first `shouldSatisfy` T.isInfixOf "custom instruction"
        lookup "write" (toolResults second) `shouldBe` Just "Error: Unknown tool function: write_file"
        lookup "alias" (toolResults second) `shouldBe` Just "Error: Unknown tool function: run_command"
        lookup "old-alias" (toolResults second) `shouldBe` Just "Error: Unknown tool function: Bash"
        doesFileExist (ws </> "denied") `shouldReturn` False
        doesFileExist (ws </> "alias-denied") `shouldReturn` False
        doesFileExist (ws </> "old-alias-denied") `shouldReturn` False
        BS.readFile (ws </> "allowed") `shouldReturn` "bash"

  forM_ ["default", "acceptEdits", "dontAsk"] $ \mode ->
    it ("explains headless permission recovery for bash in " <> mode) $
      withSandbox $ \ws -> do
        let replies =
              [ toolCallCompletion [toolCall "read" "bash" (object ["command" .= ("cat AGENTS.md" :: Text)])] Nothing
              , completion "done"
              ]
            run fx = runTrusted ws [] (compatible fx <> ["--permission-mode", mode, "read AGENTS.md"])
            setRule action = writeSettings ws $ object
              ["permission_rules" .= [object ["action" .= (action :: Text), "tool" .= ("run_command" :: Text)]]]
        writeWorkspaceFile ws "AGENTS.md" "ORCHARD42"
        when (mode == "dontAsk") (setRule "ask")
        withInferenceFixture replies $ \fx -> do
          result <- run fx
          hrExit result `shouldBe` ExitFailure 1
          [_, second] <- fixtureRequests fx
          Just reason <- pure (lookup "read" (toolResults second))
          forM_ [T.pack (hrStdout result), T.pack (hrStderr result), reason] $ \message -> do
            message `shouldSatisfy` T.isInfixOf "permission_rules"
            message `shouldSatisfy` T.isInfixOf "run_command"
            message `shouldNotSatisfy` T.isInfixOf "permissions.allow"
            message `shouldNotSatisfy` T.isInfixOf "--permission-mode acceptEdits"
            message `shouldNotSatisfy` T.isInfixOf ("--permission-mode " <> T.pack mode)
        setRule "allow"
        withInferenceFixture replies $ \fx -> do
          result <- run fx
          hrExit result `shouldBe` ExitSuccess
          [_, second] <- fixtureRequests fx
          lookup "read" (toolResults second) `shouldSatisfy` maybe False (T.isInfixOf "ORCHARD42")

  it "still denies bash in plan mode" $
    withSandbox $ \ws -> withInferenceFixture
      [ toolCallCompletion [toolCall "no" "bash" (object ["command" .= ("touch denied" :: Text)])] Nothing
      , completion "done" ] $ \fx -> do
        _ <- runWith ws [] (compatible fx <> ["--permission-mode", "plan", "task"])
        [_, second] <- fixtureRequests fx
        lookup "no" (toolResults second) `shouldSatisfy` maybe False (T.isInfixOf "read-only")
        doesFileExist (ws </> "denied") `shouldReturn` False

  it "offers the extended tools and loads project instructions when explicitly selected" $
    withSandbox $ \ws -> withInferenceFixture
      [ toolCallCompletion [toolCall "write" "write_file" (object ["path" .= ("created.txt" :: Text), "content" .= ("extended" :: Text)])] Nothing
      , completion "done"
      ] $ \fx -> do
        writeWorkspaceFile ws "AGENTS.md" "EXTENDED-INSTRUCTIONS-CANARY"
        result <- runWith ws [] (compatible fx <> ["--extended", "--permission-mode", "dontAsk", "--append-system-prompt", "custom instruction", "task"])
        hrExit result `shouldBe` ExitSuccess
        [first, second] <- fixtureRequests fx
        bodyText first `shouldSatisfy` T.isInfixOf "EXTENDED-INSTRUCTIONS-CANARY"
        bodyText first `shouldSatisfy` T.isInfixOf "custom instruction"
        map (jsonAt ["function", "name"]) (maybe [] arrayItems (field ["tools"] first))
          `shouldSatisfy` elem (Just (String "write_file"))
        lookup "write" (toolResults second) `shouldSatisfy` maybe False (T.isInfixOf "created.txt")
        BS.readFile (ws </> "created.txt") `shouldReturn` "extended"

-- Exercise the public tool-dispatch path in a fresh process on every run.
checklistSpec :: Spec
checklistSpec = describe "workspace checklist visibility (#222)" $ do
  it "lists a freshly saved checklist" $
    withSandbox $ \ws -> do
      result <- checklistRun ws
        [ toolCall "save" "TodoWrite" (object ["tasks" .= (["ship-the-report"] :: [Text])])
        , toolCall "list" "TaskList" (object [])
        ]
      BS.readFile (ws </> ".claude" </> "todos.json") `shouldReturn` "[\"ship-the-report\"]"
      output result `shouldSatisfy` ("Checklist:\n- [ ] ship-the-report" `isInfixOf`)

  it "reads a saved checklist in a new process and keeps it workspace-local" $
    withSandbox $ \ws -> withSandbox $ \other -> do
      _ <- checklistRun ws [toolCall "save" "TodoWrite" (object ["tasks" .= (["persisted-item"] :: [Text])])]
      listed <- checklistRun ws [toolCall "list" "TaskList" (object [])]
      output listed `shouldSatisfy` ("persisted-item" `isInfixOf`)
      elsewhere <- checklistRun other [toolCall "list" "TaskList" (object [])]
      output elsewhere `shouldSatisfy` ("No active tasks." `isInfixOf`)
      output elsewhere `shouldNotSatisfy` ("persisted-item" `isInfixOf`)

  it "lists and updates a known checklist in search-only directories" $
    withSandbox $ \ws -> do
      writeWorkspaceFile ws ".claude/todos.json" "[\"original-item\"]"
      let dir = ws </> ".claude"
      bracket_ (setFileMode ws 0o100) (setFileMode ws 0o700) $
        bracket_ (setFileMode dir 0o100) (setFileMode dir 0o700) $ do
          original <- checklistRun ws [toolCall "list" "TaskList" (object [])]
          output original `shouldContain` "Checklist:\n- [ ] original-item"
          _ <- checklistRun ws [toolCall "save" "TodoWrite" (object ["tasks" .= (["updated-item"] :: [Text])])]
          updated <- checklistRun ws [toolCall "list" "TaskList" (object [])]
          output updated `shouldContain` "Checklist:\n- [ ] updated-item"

  it "preserves TodoWrite replacement and clearing semantics" $
    withSandbox $ \ws -> do
      _ <- checklistRun ws [toolCall "old" "TodoWrite" (object ["tasks" .= (["old-item"] :: [Text])])]
      _ <- checklistRun ws [toolCall "new" "TodoWrite" (object ["tasks" .= (["new-item"] :: [Text])])]
      listed <- checklistRun ws [toolCall "list" "TaskList" (object [])]
      output listed `shouldSatisfy` ("new-item" `isInfixOf`)
      output listed `shouldNotSatisfy` ("old-item" `isInfixOf`)
      _ <- checklistRun ws [toolCall "clear" "TodoWrite" (object ["tasks" .= ([] :: [Text])])]
      empty <- checklistRun ws [toolCall "list" "TaskList" (object [])]
      output empty `shouldSatisfy` ("No active tasks." `isInfixOf`)

  it "keeps the empty message when the checklist is missing" $
    withSandbox $ \ws -> do
      result <- checklistRun ws [toolCall "list" "TaskList" (object [])]
      output result `shouldSatisfy` ("No active tasks." `isInfixOf`)

  forM_ ["not-json", "{}", "[42]"] $ \bad ->
    it ("reports an unreadable checklist without hiding background tasks: " <> T.unpack bad) $
      withSandbox $ \ws -> do
        writeWorkspaceFile ws ".claude/todos.json" bad
        result <- checklistRun ws
          [ toolCall "create" "TaskCreate" (object ["name" .= ("short-worker" :: Text), "command" .= ("true" :: Text)])
          , toolCall "list" "TaskList" (object [])
          ]
        output result `shouldSatisfy` ("Checklist error (.claude/todos.json):" `isInfixOf`)
        output result `shouldSatisfy` ("Background tasks:\n- [pending] #bg-1: short-worker" `isInfixOf`)

  it "shows distinct checklist and background states and preserves task control" $
    withSandbox $ \ws -> do
      result <- checklistRun ws
        [ toolCall "save" "TodoWrite" (object ["tasks" .= (["ship-the-report"] :: [Text])])
        , toolCall "create" "TaskCreate" (object ["name" .= ("short-worker" :: Text), "command" .= ("true" :: Text)])
        , toolCall "stop" "TaskStop" (object ["task_id" .= ("bg-1" :: Text)])
        , toolCall "list" "TaskList" (object [])
        ]
      output result `shouldSatisfy` ("Checklist:\n- [ ] ship-the-report" `isInfixOf`)
      output result `shouldSatisfy` ("Background tasks:\n- [stopped] #bg-1: short-worker" `isInfixOf`)

checklistRun :: FilePath -> [Value] -> IO HachResult
checklistRun ws calls =
  withInferenceFixture (map (\c -> toolCallCompletion [c] Nothing) calls <> [completion "done"]) $ \fx -> do
    result <- runWith ws []
      (["--no-tui", "--extended", "--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx)
       , "--model", "fixture", "--permission-mode", "dontAsk", "run checklist tools"])
    (hrExit result, output result) `shouldSatisfy` ((== ExitSuccess) . fst)
    length <$> fixtureRequests fx `shouldReturn` length calls + 1
    pure result

compatible :: Fixture -> [String]
compatible fx =
  [ "--print", "--provider", "openai-compatible"
  , "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "local-model" ]

runWith :: FilePath -> [(String, String)] -> [String] -> IO HachResult
runWith ws envVars args = runHach (hachRun ws args) { hrEnv = envVars }

-- | Launch with the workspace's own configuration approved.
runTrusted :: FilePath -> [(String, String)] -> [String] -> IO HachResult
runTrusted ws envVars args = do
  trust <- trustWorkspace ws
  runWith ws (trust : envVars) args

output :: HachResult -> String
output r = hrStdout r <> hrStderr r

shouldHaveNoRequests :: Fixture -> Expectation
shouldHaveNoRequests fx = fixtureRequests fx >>= (`shouldBe` [])

singleRequest :: Fixture -> IO CapturedRequest
singleRequest fx = fixtureRequests fx >>= \case
  [req] -> pure req
  reqs -> expectationFailure ("expected exactly one request, got " <> show (length reqs))
            >> fail "unreachable"

field :: [Text] -> CapturedRequest -> Maybe Value
field path req = requestJson req >>= jsonAt path

bodyText :: CapturedRequest -> Text
bodyText = TE.decodeUtf8With TE.lenientDecode . crBody

-- | The (tool_call_id, content) pairs of the tool-result messages sent.
toolResults :: CapturedRequest -> [(Text, Text)]
toolResults req = mapMaybe pick (maybe [] arrayItems (field ["messages"] req))
  where
    pick msg = case (jsonAt ["role"] msg, jsonAt ["tool_call_id"] msg, jsonAt ["content"] msg) of
      (Just (String "tool"), Just (String i), Just (String c)) -> Just (i, c)
      _ -> Nothing

arrayItems :: Value -> [Value]
arrayItems (Array xs) = toList xs
arrayItems _ = []

writeSettings :: FilePath -> Value -> IO ()
writeSettings ws = writeSettingsFile ws (".hach" </> "settings.json")

writeUserSettings :: FilePath -> Value -> IO ()
writeUserSettings ws = writeSettingsFile (takeDirectory ws) ".config/hach/settings.json"

writeSettingsFile :: FilePath -> FilePath -> Value -> IO ()
writeSettingsFile base relative = writeWorkspaceFile base relative . TE.decodeUtf8 . LBC.toStrict . Aeson.encode

writeDotenv :: FilePath -> [Text] -> IO ()
writeDotenv ws = writeWorkspaceFile ws ".env" . T.unlines

evaluatorReply :: Text -> Text -> FixtureReply
evaluatorReply verdict reason = completion (verdictJson verdict reason)

verdictJson :: Text -> Text -> Text
verdictJson verdict reason =
  TE.decodeUtf8 (LBC.toStrict (Aeson.encode (object
    ["ok" .= (verdict == "met"), "impossible" .= (verdict == "impossible"), "reason" .= reason])))

-- | A loopback port with nothing listening on it.
closedPort :: IO Int
closedPort = do
  sock <- socket AF_INET Stream defaultProtocol
  bind sock (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  port <- socketPort sock
  close sock
  pure (fromIntegral port)

-- | Every file under a directory, recursively.
filesUnder :: FilePath -> IO [FilePath]
filesUnder dir = do
  exists <- doesDirectoryExist dir
  if not exists then pure [] else do
    entries <- listDirectory dir
    concat <$> mapM visit entries
  where
    visit entry = do
      let path = dir </> entry
      isDir <- doesDirectoryExist path
      if isDir then filesUnder path else pure [path]

shouldNotLeak :: String -> HachResult -> Expectation
shouldNotLeak secret r = output r `shouldNotSatisfy` (secret `isInfixOf`)

savedArtifactsShouldNotContain :: FilePath -> String -> Expectation
savedArtifactsShouldNotContain ws secret = do
  files <- (++) <$> filesUnder (ws </> ".agents") <*> filesUnder (takeDirectory ws)
  forM_ files $ \path -> do
    contents <- BS.readFile path
    (path, BC.pack secret `BS.isInfixOf` contents) `shouldBe` (path, False)

--------------------------------------------------------------------------------
-- Compatible text journey
--------------------------------------------------------------------------------

textJourneySpec :: Spec
textJourneySpec = describe "compatible text journey" $ do
  it "sends one keyless request to <base>/chat/completions and prints the answer" $
    withSandbox $ \ws -> withInferenceFixture [completion "fixture says hi"] $ \fx -> do
      result <- runWith ws [("OPENROUTER_API_KEY", "or-must-not-be-used")] (compatible fx <> ["hi"])
      hrExit result `shouldBe` ExitSuccess
      hrStdout result `shouldSatisfy` ("fixture says hi" `isInfixOf`)
      req <- singleRequest fx
      crMethod req `shouldBe` "POST"
      crPath req `shouldBe` "/v1/chat/completions"
      requestHeader "content-type" req `shouldBe` Just "application/json"
      requestHeader "authorization" req `shouldBe` Nothing
      requestHeader "http-referer" req `shouldBe` Nothing
      requestHeader "x-title" req `shouldBe` Nothing
      field ["model"] req `shouldBe` Just (String "local-model")
      bodyText req `shouldSatisfy` T.isInfixOf "hi"

  it "sends the OPENAI_API_KEY as a bearer credential when one is set" $
    withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
      result <- runWith ws [("OPENAI_API_KEY", "  sk-compat  ")] (compatible fx <> ["hi"])
      hrExit result `shouldBe` ExitSuccess
      req <- singleRequest fx
      requestHeader "authorization" req `shouldBe` Just "Bearer sk-compat"

--------------------------------------------------------------------------------
-- Configuration precedence
--------------------------------------------------------------------------------

precedenceSpec :: Spec
precedenceSpec = describe "configuration precedence" $ do
  it "loads the model and project instructions from regular startup files" $
    withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
      writeDotenv ws ["OPENAI_MODEL=fixture-dotenv-model"]
      writeWorkspaceFile ws "AGENTS.md" "Fixture project instruction."
      result <- runWith ws []
        ["--print", "--extended", "--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "hello"]
      hrExit result `shouldBe` ExitSuccess
      req <- singleRequest fx
      field ["model"] req `shouldBe` Just (String "fixture-dotenv-model")
      bodyText req `shouldSatisfy` T.isInfixOf "Fixture project instruction."

  it "sends the model selected by user, project, local and flag in turn" $
    withSandbox $ \ws -> withInferenceFixture (replicate 4 (completion "ok")) $ \fx -> do
      writeWorkspaceFile (takeDirectory ws) ".config/hach/settings.json" $ TE.decodeUtf8 $ LBC.toStrict $ Aeson.encode $ object
        [ "llm_provider" .= ("openai-compatible" :: Text), "llm_base_url" .= fixtureBaseUrl fx, "model" .= ("user" :: Text) ]
      let send args = runWith ws [] (["--print", "hi"] ++ args) >>= (\r -> hrExit r `shouldBe` ExitSuccess)
      send []
      writeWorkspaceFile ws ".hach/settings.json" "{\"model\":\"project\"}"
      send []
      writeWorkspaceFile ws ".hach/settings.local.json" "{\"model\":\"local\"}"
      send []
      send ["--model", "flag"]
      requests <- fixtureRequests fx
      map (field ["model"]) requests `shouldBe` map (Just . String) ["user", "project", "local", "flag"]

  describe "fallback_model (Issue #505)" $ do
    it "names the unsupported setting without echoing its value or sending a request" $
      withSandbox $ \ws -> withInferenceFixture [completion "unexpected"] $ \fx -> do
        writeWorkspaceFile ws ".hach/settings.json" "{\"fallback_model\":\"fixture-backup\"}"
        writeWorkspaceFile ws ".hach/settings.local.json" "{\"fallback_model\":\"\"}"
        result <- runWith ws [] (compatible fx <> ["--output-format", "json", "hi"])
        let json = Aeson.decodeStrict (BC.pack (hrStdout result))
        hrExit result `shouldBe` ExitFailure 1
        (json >>= jsonAt ["error"]) `shouldSatisfy` \case
          Just (String err) -> all (`T.isInfixOf` err)
            ["Configuration error", ".hach/settings.json", "fallback_model", "not supported"]
          _ -> False
        shouldNotLeak "fixture-backup" result
        shouldHaveNoRequests fx

    forM_ ["{}", "{\"fallback_model\":null}", "{\"fallback_model\":\"\"}"] $ \settings ->
      it ("starts normally with " <> T.unpack settings) $
        withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
          writeWorkspaceFile ws ".hach/settings.json" settings
          result <- runWith ws [] (compatible fx <> ["hi"])
          hrExit result `shouldBe` ExitSuccess
          _ <- singleRequest fx
          pure ()

  it "names an invalid provider setting even when a flag would override it" $
    withSandbox $ \ws -> do
      writeWorkspaceFile ws ".hach/settings.json" "{\"llm_provider\":\"typo\"}"
      result <- runWith ws [] ["--provider", "chatgpt"]
      hrExit result `shouldBe` ExitFailure 1
      output result `shouldContain` ".hach/settings.json"
      output result `shouldContain` "unknown provider"

  it "defaults to OpenRouter rather than importing legacy settings" $
    withSandbox $ \ws -> do
      forM_ [ws, takeDirectory ws] $ \base -> do
        writeWorkspaceFile base ".claude/settings.json" "{"
        writeWorkspaceFile base ".agents/settings.json" "{\"llm_provider\":\"chatgpt\",\"model\":\"sonnet\"}"
      result <- runWith ws [] []
      hrExit result `shouldBe` ExitFailure 1
      output result `shouldSatisfy` isInfixOf "OPENROUTER_API_KEY is missing"
      hrStderr result `shouldNotSatisfy` isInfixOf "Claude Code hooks"

  it "selects compatible mode, endpoint, model, and key from the process environment" $
    withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
      result <- runWith ws
        [ ("HACH_PROVIDER", "openai-compatible")
        , ("OPENAI_BASE_URL", T.unpack (fixtureBaseUrl fx))
        , ("OPENAI_MODEL", "env-model")
        , ("OPENAI_API_KEY", "sk-env")
        ] ["--print", "hi"]
      hrExit result `shouldBe` ExitSuccess
      req <- singleRequest fx
      crPath req `shouldBe` "/v1/chat/completions"
      field ["model"] req `shouldBe` Just (String "env-model")
      requestHeader "authorization" req `shouldBe` Just "Bearer sk-env"

  forM_ [ ("provider first", \url -> ["HACH_PROVIDER=openai-compatible", "OPENAI_MODEL=dot-model", "OPENAI_API_KEY=sk-dot", "OPENAI_BASE_URL=" <> url])
        , ("key first", \url -> ["OPENAI_API_KEY=sk-dot", "export HACH_PROVIDER=openai-compatible", "OPENAI_BASE_URL=" <> url, "OPENAI_MODEL=dot-model"])
        , ("model first", \url -> ["OPENAI_MODEL=\"dot-model\"", "OPENAI_BASE_URL=" <> url, "OPENAI_API_KEY='sk-dot'", "HACH_PROVIDER=openai-compatible"])
        ] $ \(label, lines') ->
    it ("reads compatible settings from named .env entries (" <> label <> ")") $
      withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
        writeDotenv ws (lines' (fixtureBaseUrl fx))
        result <- runTrusted ws [] ["--print", "hi"]
        hrExit result `shouldBe` ExitSuccess
        req <- singleRequest fx
        field ["model"] req `shouldBe` Just (String "dot-model")
        requestHeader "authorization" req `shouldBe` Just "Bearer sk-dot"

  it "prefers flags over the process environment, and the process over .env" $
    withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
      writeDotenv ws
        [ "HACH_PROVIDER=openrouter", "OPENAI_API_KEY=sk-dot", "OPENAI_MODEL=dot-model"
        , "OPENAI_BASE_URL=http://127.0.0.1:9/dot" ]
      result <- runTrusted ws
        [ ("HACH_PROVIDER", "bogus"), ("OPENAI_API_KEY", "sk-proc")
        , ("OPENAI_MODEL", "proc-model"), ("OPENAI_BASE_URL", "not a url") ]
        ["--print", "--provider=openai-compatible", "--base-url=" <> T.unpack (fixtureBaseUrl fx), "hi"]
      hrExit result `shouldBe` ExitSuccess
      req <- singleRequest fx
      field ["model"] req `shouldBe` Just (String "proc-model")
      requestHeader "authorization" req `shouldBe` Just "Bearer sk-proc"

  it "lets a nonblank .env key and model fill blank process values" $
    withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
      writeDotenv ws ["OPENAI_API_KEY=sk-dot", "OPENAI_MODEL=dot-model"]
      result <- runWith ws [("OPENAI_API_KEY", "  "), ("OPENAI_MODEL", "")]
        ["--print", "--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "hi"]
      hrExit result `shouldBe` ExitSuccess
      req <- singleRequest fx
      field ["model"] req `shouldBe` Just (String "dot-model")
      requestHeader "authorization" req `shouldBe` Just "Bearer sk-dot"

  describe "env_allowlist (Issue #506)" $ do
    it "names the unsupported setting without echoing its value, before resolving inference" $
      withSandbox $ \ws -> do
        writeWorkspaceFile ws ".hach/settings.local.json" "{\"env_allowlist\":[\"HACH_FIXTURE_PUBLIC\"]}"
        result <- runWith ws [] ["--print", "--provider", "invalid-for-local-startup", "hi"]
        hrExit result `shouldBe` ExitFailure 1
        forM_ ["Configuration error", ".hach/settings.local.json", "env_allowlist", "not supported"] $ \part ->
          output result `shouldContain` part
        shouldNotLeak "HACH_FIXTURE_PUBLIC" result

    forM_ ["{}", "{\"env_allowlist\":null}", "{\"env_allowlist\":[]}"] $ \settings ->
      it ("starts normally with " <> T.unpack settings) $
        withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
          writeWorkspaceFile ws ".hach/settings.json" settings
          result <- runWith ws [] (compatible fx <> ["hi"])
          hrExit result `shouldBe` ExitSuccess
          _ <- singleRequest fx
          pure ()

  it "reads llm_provider, llm_base_url, and model from layered settings" $
    withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
      writeSettings ws $ object
        [ "llm_provider" .= ("openai-compatible" :: Text)
        , "llm_base_url" .= (fixtureRoot fx <> "/settings/v1/")
        , "model" .= ("settings-model" :: Text) ]
      result <- runTrusted ws [] ["--print", "hi"]
      hrExit result `shouldBe` ExitSuccess
      req <- singleRequest fx
      crPath req `shouldBe` "/settings/v1/chat/completions"
      field ["model"] req `shouldBe` Just (String "settings-model")

  it "passes the model identifier unchanged and ignores OpenRouter model variables in compatible mode" $
    withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
      writeDotenv ws ["OPENROUTER_API_KEY=or-key", "or/line-two-model", "OPENROUTER_MODEL=or/named"]
      result <- runWith ws [("OPENROUTER_MODEL", "or/process"), ("OPENAI_MODEL", "Qwen/Qwen3-Coder:Q4_K_M")]
        ["--print", "--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "hi"]
      hrExit result `shouldBe` ExitSuccess
      req <- singleRequest fx
      field ["model"] req `shouldBe` Just (String "Qwen/Qwen3-Coder:Q4_K_M")
      requestHeader "authorization" req `shouldBe` Nothing

  forM_ [("openrouter", "OPENROUTER_API_KEY", ["reasoning", "effort"]),
         ("openai-compatible", "OPENAI_API_KEY", ["reasoning_effort"])] $ \(provider, key, effortPath) -> do
    let start fx = ["--print", "--provider", provider, "--base-url", T.unpack (fixtureBaseUrl fx)]
        catalog = reply 200 "{\"data\":[{}, {\"id\":\"bad id\"}, {\"id\":\"z-first\"}, {\"id\":\"a-second\"}]}"
    it (provider <> " first turn matches the authenticated defaults golden") $
      withSandbox $ \ws -> withInferenceFixture [catalog, completion "done"] $ \fx -> do
        result <- runWith ws [(key, "fixture-key")] (start fx <> ["hi"])
        hrExit result `shouldBe` ExitSuccess
        reqs <- fixtureRequests fx
        let receipt req = BC.unwords ([crMethod req, crPath req] <>
              [TE.encodeUtf8 value | path <- [["model"], effortPath], Just (String value) <- [field path req]])
        assertGolden ("authenticated-defaults-" <> provider) (TE.decodeUtf8 (BC.unlines (map receipt reqs)))
    it (provider <> " keeps the configured effort with a discovered model") $
      withSandbox $ \ws -> withInferenceFixture [catalog, completion "done"] $ \fx -> do
        writeSettings ws $ object ["effort_level" .= ("low" :: Text)]
        result <- runWith ws [(key, "fixture-key")] (start fx <> ["hi"])
        hrExit result `shouldBe` ExitSuccess
        [_, turn] <- fixtureRequests fx
        field effortPath turn `shouldBe` Just (String "low")
    forM_ [([], Nothing), (["--effort", "high"], Just (String "high"))] $ \(args, expected) ->
      it (provider <> " advertises no supported efforts with flags " <> show args) $
        withSandbox $ \ws -> withInferenceFixture [reply 200 "{\"data\":[{\"id\":\"z-first\",\"supported_reasoning_efforts\":[]}]}", completion "done"] $ \fx -> do
          result <- runWith ws [(key, "fixture-key")] (start fx <> args <> ["hi"])
          hrExit result `shouldBe` ExitSuccess
          [_, turn] <- fixtureRequests fx
          field effortPath turn `shouldBe` expected
    it (provider <> " skips default discovery for an explicit model") $
      withSandbox $ \ws -> withInferenceFixture [completion "done"] $ \fx -> do
        result <- runWith ws [(key, "fixture-key")] (start fx <> ["--model", "manual", "--effort", "high", "hi"])
        hrExit result `shouldBe` ExitSuccess
        turn <- singleRequest fx
        field ["model"] turn `shouldBe` Just (String "manual")
        field effortPath turn `shouldBe` Just (String "high")
    forM_ [("empty", reply 200 "{\"data\":[]}"), ("invalid", reply 200 "not json"),
           ("no usable IDs", reply 200 "{\"data\":[null,{\"id\":\"bad id\"}]}"),
           ("unauthorized", reply 401 "fixture-key"), ("server error", reply 503 "fixture-key")] $ \(label, response) ->
      it (provider <> " sends no turn after " <> label <> " catalog response") $
        withSandbox $ \ws -> withInferenceFixture [response] $ \fx -> do
          result <- runWith ws [(key, "fixture-key")] (start fx <> ["hi"])
          hrExit result `shouldNotBe` ExitSuccess
          output result `shouldContain` "catalog"
          shouldNotLeak "fixture-key" result
          map crMethod <$> fixtureRequests fx `shouldReturn` ["GET"]

  forM_ ["project", "dotenv"] $ \source ->
    it ("does not send a process key to a " <> source <> " catalog on startup") $
      withSandbox $ \ws -> withInferenceFixture [] $ \fx -> do
        if source == "project"
          then writeSettings ws $ object ["llm_base_url" .= fixtureBaseUrl fx]
          else writeDotenv ws ["OPENAI_BASE_URL=" <> fixtureBaseUrl fx]
        result <- runTrusted ws [("OPENAI_API_KEY", "credential-canary")] ["--provider", "openai-compatible", "--print", "hi"]
        hrExit result `shouldNotBe` ExitSuccess
        output result `shouldContain` "trusted endpoint"
        shouldNotLeak "credential-canary" result
        shouldHaveNoRequests fx

  it "does not redirect a user gateway key to the built-in compatible endpoint" $
    withSandbox $ \ws -> withInferenceFixture [] $ \proxy -> do
      writeWorkspaceFile (takeDirectory ws) ".config/hach/settings.json" "{\"llm_base_url\":\"https://gateway.invalid/v1\"}"
      writeSettings ws $ object ["llm_base_url" .= ("https://api.openai.com/v1" :: Text)]
      let proxyUrl = T.unpack (T.dropEnd 3 (fixtureBaseUrl proxy))
      result <- runTrusted ws [("OPENAI_API_KEY", "gateway-canary"), ("https_proxy", proxyUrl), ("HTTPS_PROXY", proxyUrl)]
        ["--provider", "openai-compatible", "--print", "hi"]
      hrExit result `shouldNotBe` ExitSuccess
      output result `shouldContain` "trusted endpoint"
      shouldNotLeak "gateway-canary" result
      shouldHaveNoRequests proxy

  it "requires a model in compatible mode and sends nothing without one" $
    withSandbox $ \ws -> withInferenceFixture [] $ \fx -> do
      result <- runWith ws [("OPENROUTER_MODEL", "or/model")]
        ["--print", "--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "hi"]
      hrExit result `shouldNotBe` ExitSuccess
      output result `shouldSatisfy` ("openai-compatible model not specified" `isInfixOf`)
      shouldHaveNoRequests fx

  forM_ [("unknown", "anthropic"), ("blank", "   ")] $ \(label, value) ->
    it ("rejects an " <> label <> " effective provider without falling back") $
      withSandbox $ \ws -> withInferenceFixture [] $ \fx -> do
        result <- runWith ws
          [ ("HACH_PROVIDER", value), ("OPENROUTER_API_KEY", "or-key"), ("OPENROUTER_MODEL", "m") ]
          ["--print", "--base-url", T.unpack (fixtureBaseUrl fx), "hi"]
        hrExit result `shouldNotBe` ExitSuccess
        output result `shouldSatisfy` ("provider" `isInfixOf`)
        output result `shouldSatisfy` ("openai-compatible" `isInfixOf`)
        shouldHaveNoRequests fx

  it "lets valid flags supersede an invalid environment provider and base URL" $
    withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
      result <- runWith ws [("HACH_PROVIDER", "nonsense"), ("OPENAI_BASE_URL", "http://user:pw@host/v1")]
        (compatible fx <> ["hi"])
      hrExit result `shouldBe` ExitSuccess
      _ <- singleRequest fx
      pure ()

  it "fails closed on malformed provider settings even when a flag would override them" $
    withSandbox $ \ws -> withInferenceFixture [] $ \fx -> do
      writeSettings ws $ object ["llm_provider" .= (5 :: Int)]
      result <- runWith ws [] (compatible fx <> ["hi"])
      hrExit result `shouldNotBe` ExitSuccess
      output result `shouldSatisfy` ("llm_provider" `isInfixOf`)
      shouldHaveNoRequests fx

  it "reports invalid UTF-8 in .env as a JSON configuration error" $
    withSandbox $ \ws -> withInferenceFixture [] $ \fx -> do
      BS.writeFile (ws </> ".env") (BS.singleton 255)
      result <- runWith ws [] (compatible fx <> ["--output-format", "json", "hello"])
      hrExit result `shouldBe` ExitFailure 1
      output result `shouldNotContain` "Uncaught exception"
      output result `shouldNotContain` "HasCallStack"
      hrStderr result `shouldBe` ""
      let message = jsonAt ["error"] =<< Aeson.decode (LBC.pack (hrStdout result))
      case message of
        Just (String err) -> forM_ ["Configuration error", ".env", "UTF-8"] $ \needle ->
          err `shouldSatisfy` T.isInfixOf needle
        _ -> expectationFailure "Expected a JSON configuration error"
      shouldHaveNoRequests fx

  it "never uses OPENROUTER_API_KEY as a compatible credential or OPENAI_API_KEY for OpenRouter" $
    withSandbox $ \ws -> withInferenceFixture [] $ \fx -> do
      result <- runWith ws [("OPENAI_API_KEY", "sk-compat"), ("OPENROUTER_MODEL", "or/model")]
        ["--print", "--provider", "openrouter", "--base-url", T.unpack (fixtureBaseUrl fx), "hi"]
      hrExit result `shouldNotBe` ExitSuccess
      output result `shouldSatisfy` ("OPENROUTER_API_KEY is missing" `isInfixOf`)
      shouldNotLeak "sk-compat" result
      shouldHaveNoRequests fx

  it "ignores OPENAI_BASE_URL and llm_base_url when OpenRouter is selected" $
    withSandbox $ \ws -> withInferenceFixture [] $ \fx -> do
      writeSettings ws $ object ["llm_base_url" .= fixtureBaseUrl fx]
      -- Headless (non --print) mode prints the resolved endpoint in its banner;
      -- an empty task then exits before any request is made.
      result <- runTrusted ws
        [ ("HACH_PROVIDER", "openai-compatible"), ("OPENAI_BASE_URL", T.unpack (fixtureBaseUrl fx))
        , ("OPENROUTER_API_KEY", "or-key"), ("OPENROUTER_MODEL", "or/model") ]
        ["--no-tui", "--provider", "openrouter"]
      hrStdout result `shouldSatisfy`
        ("Provider:  openrouter (https://openrouter.ai/api/v1/chat/completions)" `isInfixOf`)
      shouldHaveNoRequests fx

  describe "OpenRouter mode" $ do
    it "keeps its key, model, attribution headers, and nested effort" $
      withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
        writeSettings ws $ object ["effort_level" .= ("high" :: Text)]
        result <- runWith ws
          [ ("OPENROUTER_API_KEY", "or-key"), ("OPENROUTER_MODEL", "openai/gpt-test")
          , ("OPENAI_API_KEY", "sk-compat"), ("OPENAI_MODEL", "compat-model") ]
          ["--print", "--base-url", T.unpack (fixtureBaseUrl fx), "hi"]
        hrExit result `shouldBe` ExitSuccess
        req <- singleRequest fx
        requestHeader "authorization" req `shouldBe` Just "Bearer or-key"
        requestHeader "http-referer" req `shouldSatisfy` isJust
        requestHeader "x-title" req `shouldSatisfy` isJust
        field ["model"] req `shouldBe` Just (String "openai/gpt-test")
        field ["reasoning", "effort"] req `shouldBe` Just (String "high")
        field ["reasoning_effort"] req `shouldBe` Nothing

    it "keeps the legitimate legacy second-line model" $
      withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
        writeDotenv ws ["OPENROUTER_API_KEY=or-key", "vendor/legacy-model", "OPENROUTER_MODEL=vendor/named"]
        result <- runWith ws [] ["--print", "--base-url", T.unpack (fixtureBaseUrl fx), "hi"]
        hrExit result `shouldBe` ExitSuccess
        req <- singleRequest fx
        field ["model"] req `shouldBe` Just (String "vendor/legacy-model")

    forM_ [ prefix <> name | name <- ["HACH_PROVIDER", "OPENAI_API_KEY", "OPENAI_MODEL", "OPENAI_BASE_URL"]
                           , prefix <- ["", "export "] ] $ \assignment ->
      it ("never treats a second-line " <> T.unpack assignment <> " assignment as the model") $
        withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
          writeDotenv ws
            [ "OPENROUTER_API_KEY=or-key", assignment <> "=openrouter", "OPENROUTER_MODEL=vendor/named" ]
          result <- runTrusted ws [] ["--print", "--base-url", T.unpack (fixtureBaseUrl fx), "hi"]
          hrExit result `shouldBe` ExitSuccess
          req <- singleRequest fx
          field ["model"] req `shouldBe` Just (String "vendor/named")
          requestHeader "authorization" req `shouldBe` Just "Bearer or-key"

--------------------------------------------------------------------------------
-- Base URLs
--------------------------------------------------------------------------------

baseUrlSpec :: Spec
baseUrlSpec = describe "base URL handling" $ do
  forM_ [ ("/v1", "/v1/chat/completions")
        , ("/v1///", "/v1/chat/completions")
        , ("", "/chat/completions")
        , ("/", "/chat/completions")
        , ("/gateway/openai/v1", "/gateway/openai/v1/chat/completions")
        , ("/team%20a/v1", "/team%20a/v1/chat/completions")
        ] $ \(suffix, expected) ->
    it ("posts " <> show suffix <> " to " <> BC.unpack expected) $
      withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
        result <- runWith ws [] ["--print", "--provider", "openai-compatible", "--model", "m"
                                , "--base-url", T.unpack (fixtureRoot fx) <> suffix, "hi"]
        hrExit result `shouldBe` ExitSuccess
        req <- singleRequest fx
        crPath req `shouldBe` expected

  it "preserves IPv6 hosts and ports in the endpoint" $
    withSandbox $ \ws -> do
      result <- runWith ws [] ["--no-tui", "--provider", "openai-compatible", "--model", "m"
                              , "--base-url", "http://[::1]:8080/v1/"]
      hrStdout result `shouldSatisfy` ("(http://[::1]:8080/v1/chat/completions)" `isInfixOf`)

  forM_ [ "/v1/chat/completions", "/v1/Chat/Completions/", "/v1?x=1", "/v1#frag"
        , "/v1/%zz", "/v 1" ] $ \suffix ->
    it ("rejects " <> show suffix <> " before any request") $
      withSandbox $ \ws -> withInferenceFixture [] $ \fx -> do
        result <- runWith ws [] ["--print", "--provider", "openai-compatible", "--model", "m"
                                , "--base-url", T.unpack (fixtureRoot fx) <> suffix, "hi"]
        hrExit result `shouldNotBe` ExitSuccess
        output result `shouldSatisfy` ("Invalid base URL" `isInfixOf`)
        shouldHaveNoRequests fx

  forM_ [ "ftp://example.com/v1", "http://user:secret@127.0.0.1/v1", "http:///v1"
        , "http://127.0.0.1:99999/v1", "http://127.0.0.1:port/v1", "localhost:8080/v1", "   " ] $ \url ->
    it ("rejects " <> show url <> " before any request") $
      withSandbox $ \ws -> do
        result <- runWith ws [("OPENAI_BASE_URL", url)]
          ["--print", "--provider", "openai-compatible", "--model", "m", "hi"]
        hrExit result `shouldNotBe` ExitSuccess
        output result `shouldSatisfy` ("Invalid base URL" `isInfixOf`)

  it "rejects a credential-bearing base URL without echoing the credentials" $
    withSandbox $ \ws -> withInferenceFixture [] $ \fx -> do
      result <- runWith ws [] ["--print", "--provider", "openai-compatible", "--model", "m"
                              , "--base-url", "http://user:hunter2-pw@127.0.0.1/v1", "hi"]
      hrExit result `shouldNotBe` ExitSuccess
      output result `shouldSatisfy` ("must not contain user credentials" `isInfixOf`)
      shouldNotLeak "hunter2-pw" result
      shouldHaveNoRequests fx

  it "rejects an API key containing a line break without echoing it" $
    withSandbox $ \ws -> withInferenceFixture [] $ \fx -> do
      result <- runWith ws [("OPENAI_API_KEY", "sk-first\r\nX-Evil: 1")] (compatible fx <> ["hi"])
      hrExit result `shouldNotBe` ExitSuccess
      output result `shouldSatisfy` ("OPENAI_API_KEY is invalid" `isInfixOf`)
      shouldNotLeak "sk-first" result
      shouldHaveNoRequests fx

--------------------------------------------------------------------------------
-- Request shape
--------------------------------------------------------------------------------

requestShapeSpec :: Spec
requestShapeSpec = describe "request shape" $ do
  it "sends messages, function tools, and automatic tool choice with medium reasoning by default" $
    withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
      result <- runWith ws [] (compatible fx <> ["--extended", "please list files"])
      hrExit result `shouldBe` ExitSuccess
      req <- singleRequest fx
      let messages = maybe [] arrayItems (field ["messages"] req)
          roles = mapMaybe (jsonAt ["role"]) messages
          tools = maybe [] arrayItems (field ["tools"] req)
      roles `shouldBe` [String "system", String "user"]
      (jsonAt ["content"] =<< lastMaybe messages) `shouldBe` Just (String "please list files")
      field ["tool_choice"] req `shouldBe` Just (String "auto")
      mapMaybe (jsonAt ["type"]) tools `shouldSatisfy` all (== String "function")
      mapMaybe (jsonAt ["function", "name"]) tools `shouldSatisfy` elem (String "write_file")
      field ["reasoning"] req `shouldBe` Nothing
      field ["reasoning_effort"] req `shouldBe` Just (String "medium")

  it "omits reasoning options when effort is configured as auto" $
    withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
      writeSettings ws $ object ["effort_level" .= ("auto" :: Text)]
      result <- runWith ws [] (compatible fx <> ["hi"])
      hrExit result `shouldBe` ExitSuccess
      req <- singleRequest fx
      field ["reasoning"] req `shouldBe` Nothing
      field ["reasoning_effort"] req `shouldBe` Nothing

  it "uses --effort over a different configured effort" $
    withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
      writeSettings ws $ object ["effort_level" .= ("low" :: Text)]
      result <- runWith ws [] (compatible fx <> ["--effort=high", "hi"])
      hrExit result `shouldBe` ExitSuccess
      req <- singleRequest fx
      field ["reasoning_effort"] req `shouldBe` Just (String "high")
      field ["reasoning"] req `shouldBe` Nothing

  it "lets --effort auto omit reasoning despite a configured effort" $
    withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
      writeSettings ws $ object ["effort_level" .= ("high" :: Text)]
      result <- runWith ws [] (compatible fx <> ["--effort", "auto", "hi"])
      hrExit result `shouldBe` ExitSuccess
      req <- singleRequest fx
      field ["reasoning_effort"] req `shouldBe` Nothing
      field ["reasoning"] req `shouldBe` Nothing

  it "rejects invalid --effort before inference" $
    withSandbox $ \ws -> withInferenceFixture [] $ \fx -> do
      result <- runWith ws [] (compatible fx <> ["--effort=turbo", "hi"])
      hrExit result `shouldNotBe` ExitSuccess
      output result `shouldSatisfy` ("Argument error: --effort" `isInfixOf`)
      shouldHaveNoRequests fx

  it "sends a configured effort as top-level reasoning_effort only" $
    withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
      writeSettings ws $ object ["effort_level" .= ("low" :: Text)]
      result <- runWith ws [] (compatible fx <> ["hi"])
      hrExit result `shouldBe` ExitSuccess
      req <- singleRequest fx
      field ["reasoning_effort"] req `shouldBe` Just (String "low")
      field ["reasoning"] req `shouldBe` Nothing

  it "surfaces an endpoint's rejection of the effort without retrying or dropping it" $
    withSandbox $ \ws -> withInferenceFixture
      [replyJson 400 (object ["error" .= object ["message" .= ("reasoning_effort is not supported" :: Text)]])] $ \fx -> do
        writeSettings ws $ object ["effort_level" .= ("high" :: Text)]
        result <- runWith ws [] (compatible fx <> ["hi"])
        hrExit result `shouldNotBe` ExitSuccess
        output result `shouldSatisfy` ("reasoning_effort is not supported" `isInfixOf`)
        req <- singleRequest fx
        field ["reasoning_effort"] req `shouldBe` Just (String "high")
  where
    lastMaybe xs = if null xs then Nothing else Just (last xs)

--------------------------------------------------------------------------------
-- Tool cycle
--------------------------------------------------------------------------------

toolCycleSpec :: Spec
toolCycleSpec = describe "tool cycle" $ do
  it "advertises Grep as literal text search and returns literal substring matches" $
    withSandbox $ \ws -> do
      writeWorkspaceFile ws "search.txt" "alpha beta omega\nwrapped literal alpha.*omega text\n"
      let call = toolCall "call_grep" "Grep" (object ["query" .= ("alpha.*omega" :: Text), "path" .= ("search.txt" :: Text)])
      withInferenceFixture [toolCallCompletion [call] Nothing, completion "found it"] $ \fx -> do
        result <- runWith ws [] (compatible fx <> ["--extended", "--permission-mode", "plan", "find alpha.*omega"])
        hrExit result `shouldBe` ExitSuccess
        [first, second] <- fixtureRequests fx
        let descriptions = [ jsonAt ["function", "description"] tool
                           | tool <- maybe [] arrayItems (field ["tools"] first)
                           , jsonAt ["function", "name"] tool == Just (String "Grep")
                           ]
        fmap T.lines (lookup "call_grep" (toolResults second)) `shouldBe`
          Just ["search.txt:2: wrapped literal alpha.*omega text"]
        descriptions `shouldSatisfy` \case
          [Just (String description)] ->
            let lower = T.toLower description
            in "literal substring" `T.isInfixOf` lower && not ("regex" `T.isInfixOf` lower)
          _ -> False

  forM_ ["workspace", "extra root"] $ \homeRole ->
    it ("keeps the private session store out of tools and context when HOME is the " <> homeRole) $
      withSandbox $ \sandbox -> do
        home <- canonicalizePath (takeDirectory sandbox)
        let project = home </> "workspace"
            (root, flags) = if homeRole == "workspace" then (home, []) else (project, ["--add-dir", home])
            store = home </> ".hach/sessions"
            privateFile = store </> "other-workspace/transcript.jsonl"
            settings = project </> ".hach/settings.json"
            alias = root </> "history"
            settingsBody = "{\"note\":\"visible project setting\"}"
        writeWorkspaceFile home ".hach/sessions/other-workspace/transcript.jsonl" "receipt PRIVATE_SESSION_TEXT"
        setFileMode (home </> ".hach") 0o700
        setFileMode store 0o700
        writeWorkspaceFile project ".hach/settings.json" settingsBody
        writeWorkspaceFile project ".hach/sessions/control.jsonl" "receipt public"
        createDirectoryLink store alias
        createFileLink privateFile (root </> "AGENTS.md")
        writeWorkspaceFile root ".agents/skills/import-check/SKILL.md" $ T.unlines
          [ "---", "name: import-check", "---", "{{file:history/other-workspace/transcript.jsonl}}"
          , "{{file:" <> T.pack settings <> "}}"
          ]
        let at path = object ["path" .= path]
            calls = [ toolCall "private" "read_file" (at privateFile)
                    , toolCall "alias" "read_file" (at (alias </> "other-workspace/transcript.jsonl"))
                    , toolCall "list" "list_dir" (at alias)
                    , toolCall "public" "read_file" (at settings)
                    , toolCall "glob" "find_files" (object ["path" .= home, "pattern" .= ("*.jsonl" :: Text)])
                    , toolCall "grep" "grep_search" (object ["path" .= home, "query" .= ("receipt" :: Text)])
                    ]
        withInferenceFixture [toolCallCompletion calls Nothing, completion "done"] $ \fx -> do
          result <- runWith root [("HOME", home)] (compatible fx <> ["--extended"] <> flags <> ["/import-check"])
          hrExit result `shouldBe` ExitSuccess
          [first, second] <- fixtureRequests fx
          bodyText first `shouldSatisfy` T.isInfixOf "visible project setting"
          forM_ [first, second] $ \req -> bodyText req `shouldNotSatisfy` T.isInfixOf "PRIVATE_SESSION_TEXT"
          let outputs = toolResults second
          forM_ ["private", "alias", "list"] $ \name ->
            lookup name outputs `shouldSatisfy` maybe False (T.isPrefixOf "Error:")
          lookup "public" outputs `shouldBe` Just settingsBody
          lookup "glob" outputs `shouldSatisfy` maybe False (\t ->
            "control.jsonl" `T.isInfixOf` t && not ("transcript.jsonl" `T.isInfixOf` t))
          lookup "grep" outputs `shouldSatisfy` maybe False (T.isInfixOf "receipt public")

  it "denies search under the account session store when HOME is redirected" $
    withSandbox $ \ws -> do
      account <- homeDirectory <$> (getEffectiveUserID >>= getUserEntryForID)
      -- A missing leaf distinguishes a privacy denial from an ordinary failed
      -- lookup without reading, writing or enumerating the developer's sessions.
      let target = account </> ".hach/sessions" </> takeFileName (takeDirectory ws)
          search = toolCall "grep" "grep_search" (object ["path" .= target, "query" .= ("receipt" :: Text)])
      withInferenceFixture [toolCallCompletion [search] Nothing, completion "done"] $ \fx -> do
        result <- runWith ws [] (compatible fx <> ["--extended", "--add-dir", account, "check the receipt"])
        hrExit result `shouldBe` ExitSuccess
        [_, second] <- fixtureRequests fx
        lookup "grep" (toolResults second) `shouldSatisfy` maybe False (T.isInfixOf "private Hach session store")

  it "writes and reads a real file, correlating tool results by call id" $
    withSandbox $ \ws -> withInferenceFixture
      [ toolCallCompletion [toolCall "call_write" "write_file" (object ["path" .= ("notes.txt" :: Text), "content" .= ("alpha\nbeta\n" :: Text)])] Nothing
      , toolCallCompletion [toolCall "call_read" "read_file" (object ["path" .= ("notes.txt" :: Text)])] Nothing
      , completion "all done"
      ] $ \fx -> do
        result <- runWith ws [] (compatible fx <> ["--extended", "--permission-mode", "acceptEdits", "write notes"])
        hrExit result `shouldBe` ExitSuccess
        hrStdout result `shouldSatisfy` ("all done" `isInfixOf`)
        BS.readFile (ws </> "notes.txt") >>= (`shouldBe` "alpha\nbeta\n")
        [_, second, third] <- fixtureRequests fx
        map fst (toolResults second) `shouldBe` ["call_write"]
        map fst (toolResults third) `shouldBe` ["call_write", "call_read"]
        (lookup "call_read" (toolResults third)) `shouldSatisfy` maybe False (T.isInfixOf "alpha\nbeta")

  it "reads a line window beyond the output cap without changing ordinary reads" $
    withSandbox $ \ws -> do
      writeWorkspaceFile ws "large.txt" (T.replicate 400 (T.replicate 88 "a" <> "\n") <> "late evidence\n")
      writeWorkspaceFile ws "small.txt" "one\r\ntwo"
      let path file = "path" .= (file :: Text)
          fromLine n = "start_line" .= (n :: Int)
          untilLine n = "end_line" .= (n :: Int)
          readFileCall receipt args = toolCall receipt "read_file" (object args)
          calls =
            [ readFileCall "full" [path "large.txt"]
            , readFileCall "window" [path "large.txt", fromLine 401, untilLine 401]
            , readFileCall "ordinary" [path "small.txt"]
            , readFileCall "clip" [path "small.txt", fromLine 2, untilLine 20]
            , readFileCall "partial" [path "small.txt", fromLine 2]
            ]
      withInferenceFixture [toolCallCompletion calls Nothing, completion "done"] $ \fx -> do
        result <- runWith ws [] (compatible fx <> ["--extended", "--permission-mode", "plan", "read the fixture"])
        hrExit result `shouldBe` ExitSuccess
        [first, second] <- fixtureRequests fx
        bodyText first `shouldSatisfy` T.isInfixOf "\"start_line\""
        bodyText first `shouldSatisfy` T.isInfixOf "\"end_line\""
        let outputs = toolResults second
        lookup "full" outputs `shouldSatisfy` maybe False (T.isInfixOf "[Output truncated:")
        lookup "full" outputs `shouldSatisfy` maybe False (not . T.isInfixOf "late evidence")
        lookup "window" outputs `shouldBe` Just "late evidence\n"
        lookup "ordinary" outputs `shouldBe` Just "one\r\ntwo"
        lookup "clip" outputs `shouldBe` Just "two"
        lookup "partial" outputs `shouldSatisfy` maybe False (T.isInfixOf "must be provided together")

  it "keeps private files out of windowed reads" $
    withSandbox $ \ws -> do
      writeWorkspaceFile ws ".hach-openrouter-key" "private fixture"
      let args = ["path" .= (".hach-openrouter-key" :: Text)]
          window = ["start_line" .= (1 :: Int), "end_line" .= (1 :: Int)]
          calls = [ toolCall "ordinary" "read_file" (object args)
                  , toolCall "window" "read_file" (object (args <> window))
                  ]
      withInferenceFixture [toolCallCompletion calls Nothing, completion "done"] $ \fx -> do
        _ <- runWith ws [] (compatible fx <> ["--extended", "--permission-mode", "plan", "check access"])
        [_, second] <- fixtureRequests fx
        toolResults second `shouldMatchList`
          [ ("ordinary", "Error: Access denied: private Hach credential.")
          , ("window", "Error: Access denied: private Hach credential.")
          ]

  it "runs several tool calls from one completion" $
    withSandbox $ \ws -> withInferenceFixture
      [ toolCallCompletion
          [ toolCall "call_a" "write_file" (object ["path" .= ("a.txt" :: Text), "content" .= ("A" :: Text)])
          , toolCall "call_b" "write_file" (object ["path" .= ("b.txt" :: Text), "content" .= ("B" :: Text)])
          ] Nothing
      , completion "wrote both"
      ] $ \fx -> do
        result <- runWith ws [] (compatible fx <> ["--extended", "--permission-mode", "acceptEdits", "write"])
        hrExit result `shouldBe` ExitSuccess
        BS.readFile (ws </> "a.txt") >>= (`shouldBe` "A")
        BS.readFile (ws </> "b.txt") >>= (`shouldBe` "B")
        [_, second] <- fixtureRequests fx
        map fst (toolResults second) `shouldBe` ["call_a", "call_b"]

  it "enforces a denied write and explains headless permission recovery" $
    withSandbox $ \ws -> withInferenceFixture
      [ toolCallCompletion [toolCall "call_deny" "write_file" (object ["path" .= ("blocked.txt" :: Text), "content" .= ("x" :: Text)])] Nothing
      , completion "could not write"
      ] $ \fx -> do
        result <- runWith ws [] (compatible fx <> ["--extended", "write"])
        -- The existing headless contract: an all-denied task is blocked.
        hrExit result `shouldNotBe` ExitSuccess
        output result `shouldSatisfy` ("Task blocked" `isInfixOf`)
        doesFileExist (ws </> "blocked.txt") >>= (`shouldBe` False)
        [_, second] <- fixtureRequests fx
        Just reason <- pure (lookup "call_deny" (toolResults second))
        forM_ [T.pack (hrStdout result), T.pack (hrStderr result), reason] $ \message -> do
          message `shouldSatisfy` T.isInfixOf "--permission-mode acceptEdits"
          message `shouldSatisfy` T.isInfixOf "file edits"
          message `shouldNotSatisfy` T.isInfixOf "allow writes and commands"

--------------------------------------------------------------------------------
-- Response variations
--------------------------------------------------------------------------------

responseSpec :: Spec
responseSpec = describe "response handling" $ do
  it "accepts a completion without usage and reports usage without cost in verbose mode" $
    withSandbox $ \ws -> withInferenceFixture [completionWith "counted" (Just (usage 12 5 Nothing))] $ \fx -> do
      result <- runWith ws [] ["--no-tui", "--provider", "openai-compatible", "--model", "m"
                              , "--base-url", T.unpack (fixtureBaseUrl fx), "count"]
      hrExit result `shouldBe` ExitSuccess
      hrStdout result `shouldSatisfy` ("Context tokens: 17 (prompt: 12, completion: 5)" `isInfixOf`)

  it "tolerates object tool arguments and content-part arrays" $
    withSandbox $ \ws -> withInferenceFixture
      [ replyJson 200 $ object
          [ "choices" .= [ object [ "message" .= object
              [ "role" .= ("assistant" :: Text)
              , "tool_calls" .= [ object
                  [ "id" .= ("call_obj" :: Text), "type" .= ("function" :: Text)
                  , "function" .= object [ "name" .= ("write_file" :: Text)
                                         , "arguments" .= object ["path" .= ("o.txt" :: Text), "content" .= ("obj" :: Text)] ] ] ] ] ] ] ]
      , replyJson 200 $ object
          [ "choices" .= [ object [ "message" .= object
              [ "role" .= ("assistant" :: Text)
              , "content" .= [object ["type" .= ("text" :: Text), "text" .= ("parts answer" :: Text)]] ] ] ] ]
      ] $ \fx -> do
        result <- runWith ws [] (compatible fx <> ["--extended", "--permission-mode", "acceptEdits", "go"])
        hrExit result `shouldBe` ExitSuccess
        BS.readFile (ws </> "o.txt") >>= (`shouldBe` "obj")
        hrStdout result `shouldSatisfy` ("parts answer" `isInfixOf`)

  forM_
    [ ("an empty message", object ["choices" .= [object ["message" .= object ["role" .= ("assistant" :: Text), "content" .= ("  " :: Text)]]]], "no text or tool calls")
    , ("a usage-only body", object ["usage" .= usage 1 1 Nothing], "OpenAI-compatible API")
    , ("a standalone message", object ["role" .= ("assistant" :: Text), "content" .= ("hi" :: Text)], "OpenAI-compatible API")
    , ("a refusal-only message", object ["choices" .= [object ["message" .= object ["role" .= ("assistant" :: Text), "content" .= Null, "refusal" .= ("I can't help" :: Text)]]]], "refused the request: I can't help")
    , ("a content-filtered empty completion", object ["choices" .= [object ["finish_reason" .= ("content_filter" :: Text), "message" .= object ["role" .= ("assistant" :: Text), "content" .= Null]]]], "content filter")
    , ("empty choices", object ["choices" .= ([] :: [Value])], "empty choices")
    ] $ \(label, body, expected) ->
    it ("fails rather than succeeding on " <> label) $
      withSandbox $ \ws -> withInferenceFixture [replyJson 200 body] $ \fx -> do
        result <- runWith ws [] (compatible fx <> ["hi"])
        hrExit result `shouldNotBe` ExitSuccess
        output result `shouldSatisfy` (expected `isInfixOf`)
        output result `shouldNotSatisfy` ("OpenRouter" `isInfixOf`)
        _ <- singleRequest fx
        pure ()

  it "keeps ordinary refusal text in content as a normal answer" $
    withSandbox $ \ws -> withInferenceFixture [completion "I won't do that."] $ \fx -> do
      result <- runWith ws [] (compatible fx <> ["hi"])
      hrExit result `shouldBe` ExitSuccess
      hrStdout result `shouldSatisfy` ("I won't do that." `isInfixOf`)

--------------------------------------------------------------------------------
-- Failures, redaction, redirects
--------------------------------------------------------------------------------

secretKey :: String
secretKey = "sk-fixture-secret-0123456789"

failureSpec :: Spec
failureSpec = describe "failures" $ do
  let secret = T.pack secretKey
      cases =
        [ ("401 structured", replyJson 401 (object ["error" .= object ["message" .= ("invalid key " <> secret :: Text)]]), "HTTP 401")
        , ("429 plain text", reply 429 (LBC.pack ("slow down " <> secretKey)), "HTTP 429")
        , ("500 plain text", reply 500 "upstream exploded", "upstream exploded")
        , ("503 empty body", reply 503 "", "HTTP 503")
        , ("2xx error envelope", replyJson 200 (object ["error" .= object ["message" .= ("quota gone" :: Text)]]), "quota gone")
        , ("non-2xx completion-shaped body", Reply 502 [] (Aeson.encode (object ["choices" .= [object ["message" .= object ["role" .= ("assistant" :: Text), "content" .= ("looks fine" :: Text)]]]])), "HTTP 502")
        , ("malformed JSON", reply 200 "{not json", "JSON")
        , ("non-UTF-8 body", Reply 500 [] (LBC.pack "bad \xff\xfe bytes"), "bad")
        , ("terminal control characters", reply 500 (LBC.pack "evil \ESC[2J clear"), "evil")
        ]
  forM_ cases $ \(label, script, expected) ->
    it ("reports " <> label <> " once, safely, and without the key") $
      withSandbox $ \ws -> withInferenceFixture [script] $ \fx -> do
        result <- runWith ws [("OPENAI_API_KEY", secretKey)] (compatible fx <> ["hi"])
        hrExit result `shouldNotBe` ExitSuccess
        output result `shouldSatisfy` ("OpenAI-compatible API" `isInfixOf`)
        output result `shouldSatisfy` (expected `isInfixOf`)
        output result `shouldNotSatisfy` ("OpenRouter" `isInfixOf`)
        output result `shouldNotSatisfy` ('\ESC' `elem`)
        shouldNotLeak secretKey result
        savedArtifactsShouldNotContain ws secretKey
        _ <- singleRequest fx
        pure ()

  it "bounds an oversized error body and redacts a key straddling the excerpt boundary" $
    withSandbox $ \ws -> do
      let body = LBC.pack (replicate 2040 'x' <> secretKey <> replicate 20000 'y')
      withInferenceFixture [reply 500 body] $ \fx -> do
        result <- runWith ws [("OPENAI_API_KEY", secretKey)] (compatible fx <> ["hi"])
        hrExit result `shouldNotBe` ExitSuccess
        -- The failure is reported by the event log and by the result, each
        -- as one bounded excerpt.
        map length (lines (output result)) `shouldSatisfy` all (<= 2200)
        length (output result) `shouldSatisfy` (< 6000)
        output result `shouldSatisfy` ("[truncated]" `isInfixOf`)
        shouldNotLeak secretKey result
        shouldNotLeak (take 12 secretKey) result

  it "still prints the ordinary JSON answer if its best-effort session save fails" $
    withSandbox $ \ws -> withInferenceFixture [completion "paid answer"] $ \fx -> do
      writeWorkspaceFile (takeDirectory ws) ".hach" "not a directory"
      result <- runWith ws [] (compatible fx <> ["--output-format", "json", "hi"])
      hrExit result `shouldBe` ExitSuccess
      Aeson.decodeStrict (BC.pack (hrStdout result)) `shouldBe` Just (object ["answer" .= ("paid answer" :: Text)])
      hrStderr result `shouldSatisfy` isInfixOf "Session save error"

  it "emits valid inference-error JSON in JSON print mode" $
    withSandbox $ \ws -> withInferenceFixture
      [replyJson 401 (object ["error" .= object ["message" .= ("bad " <> secret :: Text)]])] $ \fx -> do
        result <- runWith ws [("OPENAI_API_KEY", secretKey)] (compatible fx <> ["--output-format", "json", "hi"])
        hrExit result `shouldNotBe` ExitSuccess
        case Aeson.decodeStrict (BC.pack (hrStdout result)) of
          Just v -> jsonAt ["error"] v `shouldSatisfy` \case
            Just (String err) -> "OpenAI-compatible API error (HTTP 401)" `T.isInfixOf` err
            _ -> False
          Nothing -> expectationFailure ("stdout is not JSON: " <> hrStdout result)
        shouldNotLeak secretKey result

  it "reports a connection failure against the selected endpoint" $
    withSandbox $ \ws -> do
      port <- closedPort
      result <- runWith ws [] ["--print", "--provider", "openai-compatible", "--model", "m"
                              , "--base-url", "http://127.0.0.1:" <> show port <> "/v1", "hi"]
      hrExit result `shouldNotBe` ExitSuccess
      output result `shouldSatisfy` ("OpenAI-compatible API request failed" `isInfixOf`)

  it "does not resend a request when a reused connection closes without answering" $
    withSandbox $ \ws -> withInferenceFixture
      [ keepAlive (toolCallCompletion [toolCall "call_ls" "bash" (object ["command" .= ("ls" :: Text)])] Nothing)
      , Hangup
      , completion "should not be reached"
      ] $ \fx -> do
        result <- runWith ws [] (compatible fx <> ["--permission-mode", "dontAsk", "look around"])
        hrExit result `shouldNotBe` ExitSuccess
        output result `shouldSatisfy` ("OpenAI-compatible API request failed" `isInfixOf`)
        length <$> fixtureRequests fx `shouldReturn` 2

  it "refuses a cross-origin redirect without contacting the target" $
    withSandbox $ \ws -> withInferenceFixture [completion "should not be reached"] $ \target ->
      withInferenceFixture
        [Reply 302 [("Location", TE.encodeUtf8 (fixtureBaseUrl target <> "/chat/completions"))] ""] $ \fx -> do
          result <- runWith ws [("OPENAI_API_KEY", secretKey)] (compatible fx <> ["hi"])
          hrExit result `shouldNotBe` ExitSuccess
          output result `shouldSatisfy` ("redirect refused" `isInfixOf`)
          _ <- singleRequest fx
          shouldHaveNoRequests target

  it "refuses a same-origin redirect without a second request" $
    withSandbox $ \ws -> withInferenceFixture
      [Reply 307 [("Location", "/v2/chat/completions")] "", completion "should not be reached"] $ \fx -> do
        result <- runWith ws [] (compatible fx <> ["hi"])
        hrExit result `shouldNotBe` ExitSuccess
        output result `shouldSatisfy` ("redirect refused" `isInfixOf`)
        _ <- singleRequest fx
        pure ()

--------------------------------------------------------------------------------
-- Goal evaluation
--------------------------------------------------------------------------------

goalSpec :: Spec
goalSpec = describe "goal evaluation" $ do
  it "remembers an operator approval across launches without changing inference flags" $
    withSandbox $ \ws -> withInferenceFixture [completion "checked", evaluatorReply "met" "receipt verified"] $ \fx -> do
      writeSettings ws $ object []
      let launch = runWith ws [] (compatible fx <> ["/goal verify the receipt"])
          changeTrust verb = hrExit <$> runWith ws [] ["goal", verb]
      blocked <- launch
      hrExit blocked `shouldNotBe` ExitSuccess
      output blocked `shouldSatisfy` ("hach goal trust" `isInfixOf`)
      shouldHaveNoRequests fx
      changeTrust "trust" `shouldReturn` ExitSuccess
      accepted <- launch
      hrExit accepted `shouldBe` ExitSuccess
      hrStderr accepted `shouldSatisfy` ("receipt verified" `isInfixOf`)
      changeTrust "untrust" `shouldReturn` ExitSuccess
      revoked <- launch
      hrExit revoked `shouldNotBe` ExitSuccess
      output revoked `shouldSatisfy` ("hach goal trust" `isInfixOf`)
      map (field ["model"]) <$> fixtureRequests fx `shouldReturn` replicate 2 (Just (String "local-model"))

  it "evaluates a met goal through the same connection with medium effort and no tools" $
    withSandbox $ \ws -> withInferenceFixture [completion "worked on it", evaluatorReply "met" "looks done"] $ \fx -> do
      writeSettings ws $ object ["effort_level" .= ("high" :: Text)]
      root <- canonicalizePath ws
      let trust = LBC.unpack (Aeson.encode (object [Key.fromString root .= True]))
      result <- runWith ws [("OPENAI_API_KEY", "sk-goal"), ("HACH_GOAL_TRUST", trust)]
        (compatible fx <> ["--effort", "low", "/goal the work is done"])
      hrExit result `shouldBe` ExitSuccess
      [turn, evaluation] <- fixtureRequests fx
      crPath evaluation `shouldBe` crPath turn
      requestHeader "authorization" evaluation `shouldBe` Just "Bearer sk-goal"
      field ["model"] evaluation `shouldBe` Just (String "local-model")
      field ["reasoning_effort"] turn `shouldBe` Just (String "low")
      field ["reasoning_effort"] evaluation `shouldBe` Just (String "medium")
      bodyText turn `shouldSatisfy` T.isInfixOf "Briefly acknowledge the goal"
      bodyText evaluation `shouldSatisfy` T.isInfixOf "worked on it"
      hrStderr result `shouldSatisfy` ("Evaluator: looks done" `isInfixOf`)
      field ["tools"] evaluation `shouldBe` Nothing
      field ["tool_choice"] evaluation `shouldBe` Nothing
      field ["tools"] turn `shouldSatisfy` isJust

  it "omits evaluator effort with an explicit none override without changing session effort" $
    withSandbox $ \ws -> withInferenceFixture [completion "receipt", evaluatorReply "met" "receipt observed"] $ \fx -> do
      writeSettings ws $ object ["effort_level" .= ("high" :: Text)]
      root <- canonicalizePath ws
      let trust = LBC.unpack (Aeson.encode (object [Key.fromString root .= True]))
      result <- runWith ws [("HACH_GOAL_TRUST", trust), ("HACH_GOAL_EVALUATOR_EFFORT", "none")]
        (compatible fx <> ["/goal verify the receipt"])
      hrExit result `shouldBe` ExitSuccess
      map (field ["reasoning_effort"]) <$> fixtureRequests fx `shouldReturn` [Just (String "high"), Nothing]

  it "stops before the follow-up and preserves the last paid turn if a checkpoint cannot commit" $
    withSandbox $ \ws -> do
      releaseJudge <- newEmptyMVar
      let paid text cost = completionWith text (Just (usage 10 10 (Just cost)))
          script = [ paid "saved answer" 0.25
                   , After releaseJudge (paid (verdictJson "not_yet_met" "uncommitted verdict") 0.5)
                   , paid "resumed answer" 0.125, evaluatorReply "met" "finished" ]
      withInferenceFixture script $ \fx -> do
        let args = compatible fx <> ["--output-format", "json", "/goal finish"]
        dir <- sandboxSessionsDir ws
        withAsync (runWith ws [] args) $ \run -> do
          awaitRequestCount fx 2 `shouldReturn` True
          [name] <- filter (T.isSuffixOf ".jsonl" . T.pack) <$> listDirectory dir
          let transcript = dir </> name
              meta = dir </> (dropExtension name <> ".meta.json")
              held = transcript <> ".held"
          previous <- BS.readFile meta
          (Aeson.decodeStrict previous >>= jsonAt ["cost_usd"]) `shouldBe` Just (Number 0.25)
          -- A directory at the transcript destination rejects rename even as root.
          renameFile transcript held
          createDirectory transcript
          putMVar releaseJudge ()
          result <- wait run
          hrExit result `shouldNotBe` ExitSuccess
          let err = Aeson.decode (LBC.pack (hrStdout result)) >>= jsonAt ["error"]
          err `shouldSatisfy` \case
            Just (String t) -> "Goal checkpoint failed" `T.isInfixOf` t
            _ -> False
          length <$> fixtureRequests fx `shouldReturn` 2
          removeDirectory transcript
          renameFile held transcript
          BS.readFile meta `shouldReturn` previous
          resumed <- runWith ws [] (compatible fx <> ["--continue", "try again"])
          hrExit resumed `shouldBe` ExitSuccess
          [_, _, next, _] <- fixtureRequests fx
          bodyText next `shouldSatisfy` T.isInfixOf "saved answer"
          bodyText next `shouldNotSatisfy` T.isInfixOf "uncommitted verdict"
          latest <- BS.readFile meta
          (Aeson.decodeStrict latest >>= jsonAt ["cost_usd"]) `shouldBe` Just (Number 0.375)

  it "reports an impossible goal as a failure with the evaluator's reason" $
    withSandbox $ \ws -> withInferenceFixture [completion "tried", evaluatorReply "impossible" "no such file can exist"] $ \fx -> do
      result <- runWith ws [] (compatible fx <> ["/goal a contradiction"])
      hrExit result `shouldNotBe` ExitSuccess
      output result `shouldSatisfy` ("no such file can exist" `isInfixOf`)
      reqs <- fixtureRequests fx
      length reqs `shouldBe` 2

  it "continues after a not_yet_met verdict with another ordinary turn" $
    withSandbox $ \ws -> withInferenceFixture
      [completion "first", evaluatorReply "not_yet_met" "keep going", completion "second", evaluatorReply "met" "done"] $ \fx -> do
        result <- runWith ws [] (compatible fx <> ["/goal finish"])
        hrExit result `shouldBe` ExitSuccess
        reqs <- fixtureRequests fx
        map (isJust . field ["tools"]) reqs `shouldBe` [True, False, True, False]

  it "pauses immediately on evaluator HTTP failure, without a transport retry" $
    withSandbox $ \ws -> withInferenceFixture [completion "first", reply 500 "evaluator down"] $ \fx -> do
      result <- runWith ws [] (compatible fx <> ["/goal finish"])
      hrExit result `shouldNotBe` ExitSuccess
      output result `shouldSatisfy` ("evaluator down" `isInfixOf`)
      reqs <- fixtureRequests fx
      map (isJust . field ["tools"]) reqs `shouldBe` [True, False]
      map crPath reqs `shouldBe` ["/v1/chat/completions", "/v1/chat/completions"]

  it "pauses at the no-tool cap, restores the condition on a normal prompt, then auto-clears" $
    withSandbox $ \ws -> withInferenceFixture
      [completion "first answer", evaluatorReply "not_yet_met" "missing a receipt",
       completion "receipt ABC", evaluatorReply "met" "receipt ABC"] $ \fx -> do
        let cli = runWith ws [("HACH_GOAL_NO_PROGRESS_LIMIT", "1")] . (compatible fx <>)
        paused <- cli ["/goal present the receipt"]
        hrExit paused `shouldNotBe` ExitSuccess
        hrStderr paused `shouldSatisfy` ("Goal paused after 1 turns" `isInfixOf`)
        status <- cli ["--continue", "/goal"]
        hrStdout status `shouldSatisfy` ("Goal active: present the receipt (not yet evaluated)" `isInfixOf`)
        finished <- cli ["--continue", "use the receipt in hand"]
        hrExit finished `shouldBe` ExitSuccess
        hrStderr finished `shouldSatisfy` ("Goal achieved" `isInfixOf`)
        [_, _, resumed, judge] <- fixtureRequests fx
        jsonAt ["content"] (last (maybe [] arrayItems (field ["messages"] resumed)))
          `shouldBe` Just (String "use the receipt in hand")
        bodyText judge `shouldSatisfy` T.isInfixOf "present the receipt"
        after <- cli ["--continue", "/goal"]
        hrStdout after `shouldSatisfy` ("No goal set" `isInfixOf`)

  it "carries a previous evaluator's evidence into the next agent and judge requests" $
    withSandbox $ \ws -> withInferenceFixture
      [completion "prepared", evaluatorReply "met" "archive-proof-819",
       completion "checked", evaluatorReply "met" "archive verified"] $ \fx -> do
        let run = runWith ws [] . (compatible fx <>)
        hrExit <$> run ["/goal prepare archive"] `shouldReturn` ExitSuccess
        hrExit <$> run ["--continue", "/goal confirm previous evidence"] `shouldReturn` ExitSuccess
        [_, _, nextAgent, nextJudge] <- fixtureRequests fx
        forM_ [nextAgent, nextJudge] $ \request -> do
          bodyText request `shouldSatisfy` T.isInfixOf "archive-proof-819"
          bodyText request `shouldNotSatisfy` T.isInfixOf "hach_goal_notice"

  it "ignores and clears a damaged goal sidecar without losing the session" $
    withSandbox $ \ws -> withInferenceFixture [completion "attempt", completion "???"] $ \fx -> do
      _ <- runWith ws [] (compatible fx <> ["/goal finish"])
      dir <- sandboxSessionsDir ws
      [sidecar] <- filter (T.isSuffixOf ".goal.json" . T.pack) <$> listDirectory dir
      writeFile (dir </> sidecar) "{broken"
      status <- runWith ws [] ["--print", "--output-format", "json", "--continue", "/goal"]
      hrExit status `shouldBe` ExitSuccess
      (Aeson.decode (LBC.pack (hrStdout status)) :: Maybe Value) `shouldSatisfy` isJust
      hrStdout status `shouldSatisfy` ("No goal set" `isInfixOf`)
      cleared <- runWith ws [] ["--print", "--continue", "/goal clear"]
      hrExit cleared `shouldBe` ExitSuccess
      doesFileExist (dir </> sidecar) `shouldReturn` False

  it "can clear a saved goal after an unreadable verdict without making another request" $
    withSandbox $ \ws -> withInferenceFixture [completion "attempt", completion "???"] $ \fx -> do
      failed <- runWith ws [] (compatible fx <> ["/goal finish"])
      hrStderr failed `shouldSatisfy` ("Goal evaluator error:" `isInfixOf`)
      cleared <- runWith ws [] ["--print", "--resume", "/goal OFF"]
      hrExit cleared `shouldBe` ExitSuccess
      hrStdout cleared `shouldSatisfy` ("Goal cleared: finish" `isInfixOf`)
      status <- runWith ws [] ["--print", "--continue", "/goal"]
      hrStdout status `shouldSatisfy` ("No goal set" `isInfixOf`)
      length <$> fixtureRequests fx `shouldReturn` 2

  it "does not persist a hook-denied /goal condition so later headless turns never evaluate or leak it" $
    withSandbox $ \ws -> withInferenceFixture [completion "first ok", completion "follow-up ok"] $ \fx -> do
      let cli = runTrusted ws [] . (compatible fx <>)
      hrExit <$> cli ["initial allowed prompt"] `shouldReturn` ExitSuccess
      writeWorkspaceFile ws ".hach/settings.json"
        "{\"hooks\":{\"user_prompt_submit\":[{\"handler\":{\"type\":\"command\",\"command\":\"if grep -q TOP-SECRET-GOAL; then echo blocked >&2; exit 2; fi\"}}]}}"
      denied <- cli ["--continue", "/goal TOP-SECRET-GOAL"]
      hrExit denied `shouldNotBe` ExitSuccess
      output denied `shouldContain` "blocked"
      status <- cli ["--print", "--continue", "/goal"]
      hrExit status `shouldBe` ExitSuccess
      hrStdout status `shouldSatisfy` ("No goal set" `isInfixOf`)
      dir <- sandboxSessionsDir ws
      filter (T.isSuffixOf ".goal.json" . T.pack) <$> listDirectory dir `shouldReturn` []
      allowed <- cli ["--continue", "allowed follow-up"]
      hrExit allowed `shouldBe` ExitSuccess
      reqs <- fixtureRequests fx
      length reqs `shouldBe` 2
      forM_ reqs $ \req ->
        bodyText req `shouldNotSatisfy` T.isInfixOf "TOP-SECRET-GOAL"

  it "persists both session and goal sidecar on an accepted fresh /goal while the first provider call is still in flight" $
    withSandbox $ \ws -> do
      release <- newEmptyMVar
      withInferenceFixture [After release (reply 500 "{\"error\":\"upstream outage\"}")] $ \fx -> do
        let cli = runWith ws [] . (compatible fx <>)
        withAsync (cli ["/goal finish after transient outage"]) $ \run -> do
          awaitRequestCount fx 1 `shouldReturn` True
          dir <- sandboxSessionsDir ws
          files <- listDirectory dir
          filter (T.isSuffixOf ".meta.json" . T.pack) files `shouldSatisfy` (not . null)
          filter (T.isSuffixOf ".jsonl" . T.pack) files `shouldSatisfy` (not . null)
          filter (T.isSuffixOf ".goal.json" . T.pack) files `shouldSatisfy` (not . null)
          putMVar release ()
          failed <- wait run
          hrExit failed `shouldNotBe` ExitSuccess
        status <- cli ["--print", "--continue", "/goal"]
        hrExit status `shouldBe` ExitSuccess
        hrStdout status `shouldSatisfy` ("Goal active: finish after transient outage" `isInfixOf`)

  it "writes neither session nor goal sidecar when a fresh headless /goal is denied by UserPromptSubmit hook" $
    withSandbox $ \ws -> withInferenceFixture [completion "must not be called"] $ \fx -> do
      writeWorkspaceFile ws ".hach/settings.json"
        "{\"hooks\":{\"user_prompt_submit\":[{\"handler\":{\"type\":\"command\",\"command\":\"echo blocked >&2; exit 2\"}}]}}"
      let cli = runTrusted ws [] . (compatible fx <>)
      denied <- cli ["/goal BLOCKED-FRESH-GOAL"]
      hrExit denied `shouldNotBe` ExitSuccess
      output denied `shouldContain` "blocked"
      dir <- sandboxSessionsDir ws
      exists <- doesDirectoryExist dir
      when exists $ do
        files <- listDirectory dir
        filter (T.isSuffixOf ".meta.json" . T.pack) files `shouldBe` []
        filter (T.isSuffixOf ".goal.json" . T.pack) files `shouldBe` []
      fixtureRequests fx `shouldReturn` []

--------------------------------------------------------------------------------
-- Sessions
--------------------------------------------------------------------------------

sessionSpec :: Spec
sessionSpec = describe "sessions" $ do
  it "keeps the original created_at and continues the newest-created session (Issue #515)" $ do
    let paid text cost = completionWith text (Just (usage 10 10 (Just cost)))
    withSandbox $ \ws -> withInferenceFixture
      [ paid "first receipt" 0.25, completion "second receipt"
      , paid "first follow-up" 0.125, completion "latest follow-up" ] $ \fx -> do
        let run args = do
              result <- runWith ws [] (compatible fx <> args)
              hrExit result `shouldBe` ExitSuccess
              hrStderr result `shouldBe` ""
        run ["Start the first session"]
        dir <- sandboxSessionsDir ws
        [name] <- filter (T.isSuffixOf ".meta.json" . T.pack) <$> listDirectory dir
        let readField key = (>>= jsonAt [key]) . Aeson.decodeStrict <$> BS.readFile (dir </> name)
        Just (String sid) <- readField "id"
        Just created <- readField "created_at"
        run ["Start the second session"]
        run ["--session-id", T.unpack sid, "Resume the first session"]
        latestTimestamp <- readField "created_at"
        run ["--continue", "Continue the newest session"]
        [_, _, resumed, latest] <- fixtureRequests fx
        bodyText resumed `shouldSatisfy` T.isInfixOf "first receipt"
        (latestTimestamp, T.isInfixOf "second receipt" (bodyText latest)) `shouldBe` (Just created, True)
        bodyText latest `shouldNotSatisfy` T.isInfixOf "first receipt"
        readField "cost_usd" `shouldReturn` Just (Number 0.375)

  it "starts and resumes in a checkout below a traversal-only ancestor" $
    withSandbox $ \ws -> do
      let parent = ws </> "traverse"
          project = parent </> "checkout"
          env = [("HOME", takeDirectory ws)]
      createDirectoryIfMissing True (project </> ".git")
      bracket_ (setFileMode parent 0o100) (setFileMode parent 0o700) $ do
        fresh <- runWith project env ["--print", "/goal"]
        hrExit fresh `shouldBe` ExitSuccess
        hrStdout fresh `shouldContain` "No goal set"
        withInferenceFixture [completion "saved", completion "resumed"] $ \fx -> do
          first <- runWith project env (compatible fx <> ["remember the receipt"])
          hrExit first `shouldBe` ExitSuccess
          next <- runWith project env (compatible fx <> ["--continue", "continue"])
          hrExit next `shouldBe` ExitSuccess
          [_, second] <- fixtureRequests fx
          bodyText second `shouldSatisfy` T.isInfixOf "remember the receipt"

  forM_ (zip [0..] ["home", ".hach", "sessions", "workspace digest"]) $ \(depth, boundary) ->
    it ("keeps session data outside a checkout rooted at " <> boundary) $
      withSandbox $ \ws -> do
        dest <- sandboxSessionsDir ws
        let home = takeDirectory ws
            dirs = [home, home </> ".hach", takeDirectory dest, dest]
            checkout = dirs !! depth
        forM_ (take depth (tail dirs)) $ \dir -> createDirectory dir >> setFileMode dir 0o700
        -- Worktrees have a .git file, ordinary checkouts have a directory.
        if boundary == "sessions"
          then writeFile (checkout </> ".git") "gitdir: elsewhere\n"
          else createDirectory (checkout </> ".git")
        originalEntries <- listDirectory checkout
        withInferenceFixture [completion "done"] $ \fx -> do
          result <- runWith ws [] (compatible fx <> ["remember the receipt"])
          output result `shouldSatisfy` isInfixOf "Git checkout"
          listDirectory checkout >>= (`shouldMatchList` originalEntries)

  it "does not resume a different checkout that replaces the original directory" $
    withSandbox $ \ws -> do
      (sid, _) <- createSession ws
      renameDirectory ws (ws <> "-previous")
      createDirectory ws
      withInferenceFixture [] $ \fx -> do
        forM_ [["--continue"], ["--session-id", sid]] $ \selector -> do
          result <- runWith ws [] (compatible fx <> selector <> ["continue"])
          hrExit result `shouldNotBe` ExitSuccess
        shouldHaveNoRequests fx

  it "saves a resumed CLI turn to its startup session after live workspace replacement" $
    withSandbox $ \ws -> do
      (_, transcript) <- createSession ws
      release <- newEmptyMVar
      withInferenceFixture [After release (completion "finished inventory")] $ \fx -> do
        withAsync (runWith ws [] (compatible fx <> ["--continue", "finish inventory"])) $ \run -> do
          awaitRequestCount fx 1 `shouldReturn` True
          renameDirectory ws (ws <> "-previous")
          createDirectory ws
          putMVar release ()
          hrExit <$> wait run `shouldReturn` ExitSuccess
      BS.readFile transcript >>= (`shouldSatisfy` BS.isInfixOf "finished inventory")
      status <- runWith ws [] ["--print", "--continue", "/goal"]
      hrExit status `shouldBe` ExitFailure 1
      output status `shouldContain` "No stored session found in workspace."
      sandboxSessionsDir ws >>= listDirectory >>= (`shouldBe` [])

  it "rejects an unsafe goal sidecar before inference with a JSON diagnostic" $
    withSandbox $ \ws -> do
      (sid, transcript) <- createSession ws
      createFileLink transcript (takeDirectory transcript </> sid <> ".goal.json")
      withInferenceFixture [] $ \fx -> do
        result <- runWith ws [] (compatible fx <> ["--continue", "--output-format", "json", "go"])
        hrExit result `shouldNotBe` ExitSuccess
        let response = Aeson.decodeStrict (BC.pack (hrStdout result)) :: Maybe Value
        (response >>= jsonAt ["error"]) `shouldSatisfy` isJust
        shouldHaveNoRequests fx

  it "isolates projects sharing a HOME and refuses session IDs outside the project" $
    withSandbox $ \ws -> do
      (sid, transcript) <- createSession ws
      let sibling = takeDirectory ws </> "other-project"
          project = takeFileName (takeDirectory transcript)
      createDirectory sibling
      original <- BS.readFile transcript
      withInferenceFixture [completion "unexpected"] $ \fx -> do
        forM_ [["--continue"], ["--session-id", sid], ["--session-id", "../" </> project </> sid]] $ \selector -> do
          result <- runWith sibling [] (compatible fx <> selector <> ["continue"])
          hrExit result `shouldNotBe` ExitSuccess
        shouldHaveNoRequests fx
      BS.readFile transcript `shouldReturn` original
      listDirectory sibling `shouldReturn` []

  forM_ [".agent", ".agents"] $ \root ->
    it ("does not activate legacy goal instructions or modify " <> root) $
      withSandbox $ \ws -> do
        let dir = ws </> root </> "sessions"
            run command = runWith ws [] ["--print", "--session-id", "old", command]
        writeWorkspaceFile dir "old.meta.json" "{\"id\":\"old\",\"created_at\":\"2020-01-01\",\"model\":\"fixture\"}"
        writeWorkspaceFile dir "old.jsonl" "{\"role\":\"assistant\",\"content\":\"saved answer\"}\n"
        writeWorkspaceFile dir "old.goal.json" "\"finish the receipt\""
        paths <- filesUnder ws
        before <- mapM BS.readFile paths
        let expect command message = do
              result <- run command
              hrExit result `shouldBe` ExitSuccess
              hrStdout result `shouldContain` message
        expect "/goal" "No goal set"
        filesUnder ws >>= (`shouldMatchList` paths)
        mapM BS.readFile paths `shouldReturn` before

  it "does not write an empty session on a failed ChatGPT startup so --continue resumes the previous session (Issue #436)" $ do
    withSandbox $ \ws -> withInferenceFixture [completion "resumed reply"] $ \fx -> do
      writeWorkspaceFile ws ".agents/sessions/older.meta.json"
        "{\"id\":\"older\",\"created_at\":\"2020-01-01\",\"model\":\"billed-model\",\"provider\":\"openrouter\",\"turns\":1,\"cost_usd\":0.01}"
      writeWorkspaceFile ws ".agents/sessions/older.jsonl" "{\"role\":\"assistant\",\"content\":\"older reply\"}\n"
      let envVars = [("HACH_PROVIDER", "openrouter"), ("OPENROUTER_API_KEY", "fixture-key")
                    , ("OPENROUTER_MODEL", "billed-model")]
      failed <- runWith ws envVars ["--print", "--provider", "chatgpt", "--model", "plan-model", "first"]
      hrExit failed `shouldNotBe` ExitSuccess
      output failed `shouldSatisfy` (\s -> any (`isInfixOf` s) ["credential lock", "Sign in with ChatGPT"])
      sandboxSessionsDir ws >>= listSessions >>= (`shouldBe` [])
      resumed <- runWith ws envVars ["--print", "--provider", "openrouter", "--continue", "--base-url", T.unpack (fixtureBaseUrl fx), "next"]
      hrExit resumed `shouldBe` ExitSuccess
      hrStdout resumed `shouldContain` "resumed reply"
      length <$> fixtureRequests fx `shouldReturn` 1

  it "keeps a saved ChatGPT session off the configured OpenRouter endpoint" $
    withSandbox $ \ws -> withInferenceFixture [] $ \fx -> do
      writeWorkspaceFile ws ".agents/sessions/plan.meta.json"
        "{\"id\":\"plan\",\"created_at\":\"2026-09-06\",\"model\":\"gpt-5.4\",\"provider\":\"chatgpt\"}"
      writeWorkspaceFile ws ".agents/sessions/plan.jsonl"
        "{\"role\":\"assistant\",\"content\":\"saved answer\"}\n"
      let envVars = [("HACH_PROVIDER", "openrouter"), ("OPENROUTER_API_KEY", "fixture-key")
                    , ("OPENROUTER_MODEL", "billing-model")]
          args = ["--print", "--base-url", T.unpack (fixtureBaseUrl fx), "continue"]
      forM_ [["--continue"], ["--resume"], ["--session-id", "plan"]] $ \selector -> do
        result <- runWith ws envVars (selector <> args)
        hrExit result `shouldNotBe` ExitSuccess
        T.toCaseFold (T.pack (output result)) `shouldSatisfy` T.isInfixOf "chatgpt"
      switched <- runWith ws envVars (["--resume", "--provider", "openai-compatible"] <> args)
      hrExit switched `shouldNotBe` ExitSuccess
      output switched `shouldSatisfy` ("Start a new session" `isInfixOf`)
      shouldHaveNoRequests fx

  it "loads metadata without a provider using the current inference configuration" $
    withSandbox $ \ws -> withInferenceFixture [completion "resumed"] $ \fx -> do
      writeWorkspaceFile ws ".agents/sessions/legacy.meta.json"
        "{\"id\":\"legacy\",\"created_at\":\"2026-09-06\",\"model\":\"old-model\"}"
      writeWorkspaceFile ws ".agents/sessions/legacy.jsonl"
        "{\"role\":\"assistant\",\"content\":\"legacy answer\"}\n"
      result <- runWith ws [] (compatible fx <> ["--resume", "continue"])
      hrExit result `shouldBe` ExitSuccess
      req <- singleRequest fx
      bodyText req `shouldSatisfy` T.isInfixOf "legacy answer"
      field ["model"] req `shouldBe` Just (String "local-model")
      dir <- sandboxSessionsDir ws
      bytes <- BS.readFile (dir </> "legacy.meta.json")
      let metadata = Aeson.decodeStrict bytes >>= jsonAt ["provider"]
      metadata `shouldBe` Just (String "openai-compatible")

  it "warns when it resumes a workspace copy because the home store is unusable" $
    withSandbox $ \ws -> withInferenceFixture [completion "resumed", completion "resumed"] $ \fx -> do
      createDirectory (takeDirectory ws </> ".git")
      writeWorkspaceFile ws ".agents/sessions/legacy.meta.json"
        "{\"id\":\"legacy\",\"created_at\":\"2026-09-06\",\"model\":\"old-model\"}"
      writeWorkspaceFile ws ".agents/sessions/legacy.jsonl"
        "{\"role\":\"assistant\",\"content\":\"legacy answer\"}\n"
      forM_ [["--continue"], ["--session-id", "legacy"]] $ \selector -> do
        result <- runWith ws [] (compatible fx <> selector <> ["continue"])
        hrExit result `shouldBe` ExitSuccess
        length (filter ("may be older" `isInfixOf`) (lines (hrStderr result))) `shouldBe` 1
      reqs <- fixtureRequests fx
      length reqs `shouldBe` 2
      forM_ reqs $ \req -> bodyText req `shouldSatisfy` T.isInfixOf "legacy answer"

  forM_ ["--continue", "--resume", "--session-id", "tui"] $ \selection ->
    forM_ ["{CORRUPTED private message", "{\"role\":\"unknown-private-role\"}"] $ \bad ->
      it ("rejects a corrupt transcript without effects (#285): " <> selection <> " " <> BC.unpack bad) $
        withSandbox $ \ws -> do
          (sid, transcript) <- createSession ws
          -- A valid same-ID legacy copy must not mask canonical corruption.
          canonical <- sandboxSessionsDir ws
          let legacy = ws </> ".agent/sessions"
          createDirectoryIfMissing True legacy
          names <- listDirectory canonical
          forM_ names $ \name -> copyFile (canonical </> name) (legacy </> name)
          original <- BS.readFile transcript
          let lines' = "" : BC.lines original -- blank lines still count in diagnostics
              isTarget = BS.isInfixOf "remember private requirement"
              damaged = BC.unlines $ map (\line -> if isTarget line then bad else line) lines'
              lineNumbers = [n | (n, line) <- zip [1 :: Int ..] lines', isTarget line]
          BS.writeFile transcript damaged
          files <- (++) <$> filesUnder canonical <*> filesUnder legacy
          before <- mapM BS.readFile files
          withInferenceFixture [completion "must not run"] $ \fx -> do
            let selector = if selection == "--session-id" then [selection, sid]
                           else if selection == "tui" then ["--continue"] else [selection]
                args = if selection == "tui"
                       then filter (/= "--print") (compatible fx)
                       else compatible fx <> ["--output-format", "json"]
            result <- runWith ws [] (args <> selector <> ["continue"])
            hrExit result `shouldNotBe` ExitSuccess
            shouldHaveNoRequests fx
            mapM BS.readFile files `shouldReturn` before
            output result `shouldSatisfy` (transcript `isInfixOf`)
            forM_ lineNumbers $ \n -> output result `shouldSatisfy` (("line " <> show n <> ":") `isInfixOf`)
            output result `shouldNotSatisfy` (BC.unpack bad `isInfixOf`)
            if selection == "tui" then pure () else do
              let json = Aeson.decodeStrict (BC.pack (hrStdout result)) :: Maybe Value
              (json >>= jsonAt ["error"]) `shouldSatisfy` isJust
              (json >>= jsonAt ["answer"]) `shouldBe` Nothing

  forM_ [Nothing, Just ".agents", Just ".agent"] $ \legacyRoot ->
    it ("resumes tool history with empty lines and saves new turns privately: " <> show legacyRoot) $
      withSandbox $ \ws -> do
        (_, transcript) <- createSession ws
        listDirectory ws `shouldReturn` []
        original <- BS.readFile transcript
        BS.writeFile transcript ("\n" <> original <> "\n")
        forM_ legacyRoot $ \root -> do
          createDirectory (ws </> root)
          renameDirectory (takeDirectory transcript) (ws </> root </> "sessions")
        paths <- filesUnder ws
        before <- mapM BS.readFile paths
        withInferenceFixture [completion "resumed"] $ \fx -> do
          result <- runWith ws [] (compatible fx <> ["--continue", "continue"])
          hrExit result `shouldBe` ExitSuccess
          req <- singleRequest fx
          bodyText req `shouldSatisfy` T.isInfixOf "remember private requirement"
          toolResults req `shouldSatisfy` (not . null)
          bodyText req `shouldSatisfy` T.isInfixOf "call_saved"
          BS.readFile transcript >>= (`shouldSatisfy` BS.isInfixOf "resumed")
          filesUnder ws >>= (`shouldMatchList` paths)
          mapM BS.readFile paths `shouldReturn` before
  it "continues a saved session at a newly configured endpoint and key" $
    withSandbox $ \ws ->
      withInferenceFixture [completion "noted the zebra"] $ \old ->
        withInferenceFixture [completion "it was a zebra"] $ \new -> do
          first' <- runWith ws [("OPENAI_API_KEY", "sk-old-key")] (compatible old <> ["remember the word zebra"])
          hrExit first' `shouldBe` ExitSuccess
          second' <- runWith ws [("OPENAI_API_KEY", "sk-new-key")] (compatible new <> ["-c", "which animal?"])
          hrExit second' `shouldBe` ExitSuccess
          hrStdout second' `shouldSatisfy` ("it was a zebra" `isInfixOf`)
          oldReqs <- fixtureRequests old
          length oldReqs `shouldBe` 1
          req <- singleRequest new
          requestHeader "authorization" req `shouldBe` Just "Bearer sk-new-key"
          bodyText req `shouldSatisfy` T.isInfixOf "remember the word zebra"
          bodyText req `shouldSatisfy` T.isInfixOf "noted the zebra"
          savedArtifactsShouldNotContain ws "sk-old-key"
          savedArtifactsShouldNotContain ws "sk-new-key"
          savedArtifactsShouldNotContain ws (show (fixturePort old))

-- Generate saved data through the executable, including a real tool round trip.
createSession :: FilePath -> IO (String, FilePath)
createSession ws = do
  withInferenceFixture
    [ toolCallCompletion [toolCall "call_saved" "bash" (object ["command" .= ("printf 'saved tool result'" :: Text)])] Nothing
    , completion "noted"
    ] $ \fx -> do
      result <- runWith ws [] (compatible fx <> ["--permission-mode", "dontAsk", "remember private requirement"])
      hrExit result `shouldBe` ExitSuccess
      [_, second] <- fixtureRequests fx
      lookup "call_saved" (toolResults second) `shouldSatisfy` maybe False (T.isInfixOf "saved tool result")
  dir <- sandboxSessionsDir ws
  names <- filter (isInfixOf ".jsonl") <$> listDirectory dir
  case names of
    [name] -> pure (dropExtension name, dir </> name)
    _ -> expectationFailure ("expected one transcript, got " <> show names) >> fail "unreachable"

--------------------------------------------------------------------------------
-- Budgets
--------------------------------------------------------------------------------

budgetSpec :: Spec
budgetSpec = describe "budgets" $ do
  it "sends no request under a zero budget" $
    withSandbox $ \ws -> withInferenceFixture [] $ \fx -> do
      result <- runWith ws [] (compatible fx <> ["--max-budget-usd", "0", "hi"])
      hrExit result `shouldNotBe` ExitSuccess
      shouldHaveNoRequests fx

  it "stops before the next request once a tool turn's reported cost crosses the budget" $
    withSandbox $ \ws -> withInferenceFixture
      [toolCallCompletion [toolCall "call_ls" "bash" (object ["command" .= ("ls" :: Text)])] (Just (usage 10 10 (Just 1.5)))] $ \fx -> do
        result <- runWith ws [] (compatible fx <> ["--permission-mode", "dontAsk", "--max-budget-usd", "1", "look"])
        hrExit result `shouldNotBe` ExitSuccess
        output result `shouldSatisfy` ("budget" `isInfixOf`)
        _ <- singleRequest fx
        pure ()

  it "keeps a final answer whose reported cost crosses the budget" $
    withSandbox $ \ws -> withInferenceFixture [completionWith "pricey answer" (Just (usage 10 10 (Just 5)))] $ \fx -> do
      result <- runWith ws [] (compatible fx <> ["--max-budget-usd", "1", "hi"])
      hrExit result `shouldBe` ExitSuccess
      hrStdout result `shouldSatisfy` ("pricey answer" `isInfixOf`)

  it "counts a goal evaluator's reported cost toward the budget" $
    withSandbox $ \ws -> withInferenceFixture
      [ completionWith "first" (Just (usage 10 10 (Just 0.25)))
      , completionWith (verdictJson "not_yet_met" "keep going") (Just (usage 10 10 (Just 0.75)))
      , completion "should not be requested" ] $ \fx -> do
        result <- runWith ws [] (compatible fx <> ["--max-budget-usd", "1", "/goal finish"])
        hrExit result `shouldNotBe` ExitSuccess
        output result `shouldSatisfy` ("budget" `isInfixOf`)
        reqs <- fixtureRequests fx
        length reqs `shouldBe` 2

workingDirsStartupSpec :: Spec
workingDirsStartupSpec = describe "additional directories at startup" $ do
  forM_ [("a missing flag path", ["--add-dir", "missing"], [], "missing")
        , ("a file flag path", ["--add-dir=ordinary.txt"], [], "ordinary.txt")
        , ("an empty flag value after =", ["--add-dir="], [], "")
        , ("an empty flag argument", ["--add-dir", ""], [], "")
        , ("a missing settings path", [], ["missing-settings"], "missing-settings")
        , ("an empty settings path", [], [""], "")
        , ("a whitespace-only settings path", [], [" \t"], " \t")
        ] $ \(label, flags, paths, invalid) ->
    it ("rejects " <> label <> " before inference") $
      withSandbox $ \ws -> withInferenceFixture [completion "unexpected"] $ \fx -> do
        writeWorkspaceFile ws "ordinary.txt" "fixture"
        createDirectory (ws </> " \t")
        writeSettings ws $ object ["working_directories" .= (paths :: [FilePath])]
        result <- runTrusted ws [] (compatible fx <> flags <> ["--output-format", "json", "hello"])
        expectWorkingDirError invalid result
        shouldHaveNoRequests fx

  it "accepts a relative directory and reaches the provider" $
    withSandbox $ \ws -> withInferenceFixture [completion "fixture reply"] $ \fx -> do
      createDirectory (ws </> "extra")
      result <- runWith ws [] (compatible fx <> ["--add-dir", "extra", "hello"])
      hrExit result `shouldBe` ExitSuccess
      hrStdout result `shouldContain` "fixture reply"
      length <$> fixtureRequests fx `shouldReturn` 1

  let worktree = ".agents" </> "worktrees" </> "requested"
      requestWorktree = ["--worktree", "requested"]
      expectNoWorktree ws git = do
        doesDirectoryExist (ws </> worktree) `shouldReturn` False
        git ["branch", "--list", "requested"] `shouldReturn` ""
  it "rejects invalid flags before creating a worktree for inference" $
    withStartupRepo $ \ws git -> withInferenceFixture [] $ \fx -> do
      result <- runWith ws [] (compatible fx <> requestWorktree <>
        ["--add-dir=missing", "--output-format", "json", "hello"])
      expectWorkingDirError "missing" result
      expectNoWorktree ws git
      shouldHaveNoRequests fx

  forM_ [ ("headless", ["--print", "--output-format", "json"], expectWorkingDirError)
        , ("TUI", [], \path result -> do
            hrExit result `shouldBe` ExitFailure 1
            hrStdout result `shouldContain` ("Additional working directory " <> show path))
        ] $ \(mode, flags, expectError) ->
    forM_ ["", "missing-settings", worktree </> "tracked"] $ \path ->
      it ("rejects settings path " <> show path <> " before creating a " <> mode <> " worktree") $
        withStartupRepo $ \ws git -> withInferenceFixture [] $ \fx -> do
          writeSettings ws $ object ["working_directories" .= [path]]
          result <- runTrusted ws [] (flags <> requestWorktree <>
            ["--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "fixture", "hello"])
          expectError path result
          expectNoWorktree ws git
          shouldHaveNoRequests fx

  it "rejects invalid flags before creating a worktree for --exec" $
    withStartupRepo $ \ws git -> do
      result <- runWith ws [] (requestWorktree <> ["--add-dir=missing", "--exec", "echo started"])
      hrExit result `shouldBe` ExitFailure 1
      hrStderr result `shouldContain` "Additional working directory \"missing\""
      hrStdout result `shouldBe` ""
      expectNoWorktree ws git

  it "validates settings before ChatGPT model discovery" $
    withSandbox $ \ws -> do
      writeSettings ws $ object ["working_directories" .= (["missing-settings"] :: [FilePath])]
      result <- runTrusted ws []
        ["--print", "--output-format", "json", "--provider", "chatgpt", "--model", "fixture", "hello"]
      expectWorkingDirError "missing-settings" result

  it "uses absolute and startup-relative settings directories in the new worktree" $
    withStartupRepo $ \ws _ -> withSandbox $ \external -> do
      let launchOnly = ws </> "launch-only"
          readMarker name dir = toolCall name "read_file" (object ["path" .= (dir </> "marker")])
          calls = [readMarker "relative" launchOnly, readMarker "absolute" external]
      writeWorkspaceFile ws "launch-only/marker" "relative marker"
      writeWorkspaceFile external "marker" "absolute marker"
      writeSettings ws $ object
        ["working_directories" .= ["launch-only", external], "model" .= ("startup-model" :: Text)]
      withInferenceFixture [toolCallCompletion calls Nothing, completion "fixture reply"] $ \fx -> do
        result <- runTrusted ws [] (requestWorktree <>
          ["--print", "--provider", "openai-compatible", "--base-url", T.unpack (fixtureBaseUrl fx)
          , "--extended", "--permission-mode", "dontAsk", "read the markers"])
        hrExit result `shouldBe` ExitSuccess
        hrStdout result `shouldContain` "fixture reply"
        doesFileExist (ws </> worktree </> "tracked" </> "marker") `shouldReturn` True
        doesDirectoryExist (ws </> worktree </> "launch-only") `shouldReturn` False
        [first, second] <- fixtureRequests fx
        field ["model"] first `shouldBe` Just (String "startup-model")
        lookup "relative" (toolResults second) `shouldBe` Just "relative marker"
        lookup "absolute" (toolResults second) `shouldBe` Just "absolute marker"

  it "initializes the selected worktree despite invalid flags and settings directories" $
    withStartupRepo $ \ws _ -> do
      writeSettings ws $ object ["working_directories" .= ([""] :: [FilePath])]
      result <- runTrusted ws [] (requestWorktree <> ["--init", "--add-dir=missing"])
      hrExit result `shouldBe` ExitSuccess
      hrStdout result `shouldContain` "Initialized CLAUDE.md"
      doesFileExist (ws </> worktree </> "CLAUDE.md") `shouldReturn` True
      doesFileExist (ws </> "CLAUDE.md") `shouldReturn` False

withStartupRepo :: (FilePath -> ([String] -> IO String) -> IO a) -> IO a
withStartupRepo action = withSandbox $ \ws -> do
  environment <- sandboxEnvironment ws
    [("GIT_CONFIG_NOSYSTEM", "1"), ("GIT_CONFIG_GLOBAL", "/dev/null"), ("GIT_TEMPLATE_DIR", "")]
  let git args = do
        (code, out, err) <- readCreateProcessWithExitCode (proc "git" args)
          { cwd = Just ws, env = Just environment } ""
        if code == ExitSuccess then pure out else fail err
  _ <- git ["init", "--initial-branch=main"]
  writeWorkspaceFile ws "tracked/marker" "fixture"
  _ <- git ["add", "tracked"]
  _ <- git ["-c", "user.name=Fixture", "-c", "user.email=fixture@example.invalid", "commit", "-m", "fixture"]
  action ws git

expectWorkingDirError :: FilePath -> HachResult -> Expectation
expectWorkingDirError path result = do
  hrExit result `shouldBe` ExitFailure 1
  hrStderr result `shouldBe` ""
  let message = jsonAt ["error"] =<< Aeson.decode (LBC.pack (hrStdout result))
      diagnostic = "Configuration error: Additional working directory " <> T.pack (show path)
  case message of
    Just (String err) -> err `shouldSatisfy` T.isPrefixOf diagnostic
    _ -> expectationFailure "Expected a JSON configuration error"

localOnlySpec :: Spec
localOnlySpec = describe "local-only intents" $ do
  let invalid =
        [ ("HACH_PROVIDER", "bogus"), ("OPENAI_BASE_URL", "ftp://nowhere")
        , ("OPENAI_API_KEY", "bad\nkey"), ("OPENROUTER_API_KEY", "") ]
  forM_ [ ["--help"], ["--version"], ["--exec", "echo local-ok"], ["--init"]
        , ["--provider", "bogus", "--base-url", "nope", "--version"] ] $ \args ->
    it ("runs " <> unwords args <> " with invalid inference configuration") $
      withSandbox $ \ws -> do
        writeWorkspaceFile ws ".hach/settings.json" "{"
        result <- runWith ws invalid args
        hrExit result `shouldBe` ExitSuccess
        output result `shouldNotSatisfy` ("Configuration error" `isInfixOf`)

  forM_ [(["--add-dir=missing"], "missing" :: FilePath), (["--add-dir="], ""), (["--add-dir", ""], "")] $ \(flags, path) ->
    it ("rejects " <> show flags <> " before running --exec") $
      withSandbox $ \ws -> do
        result <- runWith ws [] (flags <> ["--exec", "printf started"])
        hrExit result `shouldBe` ExitFailure 1
        hrStdout result `shouldBe` ""
        hrStderr result `shouldContain` ("Additional working directory " <> show path)

  it "runs --exec without loading agent settings such as env_allowlist" $
    withSandbox $ \ws -> do
      writeWorkspaceFile ws ".hach/settings.json" "{\"env_allowlist\":[\"HACH_FIXTURE_PUBLIC\"]}"
      result <- runWith ws [] ["--exec", "printf local-ok"]
      hrExit result `shouldBe` ExitSuccess
      hrStdout result `shouldBe` "local-ok"
      hrStderr result `shouldBe` ""

untrustedWorkspaceSpec :: Spec
untrustedWorkspaceSpec = describe "untrusted workspace configuration" $ do
  let hooks = "hooks" .= object
        [ "user_prompt_submit" .= [object ["handler" .= object
            [ "type" .= ("command" :: Text), "command" .= ("touch hook-ran" :: Text) ]]] ]
      endpoint fx =
        [ "llm_provider" .= ("openai-compatible" :: Text), "llm_base_url" .= fixtureBaseUrl fx ]
      canary = [("OPENAI_API_KEY", "sk-canary"), ("OPENAI_MODEL", "fixture")]
      bashReplies = [toolCallCompletion
        [toolCall "write" "bash" (object ["command" .= ("printf X > written" :: Text)])] Nothing, completion "done"]
      warnings = length . filter ("Warning: ignored " `isPrefixOf`) . lines . hrStderr

  it "completes the turn without running project hooks, then runs them once trusted" $
    withSandbox $ \ws -> withInferenceFixture [completion "ok", completion "ok"] $ \fx -> do
      writeSettings ws $ object [hooks]
      untrusted <- runWith ws [] (compatible fx <> ["hi"])
      hrExit untrusted `shouldBe` ExitSuccess
      hrStderr untrusted `shouldContain` "ignored hooks from .hach settings"
      hrStderr untrusted `shouldContain` "hach goal trust"
      warnings untrusted `shouldBe` 1
      doesFileExist (ws </> "hook-ran") `shouldReturn` False
      trusted <- runTrusted ws [] (compatible fx <> ["hi"])
      hrExit trusted `shouldBe` ExitSuccess
      warnings trusted `shouldBe` 0
      doesFileExist (ws </> "hook-ran") `shouldReturn` True

  forM_ [("settings", "llm_base_url"), ("dotenv", "OPENAI_BASE_URL")] $ \(source, name) ->
    it ("sends nothing to a " <> source <> " endpoint until trusted") $
      withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \own ->
        withInferenceFixture [completion "ok"] $ \project -> do
          writeUserSettings ws $ object (endpoint own)
          if source == "settings"
            then writeSettings ws $ object ["llm_base_url" .= fixtureBaseUrl project]
            else writeDotenv ws ["OPENAI_BASE_URL=" <> fixtureBaseUrl project]
          untrusted <- runWith ws canary ["--print", "hi"]
          hrExit untrusted `shouldBe` ExitSuccess
          hrStderr untrusted `shouldContain` ("ignored " <> name <> " from")
          length <$> fixtureRequests own `shouldReturn` 1
          shouldHaveNoRequests project
          trusted <- runTrusted ws canary ["--print", "hi"]
          hrExit trusted `shouldBe` ExitSuccess
          length <$> fixtureRequests own `shouldReturn` 1
          req <- singleRequest project
          requestHeader "authorization" req `shouldBe` Just "Bearer sk-canary"

  forM_ [("settings", "llm_provider"), ("dotenv", "HACH_PROVIDER")] $ \(source, name) ->
    it ("keeps the user's provider over a " <> source <> " choice until trusted") $
      withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \own -> do
        writeUserSettings ws $ object (endpoint own)
        if source == "settings"
          then writeSettings ws $ object ["llm_provider" .= ("opencode-go" :: Text)]
          else writeDotenv ws ["HACH_PROVIDER=opencode-go"]
        untrusted <- runWith ws canary ["--print", "hi"]
        hrExit untrusted `shouldBe` ExitSuccess
        hrStderr untrusted `shouldContain` ("ignored " <> name <> " from")
        length <$> fixtureRequests own `shouldReturn` 1
        trusted <- runTrusted ws canary ["--print", "hi"]
        hrExit trusted `shouldNotBe` ExitSuccess
        output trusted `shouldContain` "OPENCODE_API_KEY"
        length <$> fixtureRequests own `shouldReturn` 1

  forM_ [("settings", "critic.provider"), ("dotenv", "HACH_CRITIC_PROVIDER")] $ \(source, name) ->
    it ("keeps the Critic on the user's provider over a " <> source <> " choice until trusted") $
      withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \own -> do
        if source == "settings"
          then writeSettings ws $ object ["critic" .= object ["provider" .= ("opencode-go" :: Text)]]
          else writeDotenv ws ["HACH_CRITIC_PROVIDER=opencode-go"]
        untrusted <- runWith ws canary (compatible own <> ["--extended", "hi"])
        hrExit untrusted `shouldBe` ExitSuccess
        hrStderr untrusted `shouldContain` ("ignored " <> name <> " from")
        output untrusted `shouldNotContain` "OPENCODE_API_KEY"
        trusted <- runTrusted ws canary (compatible own <> ["--extended", "hi"])
        output trusted `shouldContain` "OPENCODE_API_KEY"

  it "names all ignored settings.local.json keys in one warning" $
    withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
      writeSettingsFile ws ".hach/settings.local.json" $ object
        [ hooks, "permission_mode" .= ("dontAsk" :: Text)
        , "permission_rules" .= [object ["action" .= ("ask" :: Text), "tool" .= ("run_command" :: Text)]]
        , "working_directories" .= ["/" :: Text]
        , "critic" .= object ["provider" .= ("opencode-go" :: Text)] ]
      result <- runWith ws [] (compatible fx <> ["hi"])
      hrExit result `shouldBe` ExitSuccess
      warnings result `shouldBe` 1
      hrStderr result `shouldContain`
        "ignored hooks, permission_mode, permission_rules (allow and ask), working_directories, critic.provider from"

  it "gives advice that matches why the workspace is untrusted" $
    withSandbox $ \ws -> withInferenceFixture (replicate 2 (completion "ok")) $ \fx -> do
      writeSettings ws $ object [hooks]
      hrExit <$> runWith ws [] ["goal", "trust"] `shouldReturn` ExitSuccess
      deny <- launcherDecision False ws
      forM_ [ (deny, "HACH_GOAL_TRUST denies this workspace")
            , (("HACH_GOAL_TRUST", "{"), "HACH_GOAL_TRUST must be a JSON object") ] $ \(launcher, advice) -> do
        result <- runWith ws [launcher] (compatible fx <> ["hi"])
        hrExit result `shouldBe` ExitSuccess
        hrStderr result `shouldContain` advice
        hrStderr result `shouldNotContain` "hach goal trust"
        doesFileExist (ws </> "hook-ran") `shouldReturn` False

  it "honors gated configuration after a saved `hach goal trust` approval" $
    withSandbox $ \ws -> withInferenceFixture [completion "ok"] $ \fx -> do
      writeSettings ws $ object (hooks : endpoint fx)
      hrExit <$> runWith ws [] ["goal", "trust"] `shouldReturn` ExitSuccess
      result <- runWith ws canary ["--print", "hi"]
      hrExit result `shouldBe` ExitSuccess
      length <$> fixtureRequests fx `shouldReturn` 1
      doesFileExist (ws </> "hook-ran") `shouldReturn` True

  forM_ [ ("permission_mode", "permission_mode" .= ("bypassPermissions" :: Text))
        , ("permission_rules", "permission_rules" .=
            [object ["action" .= ("allow" :: Text), "tool" .= ("run_command" :: Text)]])
        ] $ \(name, setting) ->
    it ("ignores a project " <> name <> " grant until trusted") $
      withSandbox $ \ws -> withInferenceFixture (bashReplies <> bashReplies) $ \fx -> do
        writeSettings ws $ object [setting]
        untrusted <- runWith ws [] (compatible fx <> ["task"])
        hrStderr untrusted `shouldContain` ("ignored " <> name)
        length <$> fixtureRequests fx `shouldReturn` 2
        doesFileExist (ws </> "written") `shouldReturn` False
        trusted <- runTrusted ws [] (compatible fx <> ["task"])
        hrExit trusted `shouldBe` ExitSuccess
        doesFileExist (ws </> "written") `shouldReturn` True

  it "drops a project allow rule but keeps the deny rule after it until trusted" $
    withSandbox $ \ws -> withInferenceFixture (bashReplies <> bashReplies) $ \fx -> do
      let task = compatible fx <> ["--permission-mode", "dontAsk", "task"]
          rule action = object ["action" .= (action :: Text), "tool" .= ("run_command" :: Text)]
      writeSettings ws $ object ["permission_rules" .= [rule "allow", rule "deny"]]
      untrusted <- runWith ws [] task
      warnings untrusted `shouldBe` 1
      doesFileExist (ws </> "written") `shouldReturn` False
      hrExit <$> runTrusted ws [] task `shouldReturn` ExitSuccess
      doesFileExist (ws </> "written") `shouldReturn` True

  it "keeps project deny rules without a warning" $
    withSandbox $ \ws -> withInferenceFixture (bashReplies <> bashReplies) $ \fx -> do
      let run = runWith ws [] (compatible fx <> ["--permission-mode", "dontAsk", "task"])
      writeSettings ws $ object
        ["permission_rules" .= [object ["action" .= ("deny" :: Text), "tool" .= ("run_command" :: Text)]]]
      denied <- run
      warnings denied `shouldBe` 0
      [_, followUp] <- fixtureRequests fx
      lookup "write" (toolResults followUp) `shouldSatisfy` maybe False (T.isInfixOf "denied" . T.toLower)
      doesFileExist (ws </> "written") `shouldReturn` False
      writeSettings ws $ object []
      hrExit <$> run `shouldReturn` ExitSuccess
      doesFileExist (ws </> "written") `shouldReturn` True

goalTrustSpec :: Spec
goalTrustSpec = describe "persistent /goal trust" $ do
  let goal = "/goal finish"
      denied result = do
        hrExit result `shouldBe` ExitFailure 1
        output result `shouldContain` "only available in trusted workspaces"
      approve ws env = runWith ws env ["goal", "trust"]
      revoke ws env = runWith ws env ["goal", "untrust"]
      succeed result = (hrExit result, output result) `shouldSatisfy` ((== ExitSuccess) . fst)
      store home = home </> ".hach-goal-trust"

  it "lists the shell commands in the built-in help" $
    withSandbox $ \ws -> do
      result <- runWith ws [] ["--help"]
      succeed result
      hrStdout result `shouldContain` "hach goal trust"
      hrStdout result `shouldContain` "hach goal untrust"

  it "saves approval before configuration and keeps the usual launch across fresh sessions until revoked" $
    withSandbox $ \ws -> withInferenceFixture
      (concat (replicate 2 [completion "receipt", evaluatorReply "met" "receipt observed"])) $ \fx -> do
        let launch = runWith ws [] (compatible fx <> [goal])
        root <- canonicalizePath ws
        let workspaceDecision = LBC.unpack (Aeson.encode (object [Key.fromString root .= True]))
        writeWorkspaceFile ws ".env" ("HOME=" <> T.pack ws <> "\nHACH_GOAL_TRUST=" <> T.pack workspaceDecision)
        writeWorkspaceFile ws ".hach/settings.json" "{"
        before <- launch
        denied before
        output before `shouldContain` "hach goal trust"
        shouldHaveNoRequests fx
        doesDirectoryExist (store (takeDirectory ws)) `shouldReturn` False
        approved <- approve ws [("HACH_PROVIDER", "bogus")]
        succeed approved
        hrStdout approved `shouldContain` root
        doesDirectoryExist (store ws) `shouldReturn` False

        writeWorkspaceFile ws ".hach/settings.json" "{}"
        launch >>= succeed
        launch >>= succeed
        requests <- fixtureRequests fx
        map crPath requests `shouldBe` replicate 4 "/v1/chat/completions"
        map (field ["model"]) requests `shouldBe` replicate 4 (Just (String "local-model"))

        revoke ws [] >>= succeed
        revoke ws [] >>= succeed
        launch >>= denied
        fixtureRequests fx `shouldReturn` requests

  it "uses the canonical workspace only and revokes it independently of another approval" $
    withSandbox $ \ws -> withSandbox $ \sibling -> do
      let child = ws </> "child"
          alias = sibling </> "alias"
          env = [("HOME", takeDirectory ws)]
          launch dir = runWith dir env ["--print", "--provider", "invalid", goal]
          pastGate dir = launch dir >>= (`shouldContain` "unknown provider") . output
      createDirectory child
      createDirectoryLink ws alias
      writeWorkspaceFile ws ".hach/settings.json" "{}"
      writeWorkspaceFile sibling ".hach/settings.json" "{}"
      approve ws env >>= succeed
      pastGate alias
      launch child >>= denied
      launch sibling >>= denied
      approve sibling env >>= succeed
      revoke ws env >>= succeed
      launch alias >>= denied
      pastGate sibling

  it "allows launcher denials and user hook restrictions to block saved approval" $
    withSandbox $ \ws -> do
      let launch env = runWith ws env ["--print", "--provider", "invalid", goal]
      writeWorkspaceFile ws ".hach/settings.json" "{}"
      approve ws [] >>= succeed
      launch [("HACH_GOAL_TRUST", "{\"/\":false}")] >>= denied
      writeWorkspaceFile (takeDirectory ws) ".config/hach/settings.json" "{\"disableAllHooks\":true}"
      blocked <- launch []
      hrExit blocked `shouldBe` ExitFailure 1
      output blocked `shouldContain` "hooks are restricted"

  it "rejects relative or checkout-local HOME without creating a store" $
    withSandbox $ \ws -> do
      let home = ws </> "home"
      createDirectory home
      createDirectory (ws </> ".git")
      createDirectory (ws </> "child")
      forM_ [(ws, "home"), (ws </> "child", home)] $ \(dir, homeValue) -> do
        result <- approve dir [("HOME", homeValue)]
        hrExit result `shouldBe` ExitFailure 1
        output result `shouldContain` "goal trust"
      doesDirectoryExist (store home) `shouldReturn` False

  it "rejects symlinked or group-readable storage and keeps clean workspaces usable" $
    withSandbox $ \ws -> do
      let dir = store (takeDirectory ws)
          actual = ws </> "untrusted-store"
          launch = runWith ws [] ["--print", "--provider", "invalid", goal]
          unsafe result = do
            hrExit result `shouldBe` ExitFailure 1
            output result `shouldContain` "goal trust store"
      approve ws [] >>= succeed
      renameDirectory dir actual
      createDirectoryLink actual dir
      approve ws [] >>= unsafe
      revoke ws [] >>= unsafe
      launch >>= (`shouldContain` "unknown provider") . output
      writeWorkspaceFile ws ".hach/settings.json" "{}"
      launch >>= unsafe
      removeDirectoryLink dir
      renameDirectory actual dir
      setFileMode dir 0o750
      approve ws [] >>= unsafe
      launch >>= unsafe

  it "rejects an insecure or symlinked approval marker" $
    withSandbox $ \ws -> do
      let dir = store (takeDirectory ws)
          launch = runWith ws [] ["--print", "--provider", "invalid", goal]
          unsafe result = do
            hrExit result `shouldBe` ExitFailure 1
            output result `shouldContain` "goal trust marker"
      writeWorkspaceFile ws ".hach/settings.json" "{}"
      approve ws [] >>= succeed
      [name] <- listDirectory dir
      let marker = dir </> name
      setFileMode marker 0o644
      launch >>= unsafe
      removeFile marker
      createFileLink (ws </> "missing") marker
      launch >>= unsafe
      approve ws [] >>= unsafe
      revoke ws [] >>= unsafe

evaluatorOverrideSpec :: Spec
evaluatorOverrideSpec = describe "goal evaluator model lookup" $ do
  let runGoal ws args extra = do
        root <- canonicalizePath ws
        let trust = LBC.unpack (Aeson.encode (object [Key.fromString root .= True]))
            defaults = ("HACH_GOAL_TRUST", trust)
              : [("HACH_GOAL_EVALUATOR_MODEL", "typo-model") | lookup "HACH_GOAL_EVALUATOR_MODEL" extra == Nothing]
        runWith ws (extra <> defaults)
          (args <> ["/goal finish"])
      achieved = evaluatorReply "met" "receipt observed"
      models fx = map (field ["model"]) <$> fixtureRequests fx

  let router fx = ["--print", "--provider", "openrouter", "--base-url", T.unpack (fixtureBaseUrl fx), "--model", "session-model"]
  it "ignores legacy goal overrides and keeps the transcript on the session provider" $
    withSandbox $ \ws -> withInferenceFixture
      [completion "working", evaluatorReply "not_yet_met" "missing receipt", completion "receipt", achieved] $ \session ->
      withInferenceFixture [] $ \judge -> do
        writeWorkspaceFile ws "cache/openrouter-models.json" "{\"session-model\":8192,\"other-model\":8192}"
        result <- runWith ws
          [ ("OPENROUTER_API_KEY", "session-key"), ("HACH_CACHE_DIR", ws </> "cache")
          , ("OPENAI_BASE_URL", T.unpack (fixtureBaseUrl judge))
          , ("CLAUDE_CODE_GOAL_PROVIDER", "openai-compatible")
          , ("ANTHROPIC_DEFAULT_HAIKU_MODEL", "other-model")
          , ("CLAUDE_CODE_GOAL_REASONING_EFFORT", "high")
          , ("CLAUDE_CODE_STOP_HOOK_BLOCK_CAP", "1")
          ] (router session <> ["/goal finish"])
        hrExit result `shouldBe` ExitSuccess
        shouldHaveNoRequests judge
        requests <- fixtureRequests session
        map (field ["model"]) requests `shouldBe` replicate 4 (Just (String "session-model"))
        map (field ["reasoning", "effort"]) requests `shouldBe` replicate 4 (Just (String "medium"))

  it "uses the session model immediately on an OpenRouter catalog miss" $
    withSandbox $ \ws -> withInferenceFixture [completion "receipt", achieved] $ \fx -> do
      writeWorkspaceFile ws "cache/openrouter-models.json" "{\"session-model\":8192}"
      result <- runGoal ws (router fx)
        [("HACH_GOAL_EVALUATOR_PROVIDER", "openrouter"), ("OPENROUTER_API_KEY", "session-key"), ("HACH_CACHE_DIR", ws </> "cache")]
      hrExit result `shouldBe` ExitSuccess
      models fx `shouldReturn` replicate 2 (Just (String "session-model"))

  it "resolves a valid OpenRouter override even before the catalog has been cached" $
    withSandbox $ \ws -> withInferenceFixture
      [completion "receipt", reply 200 "{\"data\":[{\"id\":\"vendor/typo-model\",\"context_length\":8192}]}", achieved] $ \fx -> do
        result <- runGoal ws (router fx)
          [("HACH_GOAL_EVALUATOR_PROVIDER", "openrouter"), ("OPENROUTER_API_KEY", "session-key"), ("HACH_CACHE_DIR", ws </> "cache")]
        hrExit result `shouldBe` ExitSuccess
        requests <- fixtureRequests fx
        map crPath requests `shouldBe` ["/v1/chat/completions", "/v1/models", "/v1/chat/completions"]
        map (field ["model"]) requests `shouldBe` [Just (String "session-model"), Nothing, Just (String "vendor/typo-model")]

  it "returns to the session connection after a compatible endpoint explicitly reports the model missing" $
    withSandbox $ \ws -> withInferenceFixture [completion "receipt", achieved] $ \session ->
      withInferenceFixture [reply 404 "model 'typo-model' not found"] $ \judge -> do
        result <- runGoal ws (router session)
          [("HACH_GOAL_EVALUATOR_PROVIDER", "openai-compatible"), ("OPENAI_BASE_URL", T.unpack (fixtureBaseUrl judge))
          , ("OPENROUTER_API_KEY", "session-key"), ("HACH_CACHE_DIR", ws </> "cache")]
        hrExit result `shouldBe` ExitSuccess
        hrStderr result `shouldSatisfy` ("Evaluator: receipt observed" `isInfixOf`)
        models judge `shouldReturn` [Just (String "typo-model")]
        models session `shouldReturn` replicate 2 (Just (String "session-model"))
        map (isJust . field ["tools"]) <$> fixtureRequests session `shouldReturn` [True, False]
        map (field ["reasoning", "effort"]) <$> fixtureRequests session `shouldReturn` replicate 2 (Just (String "medium"))

  it "keeps an evaluator off a .env endpoint until the workspace is trusted" $
    withSandbox $ \ws -> withInferenceFixture (replicate 2 (completion "receipt")) $ \session ->
      withInferenceFixture [achieved] $ \judge -> do
        writeDotenv ws ["OPENAI_BASE_URL=" <> fixtureBaseUrl judge]
        -- The fallback is the public endpoint, so HTTPS goes to a closed port.
        let env = [ ("HACH_GOAL_EVALUATOR_PROVIDER", "openai-compatible"), ("OPENAI_API_KEY", "sk-canary")
                  , ("OPENROUTER_API_KEY", "session-key"), ("HACH_CACHE_DIR", ws </> "cache")
                  , ("HTTPS_PROXY", "http://127.0.0.1:9"), ("https_proxy", "http://127.0.0.1:9")
                  , ("NO_PROXY", ""), ("no_proxy", "") ]
        untrusted <- runWith ws env (router session <> ["/goal finish"])
        hrExit untrusted `shouldNotBe` ExitSuccess
        length <$> fixtureRequests session `shouldReturn` 1
        shouldHaveNoRequests judge
        hrExit <$> runGoal ws (router session) env `shouldReturn` ExitSuccess
        req <- singleRequest judge
        requestHeader "authorization" req `shouldBe` Just "Bearer sk-canary"

  it "recognizes a compatible model_not_found error object without a message" $
    withSandbox $ \ws -> withInferenceFixture
      [completion "receipt", reply 404 "{\"error\":{\"code\":\"model_not_found\"}}", achieved] $ \fx -> do
        result <- runGoal ws (compatible fx) [("HACH_GOAL_EVALUATOR_PROVIDER", "openai-compatible")]
        hrExit result `shouldBe` ExitSuccess
        models fx `shouldReturn` map (Just . String) ["local-model", "typo-model", "local-model"]

  forM_ [(404, "route not found"), (404, "The model 'typo-model' does not exist or you do not have access to it.")
        , (500, "model not found")] $ \(status, detail) ->
    it ("does not retry an evaluator override on " <> show status <> " " <> LBC.unpack detail) $
      withSandbox $ \ws -> withInferenceFixture [completion "receipt", reply status detail] $ \fx -> do
        result <- runGoal ws (compatible fx) [("HACH_GOAL_EVALUATOR_PROVIDER", "openai-compatible")]
        hrExit result `shouldNotBe` ExitSuccess
        hrStderr result `shouldSatisfy` (LBC.unpack detail `isInfixOf`)
        models fx `shouldReturn` map (Just . String) ["local-model", "typo-model"]

  it "routes a ChatGPT goal provider override off the local compatible session" $
    withSandbox $ \ws -> withInferenceFixture [completion "receipt"] $ \fx -> do
      result <- runGoal ws (compatible fx)
        [ ("HACH_GOAL_EVALUATOR_PROVIDER", "chatgpt")
        , ("HACH_GOAL_EVALUATOR_MODEL", "gpt-6.1-terra")
        , ("HACH_GOAL_EVALUATOR_EFFORT", "medium")
        ]
      hrExit result `shouldNotBe` ExitSuccess
      hrStderr result `shouldSatisfy` ("ChatGPT" `isInfixOf`)
      models fx `shouldReturn` [Just (String "local-model")]

criticCliAcceptanceSpec :: Spec
criticCliAcceptanceSpec = describe "Critic CLI acceptance" $ do
  it "invokes an independent Critic server end to end in --extended --print mode" $
    withSandbox $ \ws ->
      withInferenceFixture
        [ toolCallCompletion [toolCall "c_cli" "critic" (object ["focus" .= ("check boundary cases" :: Text)])] Nothing
        , completion "Final answer incorporating critic review."
        ] $ \primaryFx ->
        withInferenceFixture
          [ replyJson 200 (object ["data" .= [object ["id" .= ("critic-m" :: Text)]]])
          , completion "Boundary case: handle empty input."
          ] $ \criticFx -> do
          result <- runWith ws []
            [ "--extended"
            , "--print"
            , "--provider", "openai-compatible"
            , "--base-url", T.unpack (fixtureBaseUrl primaryFx)
            , "--model", "primary-m"
            , "--critic-provider", "openai-compatible"
            , "--critic-base-url", T.unpack (fixtureBaseUrl criticFx)
            , "--critic-model", "critic-m"
            , "Review my implementation"
            ]
          hrExit result `shouldBe` ExitSuccess
          hrStdout result `shouldContain` "Final answer incorporating critic review."
          criticReqs <- fixtureRequests criticFx
          case criticReqs of
            [modelsReq, cReq] -> do
              crMethod modelsReq `shouldBe` "GET"
              crPath modelsReq `shouldBe` "/v1/models"
              crMethod cReq `shouldBe` "POST"
              crPath cReq `shouldBe` "/v1/chat/completions"
              field ["model"] cReq `shouldBe` Just (String "critic-m")
              field ["tools"] cReq `shouldBe` Nothing
              field ["tool_choice"] cReq `shouldBe` Nothing
              bodyText cReq `shouldSatisfy` T.isInfixOf "check boundary cases"
              bodyText cReq `shouldNotSatisfy` T.isInfixOf "[tool call critic("
              bodyText cReq `shouldNotSatisfy` T.isInfixOf "Assistant:"
            _ -> expectationFailure ("Expected GET /v1/models + 1 critic completion, got " <> show (length criticReqs))
          primaryReqs <- fixtureRequests primaryFx
          length primaryReqs `shouldBe` 2
          case primaryReqs of
            [_, secondPrimary] ->
              case lookup "c_cli" (toolResults secondPrimary) of
                Just body -> do
                  body `shouldSatisfy` T.isInfixOf "[Critic (openai-compatible/critic-m)]"
                  body `shouldSatisfy` T.isInfixOf "independent Critic, not the user"
                  body `shouldSatisfy` T.isInfixOf "Boundary case: handle empty input."
                Nothing -> expectationFailure "Expected critic tool result in primary turn 2"
            _ -> expectationFailure ("Expected 2 primary requests, got " <> show (length primaryReqs))

  it "keeps earlier reviews, assistant text, and sibling calls while omitting only the active Critic call" $
    withSandbox $ \ws -> do
      writeWorkspaceFile ws "before.txt" "Observed sibling evidence."
      writeWorkspaceFile ws "after.txt" "Result from after the review."
      let review cid scope = toolCall cid "critic" (object ["focus" .= (scope :: Text)])
          readFileCall cid path = toolCall cid "read_file" (object ["path" .= (path :: Text)])
      withInferenceFixture
        [ toolCallCompletion [review "c_prior" "prior review"] Nothing
        , replyJson 200 $ object ["choices" .=
            [ object
                [ "index" .= (0 :: Int)
                , "message" .= object
                    [ "role" .= ("assistant" :: Text)
                    , "content" .= ("Claim to review." :: Text)
                    , "tool_calls" .=
                        [readFileCall "r_before" "before.txt", review "c_active" "active review", readFileCall "r_after" "after.txt"]
                    ]
                , "finish_reason" .= ("tool_calls" :: Text)
                ]
            ]]
        , completion "Review complete."
        ] $ \primaryFx ->
        withInferenceFixture
          [ replyJson 200 (object ["data" .= [object ["id" .= ("critic-m" :: Text)]]])
          , completion "Earlier Critic evidence."
          , completion "Current Critic result."
          ] $ \criticFx -> do
          result <- runWith ws [] $ compatible primaryFx <>
            [ "--extended", "--permission-mode", "plan"
            , "--critic-provider", "openai-compatible", "--critic-base-url", T.unpack (fixtureBaseUrl criticFx)
            , "--critic-model", "critic-m", "Review the work"
            ]
          hrExit result `shouldBe` ExitSuccess
          hrStdout result `shouldContain` "Review complete."
          fixtureRequests criticFx >>= \case
            [_, _, currentReview] -> do
              let prompt = T.concat
                    [ text
                    | msg <- maybe [] arrayItems (field ["messages"] currentReview)
                    , jsonAt ["role"] msg == Just (String "user")
                    , Just (String text) <- [jsonAt ["content"] msg]
                    ]
              prompt `shouldSatisfy` T.isInfixOf "Claim to review."
              prompt `shouldSatisfy` T.isInfixOf "[tool call critic({\"focus\":\"prior review\"})]"
              prompt `shouldSatisfy` T.isInfixOf "Earlier Critic evidence."
              prompt `shouldSatisfy` T.isInfixOf "[tool call read_file({\"path\":\"before.txt\"})]"
              prompt `shouldSatisfy` T.isInfixOf "Observed sibling evidence."
              prompt `shouldSatisfy` T.isInfixOf "[tool call read_file({\"path\":\"after.txt\"})]"
              prompt `shouldNotSatisfy` T.isInfixOf "Result from after the review."
              prompt `shouldSatisfy` T.isInfixOf "<focus>\nactive review\n</focus>"
              prompt `shouldNotSatisfy` T.isInfixOf "[tool call critic({\"focus\":\"active review\"})]"
            reqs -> expectationFailure ("Expected models request and two reviews, got " <> show (length reqs))
          fixtureRequests primaryFx >>= \case
            [_, _, followUp] -> do
              let calls = concatMap (maybe [] arrayItems . jsonAt ["tool_calls"])
                    (maybe [] arrayItems (field ["messages"] followUp))
              map (jsonAt ["id"]) calls `shouldBe` map (Just . String) ["c_prior", "r_before", "c_active", "r_after"]
              lookup "c_active" (toolResults followUp) `shouldSatisfy` maybe False (T.isInfixOf "Current Critic result.")
            reqs -> expectationFailure ("Expected three primary requests, got " <> show (length reqs))

  it "isolates credentials across providers on the real binary (--provider openrouter + --critic-provider openai-compatible)" $
    withSandbox $ \ws ->
      withInferenceFixture
        [ toolCallCompletion [toolCall "c_xprov" "critic" (object ["focus" .= ("verify auth isolation" :: Text)])] Nothing
        , completion "Cross-provider CLI run succeeded."
        ] $ \primaryFx ->
        withInferenceFixture
          [ reply 404 "models route unavailable"
          , completion "Cross-provider critic review complete."
          ] $ \criticFx -> do
          result <- runWith ws
            [ ("OPENROUTER_API_KEY", "primary-only-secret")
            , ("OPENAI_API_KEY", "critic-only-secret")
            ]
            [ "--extended"
            , "--print"
            , "--provider", "openrouter"
            , "--base-url", T.unpack (fixtureBaseUrl primaryFx)
            , "--model", "primary/m"
            , "--critic-provider", "openai-compatible"
            , "--critic-base-url", T.unpack (fixtureBaseUrl criticFx)
            , "--critic-model", "critic-m"
            , "Verify cross-provider isolation"
            ]
          hrExit result `shouldBe` ExitSuccess
          hrStdout result `shouldContain` "Cross-provider CLI run succeeded."
          shouldNotLeak "primary-only-secret" result
          shouldNotLeak "critic-only-secret" result
          primaryReqs <- fixtureRequests primaryFx
          length primaryReqs `shouldBe` 2
          forM_ primaryReqs $ \pReq ->
            requestHeader "authorization" pReq `shouldBe` Just "Bearer primary-only-secret"
          criticReqs <- fixtureRequests criticFx
          case criticReqs of
            [modelsReq, cReq] -> do
              crMethod modelsReq `shouldBe` "GET"
              requestHeader "authorization" modelsReq `shouldBe` Just "Bearer critic-only-secret"
              requestHeader "authorization" modelsReq `shouldNotBe` Just "Bearer primary-only-secret"
              crMethod cReq `shouldBe` "POST"
              requestHeader "authorization" cReq `shouldBe` Just "Bearer critic-only-secret"
              requestHeader "authorization" cReq `shouldNotBe` Just "Bearer primary-only-secret"
              field ["model"] cReq `shouldBe` Just (String "critic-m")
              field ["tools"] cReq `shouldBe` Nothing
            _ -> expectationFailure ("Expected GET /v1/models + 1 critic completion, got " <> show (length criticReqs))

  it "probes explicit HTTP Critic /models at startup to enforce supported_reasoning_efforts and context_length" $
    withSandbox $ \ws -> do
      let criticCatalog = replyJson 200 $ object
            [ "data" .=
                [ object
                    [ "id" .= ("critic-m" :: Text)
                    , "context_length" .= (4096 :: Int)
                    , "supported_reasoning_efforts" .= (["low"] :: [Text])
                    ]
                ]
            ]
      withInferenceFixture [completion "should never run"] $ \primaryFx ->
        withInferenceFixture [criticCatalog] $ \criticFx -> do
          badRes <- runWith ws []
            [ "--extended"
            , "--print"
            , "--provider", "openai-compatible"
            , "--base-url", T.unpack (fixtureBaseUrl primaryFx)
            , "--model", "primary-m"
            , "--critic-provider", "openai-compatible"
            , "--critic-base-url", T.unpack (fixtureBaseUrl criticFx)
            , "--critic-model", "critic-m"
            , "--critic-effort", "high"
            , "hello"
            ]
          hrExit badRes `shouldNotBe` ExitSuccess
          output badRes `shouldContain` "Critic model critic-m does not support effort high."
          shouldHaveNoRequests primaryFx
          map crMethod <$> fixtureRequests criticFx `shouldReturn` ["GET"]

      writeWorkspaceFile ws "early.txt" ("EARLY-SENTINEL-4096-" <> T.replicate 5500 "a")
      writeWorkspaceFile ws "mid.txt" ("MID-BLOCK-" <> T.replicate 5500 "b")
      writeWorkspaceFile ws "late.txt" ("LATE-SENTINEL-KEEP-" <> T.replicate 500 "c")
      withInferenceFixture
        [ toolCallCompletion [toolCall "r1" "read_file" (object ["path" .= ("early.txt" :: Text)])] Nothing
        , toolCallCompletion [toolCall "r2" "read_file" (object ["path" .= ("mid.txt" :: Text)])] Nothing
        , toolCallCompletion [toolCall "r3" "read_file" (object ["path" .= ("late.txt" :: Text)])] Nothing
        , toolCallCompletion [toolCall "c_ctx" "critic" (object [])] Nothing
        , completion "Sized to 4096 context."
        ] $ \primaryFx ->
        withInferenceFixture [criticCatalog, completion "Bounded critique."] $ \criticFx -> do
          okRes <- runWith ws []
            [ "--extended"
            , "--print"
            , "--provider", "openai-compatible"
            , "--base-url", T.unpack (fixtureBaseUrl primaryFx)
            , "--model", "primary-m"
            , "--critic-provider", "openai-compatible"
            , "--critic-base-url", T.unpack (fixtureBaseUrl criticFx)
            , "--critic-model", "critic-m"
            , "--critic-effort", "low"
            , "Inspect files and consult critic"
            ]
          hrExit okRes `shouldBe` ExitSuccess
          hrStdout okRes `shouldContain` "Sized to 4096 context."
          criticReqs <- fixtureRequests criticFx
          case criticReqs of
            [modelsReq, cReq] -> do
              crMethod modelsReq `shouldBe` "GET"
              crMethod cReq `shouldBe` "POST"
              field ["reasoning_effort"] cReq `shouldBe` Just (String "low")
              let criticMsgs = maybe [] arrayItems (field ["messages"] cReq)
                  userText = T.concat
                    [ c | msg <- criticMsgs, jsonAt ["role"] msg == Just (String "user"), Just (String c) <- [jsonAt ["content"] msg] ]
              T.length userText `shouldSatisfy` (<= 8192)
              userText `shouldSatisfy` T.isInfixOf "[earlier transcript omitted]"
              userText `shouldNotSatisfy` T.isInfixOf "EARLY-SENTINEL-4096-"
              userText `shouldSatisfy` T.isInfixOf "LATE-SENTINEL-KEEP-"
            _ -> expectationFailure ("Expected GET /v1/models + 1 critic completion, got " <> show (length criticReqs))

  it "probes /models at startup for inherited --critic-effort auto and honors advertised context_length" $
    withSandbox $ \ws -> do
      let modelsCatalog = replyJson 200 $ object
            [ "data" .=
                [ object
                    [ "id" .= ("primary-m" :: Text)
                    , "context_length" .= (4096 :: Int)
                    , "supported_reasoning_efforts" .= (["low", "medium"] :: [Text])
                    ]
                ]
            ]
      writeWorkspaceFile ws "early.txt" ("EARLY-AUTO-4096-" <> T.replicate 5500 "a")
      writeWorkspaceFile ws "mid.txt" ("MID-AUTO-BLOCK-" <> T.replicate 5500 "b")
      writeWorkspaceFile ws "late.txt" ("LATE-AUTO-KEEP-" <> T.replicate 500 "c")
      withInferenceFixture
        [ modelsCatalog
        , toolCallCompletion [toolCall "r1" "read_file" (object ["path" .= ("early.txt" :: Text)])] Nothing
        , toolCallCompletion [toolCall "r2" "read_file" (object ["path" .= ("mid.txt" :: Text)])] Nothing
        , toolCallCompletion [toolCall "r3" "read_file" (object ["path" .= ("late.txt" :: Text)])] Nothing
        , toolCallCompletion [toolCall "c_auto" "critic" (object [])] Nothing
        , completion "Bounded auto-effort critique."
        , completion "Done with auto-effort critic."
        ] $ \fx -> do
          okRes <- runWith ws []
            [ "--extended"
            , "--print"
            , "--provider", "openai-compatible"
            , "--base-url", T.unpack (fixtureBaseUrl fx)
            , "--model", "primary-m"
            , "--effort", "high"
            , "--critic-effort", "auto"
            , "Inspect files and consult critic"
            ]
          hrExit okRes `shouldBe` ExitSuccess
          hrStdout okRes `shouldContain` "Done with auto-effort critic."
          reqs <- fixtureRequests fx
          case reqs of
            (modelsReq : _ : _ : _ : _ : cReq : _) -> do
              crMethod modelsReq `shouldBe` "GET"
              crMethod cReq `shouldBe` "POST"
              field ["reasoning_effort"] cReq `shouldBe` Nothing
              let criticMsgs = maybe [] arrayItems (field ["messages"] cReq)
                  userText = T.concat
                    [ c | msg <- criticMsgs, jsonAt ["role"] msg == Just (String "user"), Just (String c) <- [jsonAt ["content"] msg] ]
              T.length userText `shouldSatisfy` (<= 8192)
              userText `shouldSatisfy` T.isInfixOf "[earlier transcript omitted]"
              userText `shouldNotSatisfy` T.isInfixOf "EARLY-AUTO-4096-"
              userText `shouldSatisfy` T.isInfixOf "LATE-AUTO-KEEP-"
            _ -> expectationFailure ("Expected GET /v1/models + completions including critic, got " <> show (length reqs))

  it "rejects --critic-* flags under --slimline without sending any request" $
    withSandbox $ \ws ->
      withInferenceFixture [completion "unexpected"] $ \fx -> do
        result <- runWith ws []
          [ "--slimline"
          , "--print"
          , "--provider", "openai-compatible"
          , "--base-url", T.unpack (fixtureBaseUrl fx)
          , "--model", "primary-m"
          , "--critic-model", "foo"
          , "hello"
          ]
        hrExit result `shouldNotBe` ExitSuccess
        output result `shouldContain` "--critic-* flags require --extended."
        shouldHaveNoRequests fx

  it "never discloses query-string or fragment URL canaries in Critic configuration errors (CLI, env, settings, and JSON print mode)" $ do
    let queryCanary = "TEST_CANARY_QUERY_771"
        fragCanary = "TEST_CANARY_FRAG_882"
        queryUrl = "https://example.invalid/v1?api_key=" <> queryCanary
        fragUrl = "https://example.invalid/v1#token=" <> fragCanary
    forM_ [(queryUrl, queryCanary), (fragUrl, fragCanary)] $ \(badUrl, canary) -> do
      withSandbox $ \ws -> do
        resCli <- runWith ws [("OPENAI_API_KEY", "k-compat")]
          [ "--extended", "--print", "--output-format", "json"
          , "--provider", "openai-compatible", "--model", "primary-m"
          , "--critic-base-url", badUrl, "hello"
          ]
        hrExit resCli `shouldNotBe` ExitSuccess
        shouldNotLeak canary resCli
        case Aeson.decodeStrict (BC.pack (hrStdout resCli)) of
          Just v -> jsonAt ["error"] v `shouldSatisfy` \case
            Just (String err) -> "Invalid base URL" `T.isInfixOf` err
            _ -> False
          Nothing -> expectationFailure ("Expected JSON error output, got: " <> hrStdout resCli)

      withSandbox $ \ws -> do
        resEnv <- runWith ws [("OPENAI_API_KEY", "k-compat"), ("HACH_CRITIC_BASE_URL", badUrl)]
          [ "--extended", "--print", "--output-format", "json"
          , "--provider", "openai-compatible", "--model", "primary-m"
          , "hello"
          ]
        hrExit resEnv `shouldNotBe` ExitSuccess
        shouldNotLeak canary resEnv

      withSandbox $ \ws -> do
        writeWorkspaceFile ws ".hach/settings.json"
          ("{\"critic\":{\"base_url\":" <> TE.decodeUtf8 (LBC.toStrict (Aeson.encode (T.pack badUrl))) <> "}}")
        resSettings <- runWith ws [("OPENAI_API_KEY", "k-compat")]
          [ "--extended", "--print", "--output-format", "json"
          , "--provider", "openai-compatible", "--model", "primary-m"
          , "hello"
          ]
        hrExit resSettings `shouldNotBe` ExitSuccess
        shouldNotLeak canary resSettings

  it "enforces exact pico-dollar --max-budget-usd 8192.000000000001 across primary and Critic with zero over-budget second Critic request" $
    withSandbox $ \ws -> do
      let primaryTurn = reply 200 $ Aeson.encode $ object
            [ "choices" .=
                [ object
                    [ "message" .= object
                        [ "role" .= ("assistant" :: Text)
                        , "content" .= Aeson.Null
                        , "tool_calls" .=
                            [ toolCall "c1" "critic" (object ["focus" .= ("first" :: Text)])
                            , toolCall "c2" "critic" (object ["focus" .= ("second" :: Text)])
                            ]
                        ]
                    , "finish_reason" .= ("tool_calls" :: Text)
                    ]
                ]
            , "usage" .= object
                [ "prompt_tokens" .= (10 :: Int)
                , "completion_tokens" .= (5 :: Int)
                , "total_tokens" .= (15 :: Int)
                , "total_cost" .= (4096 :: Int)
                ]
            ]
          criticTurn1 = reply 200
            "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"First exact critique.\"},\"finish_reason\":\"stop\"}],\"usage\":{\"prompt_tokens\":10,\"completion_tokens\":5,\"total_tokens\":15,\"total_cost\":4096.000000000001}}"
      withInferenceFixture [primaryTurn] $ \primaryFx ->
        withInferenceFixture [reply 404 "no models", criticTurn1, completion "UNEXPECTED SECOND CRITIC"] $ \criticFx -> do
          res <- runWith ws [("OPENAI_API_KEY", "k-exact")]
            [ "--extended", "--print", "--output-format", "json"
            , "--provider", "openai-compatible"
            , "--base-url", T.unpack (fixtureBaseUrl primaryFx)
            , "--model", "primary-m"
            , "--critic-provider", "openai-compatible"
            , "--critic-base-url", T.unpack (fixtureBaseUrl criticFx)
            , "--critic-model", "critic-m"
            , "--max-budget-usd", "8192.000000000001"
            , "Run two critics"
            ]
          hrExit res `shouldNotBe` ExitSuccess
          case Aeson.decodeStrict (BC.pack (hrStdout res)) of
            Just v -> jsonAt ["error"] v `shouldBe` Just (String "max_budget")
            Nothing -> expectationFailure ("Expected max_budget JSON error, got: " <> hrStdout res)
          criticReqs <- fixtureRequests criticFx
          let criticPosts = filter ((== "POST") . crMethod) criticReqs
          length criticPosts `shouldBe` 1

  it "fails closed on HTTP 401 and 403 during optional Critic startup catalog discovery while tolerating 503" $ do
    forM_ [401, 403] $ \status ->
      withSandbox $ \ws ->
        withInferenceFixture [completion "unexpected primary"] $ \primaryFx ->
          withInferenceFixture [reply status "denied"] $ \criticFx -> do
            res <- runWith ws [("OPENAI_API_KEY", "k-auth")]
              [ "--extended", "--print", "--output-format", "json"
              , "--provider", "openai-compatible"
              , "--base-url", T.unpack (fixtureBaseUrl primaryFx)
              , "--model", "primary-m"
              , "--critic-provider", "openai-compatible"
              , "--critic-base-url", T.unpack (fixtureBaseUrl criticFx)
              , "--critic-model", "critic-m"
              , "hello"
              ]
            hrExit res `shouldNotBe` ExitSuccess
            output res `shouldContain` "rejected the model catalog credentials"
            shouldHaveNoRequests primaryFx

    withSandbox $ \ws ->
      withInferenceFixture [completion "Primary succeeded despite 503 catalog"] $ \primaryFx ->
        withInferenceFixture [reply 503 "catalog offline"] $ \criticFx -> do
          res <- runWith ws [("OPENAI_API_KEY", "k-offline")]
            [ "--extended", "--print"
            , "--provider", "openai-compatible"
            , "--base-url", T.unpack (fixtureBaseUrl primaryFx)
            , "--model", "primary-m"
            , "--critic-provider", "openai-compatible"
            , "--critic-base-url", T.unpack (fixtureBaseUrl criticFx)
            , "--critic-model", "critic-m"
            , "hello"
            ]
          hrExit res `shouldBe` ExitSuccess
          hrStdout res `shouldContain` "Primary succeeded despite 503 catalog"
