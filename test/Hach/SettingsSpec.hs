{-# LANGUAGE OverloadedStrings #-}

module Hach.SettingsSpec (spec) where

import Hach.Settings
import Hach.Types
import Control.Exception (finally)
import Control.Monad (forM_)
import Data.Aeson (decode, encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory
  ( canonicalizePath
  , createDirectory
  , createDirectoryIfMissing
  , createDirectoryLink
  , createFileLink
  , getTemporaryDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>), takeDirectory)
import System.IO (hClose, openTempFile)
import System.Posix.Files (fileGroup, fileOwner, getFileStatus, setOwnerAndGroup)
import System.Posix.User (getEffectiveUserID)
import Test.Hspec

spec :: Spec
spec = describe "Hach.Settings" $ do
  describe "JSON deserialization" $ do
    it "parses complete settings object" $ do
      let raw = "{\n\
        \  \"model\": \"~anthropic/claude-opus-latest\",\n\
        \  \"fallback_model\": \"~anthropic/claude-sonnet-latest\",\n\
        \  \"effort_level\": \"high\",\n\
        \  \"max_budget_usd\": 10.5,\n\
        \  \"permission_mode\": \"acceptEdits\",\n\
        \  \"theme\": \"nord\",\n\
        \  \"env_allowlist\": [\"PATH\", \"HOME\"],\n\
        \  \"working_directories\": [\"/tmp\", \"/var\"],\n\
        \  \"output_style\": \"concise\"\n\
        \}"
      case decode (BSL.fromStrict raw) of
        Nothing -> expectationFailure "Failed to parse Settings JSON"
        Just s -> do
          setModel s `shouldBe` Just "~anthropic/claude-opus-latest"
          setFallbackModel s `shouldBe` Just "~anthropic/claude-sonnet-latest"
          setEffortLevel s `shouldBe` Just "high"
          setMaxBudgetUsd s `shouldBe` Just 10.5
          setPermissionMode s `shouldBe` Just ModeAcceptEdits
          setTheme s `shouldBe` Just "nord"
          setEnvAllowlist s `shouldBe` ["PATH", "HOME"]
          setWorkingDirs s `shouldBe` ["/tmp", "/var"]
          setOutputStyle s `shouldBe` Just StyleConcise

  describe "Layered merging" $ do
    it "overrides earlier layers with later layers" $ do
      let userSettings = defaultSettings
            { setModel = Just "user-model"
            , setTheme = Just "dark"
            , setWorkingDirs = ["/user/dir"]
            }
          projectSettings = defaultSettings
            { setModel = Just "project-model"
            , setPermissionMode = Just ModeAcceptEdits
            }
          localSettings = defaultSettings
            { setModel = Just "local-model"
            }
          merged = mergeSettings (mergeSettings userSettings projectSettings) localSettings
      setModel merged `shouldBe` Just "local-model"
      setTheme merged `shouldBe` Just "dark"
      setPermissionMode merged `shouldBe` Just ModeAcceptEdits

    it "unions keybindings preferring later layer" $ do
      let base = defaultSettings { setKeybindings = Map.fromList [("ctrl-c", "cancel"), ("ctrl-r", "search")] }
          over = defaultSettings { setKeybindings = Map.fromList [("ctrl-r", "redo")] }
          res  = mergeSettings base over
      Map.lookup "ctrl-c" (setKeybindings res) `shouldBe` Just "cancel"
      Map.lookup "ctrl-r" (setKeybindings res) `shouldBe` Just "redo"

  describe "Loading files that fail to decode (Issue #165)" $ do
    it "reports the file and the reason instead of discarding it" $
      withTemporaryDirectory $ \dir -> do
        let path = dir </> "settings.json"
        writeFile path "{\"max_budget_usd\": 0,}"
        res <- loadSettingsFromFile path
        case res of
          Right s -> expectationFailure ("expected a failure, got " <> show s)
          Left err -> do
            seFile err `shouldBe` path
            seMessage err `shouldNotBe` ""
            renderSettingsError err `shouldContain` path

    it "treats a missing file as absent, not as a failure" $
      withTemporaryDirectory $ \dir ->
        loadSettingsFromFile (dir </> "settings.json") `shouldReturn` Right Nothing

    it "fails the layered load rather than dropping the layer's rules" $
      withTemporaryWorkspace $ \workspace -> do
        let path = workspace </> ".claude" </> "settings.json"
        createDirectoryIfMissing True (workspace </> ".claude")
        writeFile path "{\"permission_rules\": 7}"
        res <- loadLayeredSettings workspace
        case res of
          Right s -> expectationFailure ("expected a failure, got " <> show s)
          Left err -> seFile err `shouldBe` path

    it "does not fall through to the .agents copy when .claude fails to decode" $
      withTemporaryWorkspace $ \workspace -> do
        createDirectoryIfMissing True (workspace </> ".claude")
        createDirectoryIfMissing True (workspace </> ".agents")
        writeFile (workspace </> ".claude" </> "settings.json") "{\"max_budget_usd\": 0,}"
        writeFile (workspace </> ".agents" </> "settings.json") "{\"max_budget_usd\": 0}"
        res <- loadLayeredSettings workspace
        either seFile (const "") res `shouldBe` (workspace </> ".claude" </> "settings.json")

    it "still merges layers that all decode" $
      withTemporaryWorkspace $ \workspace -> do
        createDirectoryIfMissing True (workspace </> ".claude")
        writeFile (workspace </> ".claude" </> "settings.json") "{\"model\": \"project-model\", \"theme\": \"nord\"}"
        writeFile (workspace </> ".claude" </> "settings.local.json") "{\"model\": \"local-model\"}"
        res <- loadLayeredSettings workspace
        fmap setModel res `shouldBe` Right (Just "local-model")
        fmap setTheme res `shouldBe` Right (Just "nord")

  describe "Hooks block (Issue #166)" $ do
    let bashHook = HookHandler (HookCommand "true") (Just "Bash") False
        expected = Map.fromList [(HookPreToolUse, [bashHook])]

    it "loads the object form keyed by event name" $
      withTemporaryDirectory $ \dir -> do
        let path = dir </> "settings.json"
        writeFile path "{\"hooks\": {\"pre_tool_use\": [{\"matcher\": \"Bash\", \"handler\": {\"type\": \"command\", \"command\": \"true\"}}]}}"
        res <- loadSettingsFromFile path
        fmap (fmap setHooks) res `shouldBe` Right (Just expected)

    it "keeps native hooks and deny rules beside Claude user hooks (#208)" $
      withTemporaryWorkspace $ \workspace -> do
        let dir = takeDirectory workspace </> "isolated-config" </> ".claude"
        createDirectoryIfMissing True dir
        writeFile (dir </> "settings.json") "{\"hooks\":{\"PreToolUse\":[{\"matcher\":\"Bash\",\"hooks\":[{\"type\":\"command\",\"command\":\"exit 2\"}]}],\"Stop\":[],\"pre_tool_use\":[{\"matcher\":\"Bash\",\"handler\":{\"type\":\"command\",\"command\":\"true\"}}]},\"permission_rules\":[{\"action\":\"deny\",\"tool\":\"write_file\"}]}"
        res <- loadLayeredSettings workspace
        fmap setHooks res `shouldBe` Right expected
        fmap setPermissionRules res `shouldBe` Right [PermissionRule RuleDeny (Just "write_file") Nothing]
        loadLayeredSettings (takeDirectory dir) `shouldReturn` res

    forM_ [("bad native rule", "\"permission_rules\":7", "permission_rules"),
           ("unknown event", "\"hooks\":{\"PreToolUs\":[]}", "Unknown hook event"),
           ("native handler in Claude event", "\"hooks\":{\"Stop\":[{\"handler\":{}}]}", "Unknown hook event")] $ \(label, field, err) ->
      it ("rejects " <> label <> " in user settings") $ withTemporaryWorkspace $ \workspace -> do
        let path = takeDirectory workspace </> "isolated-config" </> ".claude" </> "settings.json"
        writeConfig path ("{" <> field <> "}")
        res <- loadLayeredSettings workspace
        either seMessage (const "") res `shouldContain` err

    forM_ [".agents/settings.json", ".claude/settings.json", ".claude/settings.local.json"] $ \file ->
      it ("still rejects Claude groups in project " <> file) $ withTemporaryWorkspace $ \workspace -> do
        writeConfig (workspace </> file) "{\"hooks\":{\"Notification\":[]}}"
        res <- loadLayeredSettings workspace
        either seMessage (const "") res `shouldContain` "Unknown hook event: Notification"

    it "still loads the older array-of-pairs form" $
      withTemporaryDirectory $ \dir -> do
        let path = dir </> "settings.json"
        writeFile path "{\"hooks\": [[\"pre_tool_use\", [{\"matcher\": \"Bash\", \"handler\": {\"type\": \"command\", \"command\": \"true\"}}]]]}"
        res <- loadSettingsFromFile path
        fmap (fmap setHooks) res `shouldBe` Right (Just expected)

    it "names an unknown event instead of failing as a generic map error" $
      withTemporaryDirectory $ \dir -> do
        let path = dir </> "settings.json"
        writeFile path "{\"hooks\": {\"pre_tool_us\": []}}"
        res <- loadSettingsFromFile path
        either seMessage (const "") res `shouldContain` "Unknown hook event: pre_tool_us"

    -- Issue #203: an mcp handler used to load and then allow every event.
    it "rejects mcp hook handlers as unsupported" $
      withTemporaryDirectory $ \dir -> do
        let path = dir </> "settings.json"
        writeFile path "{\"hooks\": [[\"pre_tool_use\", [{\"handler\": {\"type\": \"mcp\", \"server\": \"policy\", \"tool\": \"check\"}}]]]}"
        res <- loadSettingsFromFile path
        either seMessage (const "") res `shouldContain` "mcp hook handlers are not supported yet"

    it "encodes hooks as an object and round-trips" $ do
      let s = defaultSettings { setHooks = expected }
          encoded = encode s
      BSL.toStrict encoded `shouldSatisfy` BS.isInfixOf "\"hooks\":{\"pre_tool_use\":"
      fmap setHooks (decode encoded) `shouldBe` Just expected

  describe "/goal availability" $ do
    it "allows an undecided checkout with only ordinary instructions and session data" $
      withGoalWorkspace $ \workspace check -> do
        writeConfig (workspace </> "AGENTS.md") "Project instructions"
        createDirectoryIfMissing True (workspace </> ".agents" </> "sessions")
        check workspace `shouldReturn` Nothing

    it "explains how to approve a reviewed directory without a Hach checkout" $
      withGoalWorkspace $ \workspace check -> do
        createDirectoryIfMissing True (workspace </> ".agents" </> "skills")
        message <- check workspace
        forM_ ["Review this directory", "hach goal trust", "usual launch command"] $ \hint ->
          message `shouldSatisfy` maybe False (T.isInfixOf hint)

    it "requires approval for project resources, even when the project declares itself trusted" $
      withGoalWorkspace $ \workspace check -> do
        writeConfig (workspace </> ".agents" </> "settings.local.json")
          "{\"HACH_GOAL_TRUST\": true, \"trusted\": true, \"disableAllHooks\": true}"
        writeConfig (workspace </> ".env") ("HACH_GOAL_TRUST=" <> trustValue [(workspace, True)])
        expectGate "trusted workspaces" (check workspace)
        withEnv "HACH_GOAL_TRUST" (Just (trustValue [(workspace, True)])) $
          expectGate "hooks are restricted" (check workspace)

    forM_ [".claude" </> "hooks", ".agents" </> "rules", ".pi" </> "extensions", ".mcp.json", "CLAUDE.local.md"] $ \marker ->
      it ("requires approval for " <> marker <> " at the checkout root") $
        withGoalWorkspace $ \workspace check -> do
          writeConfig (workspace </> marker) ""
          let subdir = workspace </> "subdir"
          createDirectory subdir
          expectGate "trusted workspaces" (check subdir)

    it "stops the Claude-shaped config scan at the Git root but checks ancestor .agents skills" $
      withGoalWorkspace $ \workspace check -> do
        let nested = workspace </> "nested-checkout"
        createDirectoryIfMissing True (nested </> ".git")
        writeConfig (workspace </> ".mcp.json") "{}"
        check nested `shouldReturn` Nothing
        createDirectoryIfMissing True (workspace </> ".agents" </> "skills")
        expectGate "trusted workspaces" (check nested)

    it "finds the nearest explicit approval or denial by canonical directory" $
      withGoalWorkspace $ \workspace check -> do
        let child = workspace </> "child"
            denied = workspace </> "denied"
        createDirectory child
        createDirectory denied
        writeConfig (child </> ".claude" </> "settings.json") "{}"
        let alias = takeDirectory workspace </> "alias"
        createDirectoryLink child alias
        withEnv "HACH_GOAL_TRUST" (Just (trustValue [(workspace, True), (denied, False)])) $ do
          check alias `shouldReturn` Nothing
          expectGate "trusted workspaces" (check denied)

    it "does not inherit an approval through a symlink out of the approved directory" $
      withGoalWorkspace $ \workspace check -> do
        let other = takeDirectory workspace </> "other"
            link = workspace </> "link"
        writeConfig (other </> ".claude" </> "settings.json") "{}"
        createDirectoryLink other link
        withEnv "HACH_GOAL_TRUST" (Just (trustValue [(workspace, True)])) $
          expectGate "trusted workspaces" (check link)

    it "fails closed when operator approval is malformed" $
      withGoalWorkspace $ \workspace check ->
        withEnv "HACH_GOAL_TRUST" (Just "{\"/work\": \"true\"}") $
          expectGate "HACH_GOAL_TRUST must be a JSON object" (check workspace)

    it "honors the user hook restriction before trust and cannot be reset by project or local settings" $
      withGoalWorkspace $ \workspace check -> do
        let user = takeDirectory workspace </> "isolated-config"
        writeConfig (user </> ".agents" </> "settings.json") "{\"disableAllHooks\": true}"
        writeConfig (workspace </> ".claude" </> "settings.json") "{\"disableAllHooks\": false}"
        writeConfig (workspace </> ".claude" </> "settings.local.json") "{\"disableAllHooks\": false}"
        expectGate "hooks are restricted" (check workspace)
        withEnv "HACH_GOAL_TRUST" (Just (trustValue [(workspace, True)])) $
          expectGate "hooks are restricted" (check workspace)

    it "also honors the direct CLAUDE_CONFIG_DIR settings file for /goal" $
      withGoalWorkspace $ \workspace check -> do
        let user = takeDirectory workspace </> "isolated-config"
        writeConfig (user </> "settings.json") "{\"disableAllHooks\": true}"
        expectGate "hooks are restricted" (check workspace)

    it "honors checkout-root local restrictions from an approved subdirectory" $
      withGoalWorkspace $ \workspace check -> do
        let subdir = workspace </> "subdir"
        createDirectory subdir
        writeConfig (workspace </> ".claude" </> "settings.local.json") "{\"disableAllHooks\": true}"
        writeConfig (subdir </> ".claude" </> "settings.local.json") "{\"disableAllHooks\": false}"
        withEnv "HACH_GOAL_TRUST" (Just (trustValue [(subdir, True)])) $
          expectGate "hooks are restricted" (check subdir)

    it "honors linked worktree local restrictions only via a reciprocal Git link" $
      withGoalWorkspace $ \workspace check -> do
        let linked = takeDirectory workspace </> "linked"
            dotGit = linked </> ".git"
            admin = workspace </> ".git" </> "worktrees" </> "linked"
        writeConfig dotGit ("gitdir: " <> admin <> "\n")
        writeConfig (workspace </> ".claude" </> "settings.local.json") "{\"disableAllHooks\": true}"
        check linked `shouldReturn` Nothing
        writeConfig (admin </> "gitdir") (dotGit <> "\n")
        withEnv "HACH_GOAL_TRUST" (Just (trustValue [(workspace, True)])) $
          expectGate "trusted workspaces" (check linked)
        withEnv "HACH_GOAL_TRUST" (Just (trustValue [(linked, True)])) $
          expectGate "hooks are restricted" (check linked)
        removeFile (workspace </> ".claude" </> "settings.local.json")
        let subdir = linked </> "subdir"
        createDirectory subdir
        writeConfig (linked </> ".agents" </> "settings.local.json") "{\"disableAllHooks\": true}"
        withEnv "HACH_GOAL_TRUST" (Just (trustValue [(subdir, True)])) $
          expectGate "hooks are restricted" (check subdir)

    it "does not load a checkout-local settings file owned by another user" $
      withGoalWorkspace $ \workspace check -> do
        let subdir = workspace </> "subdir"
            file = workspace </> ".agents" </> "settings.local.json"
        createDirectory subdir
        createDirectory (takeDirectory file)
        uid <- getEffectiveUserID
        if uid == 0
          then do
            writeFile file "{\"disableAllHooks\": true}"
            group <- fileGroup <$> getFileStatus file
            setOwnerAndGroup file 65534 group
          else do
            nullOwner <- fileOwner <$> getFileStatus "/dev/null"
            if uid == nullOwner
              then pendingWith "No differently owned target available on this host"
              else createFileLink "/dev/null" file
        withEnv "HACH_GOAL_TRUST" (Just (trustValue [(subdir, True)])) $
          check subdir `shouldReturn` Nothing

    it "does not load an owned local settings file from another user's settings directory" $
      withGoalWorkspace $ \workspace check -> do
        uid <- getEffectiveUserID
        if uid /= 0
          then pendingWith "Creating a differently owned directory requires root"
          else do
            let subdir = workspace </> "subdir"
                config = workspace </> ".agents"
            createDirectory subdir
            writeConfig (config </> "settings.local.json") "{\"disableAllHooks\": true}"
            group <- fileGroup <$> getFileStatus config
            setOwnerAndGroup config 65534 group
            withEnv "HACH_GOAL_TRUST" (Just (trustValue [(subdir, True)])) $
              check subdir `shouldReturn` Nothing

    it "uses .claude before .agents independently in each layer" $
      withGoalWorkspace $ \workspace check -> do
        writeConfig (workspace </> ".claude" </> "settings.json") "{}"
        writeConfig (workspace </> ".agents" </> "settings.json") "{\"disableAllHooks\": true}"
        withEnv "HACH_GOAL_TRUST" (Just (trustValue [(workspace, True)])) $ do
          check workspace `shouldReturn` Nothing
          writeConfig (workspace </> ".agents" </> "settings.local.json") "{\"disableAllHooks\": true}"
          expectGate "hooks are restricted" (check workspace)

    it "ignores allowManagedHooksOnly in ordinary settings" $
      withGoalWorkspace $ \workspace check -> do
        let user = takeDirectory workspace </> "isolated-config"
        writeConfig (user </> ".claude" </> "settings.json") "{\"allowManagedHooksOnly\": true}"
        writeConfig (workspace </> ".claude" </> "settings.json") "{\"allowManagedHooksOnly\": true}"
        withEnv "HACH_GOAL_TRUST" (Just (trustValue [(workspace, True)])) $
          check workspace `shouldReturn` Nothing

    forM_ ["disableAllHooks", "allowManagedHooksOnly"] $ \key ->
      it ("gives managed " <> key <> " priority over trust and ordinary settings") $
        withGoalWorkspace $ \workspace check -> do
          writeConfig (workspace </> ".claude" </> "settings.json") ("{\"" <> key <> "\": false}")
          writeConfig (managedFile workspace) ("{\"" <> key <> "\": true}")
          expectGate "hooks are restricted" (check workspace)
          withEnv "HACH_GOAL_TRUST" (Just (trustValue [(workspace, True)])) $
            expectGate "hooks are restricted" (check workspace)

    it "merges visible managed JSON drop-ins in filename order after the base file" $
      withGoalWorkspace $ \workspace check -> do
        let dropIn = takeDirectory (managedFile workspace) </> "managed-settings.d"
        writeConfig (managedFile workspace) "{\"allowManagedHooksOnly\": true}"
        writeConfig (dropIn </> "10-disable.json") "{\"disableAllHooks\": true}"
        writeConfig (dropIn </> "20-enable.json") "{\"disableAllHooks\": false}"
        expectGate "hooks are restricted" (check workspace)
        writeConfig (dropIn </> "30-unrestrict.json") "{\"allowManagedHooksOnly\": false}"
        writeConfig (dropIn </> ".99-hidden.json") "{\"disableAllHooks\": true}"
        writeConfig (dropIn </> "99-not-json.txt") "{\"disableAllHooks\": true}"
        check workspace `shouldReturn` Nothing

    it "orders alphabetic managed drop-ins without putting uppercase before lowercase filenames" $
      withGoalWorkspace $ \workspace check -> do
        let dropIn = takeDirectory (managedFile workspace) </> "managed-settings.d"
        writeConfig (dropIn </> "a.json") "{\"disableAllHooks\": false}"
        writeConfig (dropIn </> "B.json") "{\"disableAllHooks\": true}"
        expectGate "hooks are restricted" (check workspace)

    it "fails closed on an invalid managed policy rather than falling through" $
      withGoalWorkspace $ \workspace check -> do
        writeConfig (managedFile workspace) "{\"disableAllHooks\":\"true\"}"
        expectGate "could not verify settings" (check workspace)

    it "fails closed on selected invalid settings instead of falling back to .agents" $
      withGoalWorkspace $ \workspace check -> do
        writeConfig (workspace </> ".claude" </> "settings.json") "{"
        writeConfig (workspace </> ".agents" </> "settings.json") "{}"
        withEnv "HACH_GOAL_TRUST" (Just (trustValue [(workspace, True)])) $
          expectGate "could not verify settings" (check workspace)

expectGate :: T.Text -> IO (Maybe T.Text) -> Expectation
expectGate fragment action = action >>= (`shouldSatisfy` maybe False (T.isInfixOf fragment))

writeConfig :: FilePath -> String -> IO ()
writeConfig path contents = do
  createDirectoryIfMissing True (takeDirectory path)
  writeFile path contents

managedFile :: FilePath -> FilePath
managedFile workspace = takeDirectory workspace </> "policy" </> "managed-settings.json"

withGoalWorkspace :: (FilePath -> (FilePath -> IO (Maybe T.Text)) -> IO a) -> IO a
withGoalWorkspace action = withTemporaryWorkspace $ \workspace ->
  withEnv "HACH_GOAL_TRUST" Nothing $ do
    canonical <- canonicalizePath workspace
    createDirectory (canonical </> ".git")
    withEnv "HOME" (Just (takeDirectory canonical)) $
      action canonical (goalUnavailableWithManagedFile (managedFile canonical))

trustValue :: [(FilePath, Bool)] -> String
trustValue = T.unpack . TE.decodeUtf8 . BSL.toStrict . encode . Map.fromList

-- | A fresh empty directory, removed afterwards.
withTemporaryDirectory :: (FilePath -> IO a) -> IO a
withTemporaryDirectory action = do
  temporaryDirectory <- getTemporaryDirectory
  (dir, handle) <- openTempFile temporaryDirectory "hach-settings-test"
  hClose handle
  removeFile dir
  createDirectory dir
  action dir `finally` removeDirectoryRecursive dir

-- | A temporary workspace with the user settings layer pointed somewhere empty,
-- so the developer's own ~/.claude/settings.json cannot influence the result.
withTemporaryWorkspace :: (FilePath -> IO a) -> IO a
withTemporaryWorkspace action =
  withTemporaryDirectory $ \dir -> do
    let workspace = dir </> "workspace"
    createDirectory workspace
    withEnv "CLAUDE_CONFIG_DIR" (Just (dir </> "isolated-config")) (action workspace)

withEnv :: String -> Maybe String -> IO a -> IO a
withEnv name value action = do
  original <- lookupEnv name
  let set = maybe (unsetEnv name) (setEnv name)
  set value
  action `finally` set original
