{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE DeriveGeneric #-}

module Hach.Settings
  ( Settings(..)
  , SettingsError(..)
  , renderSettingsError
  , defaultSettings
  , mergeSettings
  , loadSettingsFromFile
  , loadLayeredSettings
  , goalUnavailable
  , goalUnavailableWithManagedFile
  ) where

import Hach.Types
import Hach.GoalTrust (hasSavedGoalTrust)
import Control.Applicative ((<|>))
import Control.Exception (SomeException, try, tryJust)
import Control.Monad (unless)
import Data.Bifunctor (first)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Key as Key
import Data.Aeson
  ( FromJSON(..), ToJSON(..), (.:?), (.!=), object, (.=), withObject
  )
import qualified Data.Aeson as Aeson
import Data.Aeson.Types (Parser, explicitParseFieldMaybe, parseEither)
import qualified Data.ByteString as BS
import Data.Char (isSpace, isUpper)
import Data.Foldable (asum)
import Data.List (sortOn)
import Data.Maybe (catMaybes, isJust)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Generics (Generic)
import System.Directory (canonicalizePath, doesDirectoryExist, doesFileExist, getHomeDirectory, listDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>), takeDirectory, takeExtension, takeFileName)
import System.Info (os)
import System.IO (hPutStrLn, stderr)
import System.IO.Error (isDoesNotExistError, tryIOError)
import System.Posix.Files (fileOwner, getFileStatus, getSymbolicLinkStatus, isRegularFile)
import System.Posix.User (getEffectiveUserID)

-- | Global, project, and local settings record.
data Settings = Settings
  { setModel            :: !(Maybe Text)
  , setFallbackModel    :: !(Maybe Text)
  , setEffortLevel      :: !(Maybe Text)
  , setMaxBudgetUsd     :: !(Maybe Double)
  , setPermissionMode   :: !(Maybe PermissionMode)
  , setPermissionRules  :: ![PermissionRule]
  , setHooks            :: !(Map HookEvent [HookHandler])
  , setTheme            :: !(Maybe Text)
  , setKeybindings      :: !(Map Text Text)
  , setStatusLine       :: !(Maybe Text)
  , setEnvAllowlist     :: ![Text]
  , setWorkingDirs      :: ![FilePath]
  , setOutputStyle      :: !(Maybe OutputStyle)
  , setAutoCompactLimit :: !(Maybe Int)
  , setLlmProvider      :: !(Maybe Text)
  , setLlmBaseUrl       :: !(Maybe Text)
  } deriving (Show, Eq, Generic)

-- | Sensible initial empty settings.
defaultSettings :: Settings
defaultSettings = Settings
  { setModel            = Nothing
  , setFallbackModel    = Nothing
  , setEffortLevel      = Nothing
  , setMaxBudgetUsd     = Nothing
  , setPermissionMode   = Nothing
  , setPermissionRules  = []
  , setHooks            = Map.empty
  , setTheme            = Nothing
  , setKeybindings      = Map.empty
  , setStatusLine       = Nothing
  , setEnvAllowlist     = []
  , setWorkingDirs      = []
  , setOutputStyle      = Nothing
  , setAutoCompactLimit = Nothing
  , setLlmProvider      = Nothing
  , setLlmBaseUrl       = Nothing
  }

instance ToJSON Settings where
  toJSON Settings{..} = object
    [ "model"               .= setModel
    , "fallback_model"      .= setFallbackModel
    , "effort_level"        .= setEffortLevel
    , "max_budget_usd"      .= setMaxBudgetUsd
    , "permission_mode"     .= setPermissionMode
    , "permission_rules"    .= setPermissionRules
    , "hooks"               .= setHooks
    , "theme"               .= setTheme
    , "keybindings"         .= setKeybindings
    , "status_line"         .= setStatusLine
    , "env_allowlist"       .= setEnvAllowlist
    , "working_directories" .= setWorkingDirs
    , "output_style"        .= setOutputStyle
    , "auto_compact_limit"  .= setAutoCompactLimit
    , "llm_provider"        .= setLlmProvider
    , "llm_base_url"        .= setLlmBaseUrl
    ]

instance FromJSON Settings where
  parseJSON = withObject "Settings" $ \o ->
    Settings
      <$> o .:? "model"
      <*> o .:? "fallback_model"
      <*> o .:? "effort_level"
      <*> o .:? "max_budget_usd"
      <*> o .:? "permission_mode"
      <*> o .:? "permission_rules" .!= []
      <*> (explicitParseFieldMaybe parseHooks o "hooks" .!= Map.empty)
      <*> o .:? "theme"
      <*> o .:? "keybindings"      .!= Map.empty
      <*> o .:? "status_line"
      <*> o .:? "env_allowlist"    .!= []
      <*> o .:? "working_directories" .!= []
      <*> o .:? "output_style"
      <*> o .:? "auto_compact_limit"
      <*> o .:? "llm_provider"
      <*> o .:? "llm_base_url"

-- | Parse the @hooks@ block. The object form keyed by event name is canonical;
-- the array-of-pairs form is still accepted because it was once the only form
-- hach could read (#166).
parseHooks :: Aeson.Value -> Parser (Map HookEvent [HookHandler])
parseHooks v@(Aeson.Array _) = Map.fromList <$> parseJSON v
parseHooks v                 = parseJSON v

-- | Merge two settings layers. The second (later) layer takes precedence over the first.
mergeSettings :: Settings -> Settings -> Settings
mergeSettings earlier later = Settings
  { setModel            = setModel later <|> setModel earlier
  , setFallbackModel    = setFallbackModel later <|> setFallbackModel earlier
  , setEffortLevel      = setEffortLevel later <|> setEffortLevel earlier
  , setMaxBudgetUsd     = setMaxBudgetUsd later <|> setMaxBudgetUsd earlier
  , setPermissionMode   = setPermissionMode later <|> setPermissionMode earlier
  , setPermissionRules  = setPermissionRules later ++ setPermissionRules earlier
  , setHooks            = Map.unionWith (++) (setHooks later) (setHooks earlier)
  , setTheme            = setTheme later <|> setTheme earlier
  , setKeybindings      = Map.union (setKeybindings later) (setKeybindings earlier)
  , setStatusLine       = setStatusLine later <|> setStatusLine earlier
  , setEnvAllowlist     = ordNub (setEnvAllowlist later ++ setEnvAllowlist earlier)
  , setWorkingDirs      = ordNub (setWorkingDirs later ++ setWorkingDirs earlier)
  , setOutputStyle      = setOutputStyle later <|> setOutputStyle earlier
  , setAutoCompactLimit = setAutoCompactLimit later <|> setAutoCompactLimit earlier
  , setLlmProvider      = setLlmProvider later <|> setLlmProvider earlier
  , setLlmBaseUrl       = setLlmBaseUrl later <|> setLlmBaseUrl earlier
  }

-- | Order-preserving unique: first occurrence wins, O(n log n).
ordNub :: Ord a => [a] -> [a]
ordNub = go Set.empty
  where
    go _ [] = []
    go seen (x:xs)
      | x `Set.member` seen = go seen xs
      | otherwise           = x : go (Set.insert x seen) xs

-- | A settings file that exists on disk but could not be turned into 'Settings'.
data SettingsError = SettingsError
  { seFile    :: !FilePath
  , seMessage :: !String
  } deriving (Show, Eq)

-- | Render a settings failure for the user, naming the file and the reason.
renderSettingsError :: SettingsError -> String
renderSettingsError SettingsError{..} =
  "Settings file " <> seFile <> " could not be loaded: " <> seMessage

-- | Load settings from a specific JSON file. A missing file is 'Nothing'; a
-- file that is present but unreadable or undecodable is an error, never a
-- silent fallback to 'defaultSettings'.
loadSettingsFromFile :: FilePath -> IO (Either SettingsError (Maybe Settings))
loadSettingsFromFile = loadSettingsWith (\v -> (v, []))

loadSettingsWith :: (Aeson.Value -> (Aeson.Value, [Text])) -> FilePath -> IO (Either SettingsError (Maybe Settings))
loadSettingsWith prepare path = do
  exists <- doesFileExist path
  if not exists
    then pure (Right Nothing)
    else do
      res <- try (BS.readFile path) :: IO (Either SomeException BS.ByteString)
      case res of
        Left err -> pure (Left (failure (show err)))
        Right bytes -> case Aeson.eitherDecodeStrict bytes of
          Left err -> pure (Left (failure err))
          Right raw -> do
            let (value, skipped) = prepare raw
            unless (null skipped) $ hPutStrLn stderr $
              "Warning: Hach does not run Claude Code hooks (" <> T.unpack (T.intercalate ", " skipped)
              <> ") in " <> path <> ". Use native hooks and permission_rules for Hach policy."
            pure (Just <$> first failure (parseEither parseJSON value))
  where
    failure = SettingsError path

-- Claude's hook commands use a different input and decision protocol. Never
-- dispatch them as Hach commands, even when both events have the same meaning.
stripClaudeUserHooks :: Aeson.Value -> (Aeson.Value, [Text])
stripClaudeUserHooks (Aeson.Object settings)
  | Just (Aeson.Object hooks) <- KM.lookup "hooks" settings =
      let skipped = [key | key <- events, Just (Aeson.Array groups) <- [KM.lookup key hooks], all claudeGroup groups]
          native = foldr KM.delete hooks skipped
      in (Aeson.Object (KM.insert "hooks" (Aeson.Object native) settings), map Key.toText skipped)
  where
    -- Event keys from the SchemaStore claude-code-settings schema.
    events = [ "ConfigChange", "CwdChanged", "DirectoryAdded", "Elicitation", "ElicitationResult"
             , "FileChanged", "InstructionsLoaded", "MessageDisplay", "Notification", "PermissionDenied"
             , "PermissionRequest", "PostCompact", "PostToolBatch", "PostToolUse", "PostToolUseFailure"
             , "PreCompact", "PreToolUse", "SessionEnd", "SessionStart", "Setup", "Stop", "StopFailure"
             , "SubagentStart", "SubagentStop", "TaskCompleted", "TaskCreated", "TeammateIdle"
             , "UserPromptExpansion", "UserPromptSubmit", "WorktreeCreate", "WorktreeRemove" ]
    claudeGroup (Aeson.Object group) = not (KM.member "handler" group) && case KM.lookup "hooks" group of
      Just (Aeson.Array _) -> True
      _ -> False
    claudeGroup _ = False
stripClaudeUserHooks value = (value, [])

-- | Discover and load layered settings:
-- 1. User layer (~/.claude/settings.json or ~/.agents/settings.json)
-- 2. Project layer (<workspace>/.claude/settings.json or <workspace>/.agents/settings.json)
-- 3. Local layer (<workspace>/.claude/settings.local.json or <workspace>/.agents/settings.local.json)
-- A layer whose file fails to load aborts the whole load: running on with the
-- layer's permission rules quietly dropped is the one outcome we must avoid.
loadLayeredSettings :: FilePath -> IO (Either SettingsError Settings)
loadLayeredSettings workspace = do
  home <- getHomeDirectory
  userBase <- userSettingsBase home
  sameBase <- (==) <$> canonicalizePath userBase <*> canonicalizePath workspace
  let userCandidates = settingsCandidates userBase "settings.json"
      loadUser p | takeFileName (takeDirectory p) == ".claude" = loadSettingsWith stripClaudeUserHooks p
                 | otherwise = loadSettingsFromFile p
      projectLayers | sameBase = [settingsCandidates workspace "settings.local.json"]
                    | otherwise = projectSettingsCandidates workspace
  user <- loadFirst loadUser userCandidates
  project <- traverse (loadFirst loadSettingsFromFile) projectLayers
  pure (foldl mergeSettings defaultSettings <$> sequence (user : project))
  where
    loadFirst _ [] = pure (Right defaultSettings)
    loadFirst load (p : ps) = do
      res <- load p
      case res of
        Left err       -> pure (Left err)
        Right (Just s) -> pure (Right s)
        Right Nothing  -> loadFirst load ps

userSettingsBase :: FilePath -> IO FilePath
userSettingsBase home = maybe home id <$> lookupEnv "CLAUDE_CONFIG_DIR"

settingsCandidates :: FilePath -> FilePath -> [FilePath]
settingsCandidates base name = [base </> dir </> name | dir <- [".claude", ".agents"]]

projectSettingsCandidates :: FilePath -> [[FilePath]]
projectSettingsCandidates workspace =
  map (settingsCandidates workspace) ["settings.json", "settings.local.json"]

goalUnavailable :: FilePath -> IO (Maybe Text)
goalUnavailable = goalUnavailableWithManagedFile managedSettingsPath

-- | The same gate with an explicit managed policy file for trusted callers.
-- The CLI uses only the platform path; there is no environment or project override.
goalUnavailableWithManagedFile :: FilePath -> FilePath -> IO (Maybe Text)
goalUnavailableWithManagedFile managedFile workspace = do
  result <- tryIOError $ do
    managed <- readManagedHookPolicy managedFile
    if hooksRestricted managed
      then pure (Just hooksGate)
      else do
        home <- getHomeDirectory
        userDisabled <- userDisablesGoalHooks home
        if userDisabled
          then pure (Just hooksGate)
          else do
            canonical <- canonicalizePath workspace
            isDirectory <- doesDirectoryExist canonical
            unless isDirectory $
              ioError (userError ("Workspace is not a directory: " <> show workspace))
            canonicalHome <- canonicalizePath home
            extraLocal <- checkoutLocalSettings canonical canonicalHome
            trusted <- isGoalWorkspaceTrusted canonical canonicalHome extraLocal
            if not trusted
              then pure (Just trustGate)
              else do
                disabled <- orM (map layerDisablesHooks (projectSettingsCandidates canonical ++ map pure extraLocal))
                pure (if disabled then Just hooksGate else Nothing)
  pure $ either (Just . ("/goal could not verify settings or workspace trust: " <>) . T.pack . show) id result
  where
    hooksGate = "/goal can't run while hooks are restricted (disableAllHooks or allowManagedHooksOnly is set in settings or by policy)."
    trustGate = "/goal is only available in trusted workspaces. Review this directory first. "
      <> "From a trusted shell in this directory, run `hach goal trust`, then restart using your usual launch command. "
      <> "Launcher decisions in HACH_GOAL_TRUST take precedence."

userDisablesGoalHooks :: FilePath -> IO Bool
userDisablesGoalHooks home = do
  userBase <- userSettingsBase home
  custom <- lookupEnv "CLAUDE_CONFIG_DIR"
  let claudeCompat = [expandHome dir </> "settings.json" | dir <- maybe [] pure custom, not (all isSpace dir)]
      expandHome ('~' : '/' : rest) = home </> rest
      expandHome "~"               = home
      expandHome dir               = dir
  orM [layerDisablesHooks (settingsCandidates userBase "settings.json"), layerDisablesHooks claudeCompat]

checkoutLocalSettings :: FilePath -> FilePath -> IO [FilePath]
checkoutLocalSettings workspace home = do
  checkout <- findPath (pathExists . (</> ".git")) (takeWhile (/= home) (ancestorDirectories workspace))
  case checkout of
    Nothing -> pure []
    Just root -> do
      mainCheckout <- linkedMainCheckout root
      uid <- getEffectiveUserID
      let roots = filter (`notElem` [home, workspace]) (ordNub (root : maybe [] pure mainCheckout))
          owned path = maybe False ((== uid) . fileOwner) <$> ifPresent (getFileStatus path)
          findOwnedLocal dir = do
            selected <- findPath pathExists (settingsCandidates dir "settings.local.json")
            case selected of
              Nothing -> pure Nothing
              Just file -> do
                owners <- traverse owned [dir, dir </> ".git", takeDirectory file, file]
                pure (if and owners then Just file else Nothing)
      catMaybes <$> traverse findOwnedLocal roots

findPath :: (FilePath -> IO Bool) -> [FilePath] -> IO (Maybe FilePath)
findPath _ [] = pure Nothing
findPath matches (path : rest) = do
  found <- matches path
  if found then pure (Just path) else findPath matches rest

linkedMainCheckout :: FilePath -> IO (Maybe FilePath)
linkedMainCheckout root = do
  let dotGit = root </> ".git"
  pointer <- readPointer dotGit
  case pointer >>= T.stripPrefix "gitdir:" of
    Just raw | not (T.null (T.strip raw)) -> do
      admin <- canonicalizePath (root </> T.unpack (T.strip raw))
      let worktrees = takeDirectory admin
          mainGit = takeDirectory worktrees
      if takeFileName worktrees == "worktrees" && takeFileName mainGit == ".git"
        then do
          backlink <- readPointer (admin </> "gitdir")
          case backlink of
            Just target | not (T.null (T.strip target)) -> do
              back <- canonicalizePath (admin </> T.unpack (T.strip target))
              own <- canonicalizePath dotGit
              pure (if back == own then Just (takeDirectory mainGit) else Nothing)
            _ -> pure Nothing
        else pure Nothing
    _ -> pure Nothing
  where
    readPointer path = do
      status <- ifPresent (getSymbolicLinkStatus path)
      case status of
        Just s | isRegularFile s -> do
          bytes <- BS.readFile path
          pure (either (const Nothing) (Just . T.takeWhile (/= '\n')) (TE.decodeUtf8' bytes))
        _ -> pure Nothing

managedSettingsPath :: FilePath
managedSettingsPath = case os of
  "darwin" -> "/Library/Application Support/ClaudeCode/managed-settings.json"
  _        -> "/etc/claude-code/managed-settings.json"

data ManagedHookPolicy = ManagedHookPolicy (Maybe Bool) (Maybe Bool)

hooksRestricted :: ManagedHookPolicy -> Bool
hooksRestricted (ManagedHookPolicy disabled managedOnly) =
  disabled == Just True || managedOnly == Just True

readManagedHookPolicy :: FilePath -> IO ManagedHookPolicy
readManagedHookPolicy base = do
  let dropInDir = takeDirectory base </> "managed-settings.d"
      isDropIn ('.' : _) = False
      isDropIn name = takeExtension name == ".json"
  entries <- maybe [] id <$> ifPresent (listDirectory dropInDir)
  policies <- traverse (readPolicyFile parsePolicy)
    (base : map (dropInDir </>) (sortOn dropInOrder (filter isDropIn entries)))
  pure (foldl merge (ManagedHookPolicy Nothing Nothing) policies)
  where
    dropInOrder name = (T.toCaseFold (T.pack name), map isUpper name, name)
    parsePolicy o = ManagedHookPolicy <$> o .:? "disableAllHooks" <*> o .:? "allowManagedHooksOnly"
    merge earlier Nothing = earlier
    merge (ManagedHookPolicy disabled managedOnly) (Just (ManagedHookPolicy laterDisabled laterManagedOnly)) =
      ManagedHookPolicy (laterDisabled <|> disabled) (laterManagedOnly <|> managedOnly)

layerDisablesHooks :: [FilePath] -> IO Bool
layerDisablesHooks [] = pure False
layerDisablesHooks (file : rest) = do
  policy <- readPolicyFile (\o -> o .:? "disableAllHooks" .!= False) file
  maybe (layerDisablesHooks rest) pure policy

readPolicyFile :: (Aeson.Object -> Parser a) -> FilePath -> IO (Maybe a)
readPolicyFile parser path = do
  entry <- ifPresent (getSymbolicLinkStatus path)
  traverse (const readEntry) entry
  where
    readEntry = do
      status <- getFileStatus path
      unless (isRegularFile status) (invalid "expected a regular file")
      bytes <- BS.readFile path
      either invalid pure (Aeson.eitherDecodeStrict bytes >>= parseEither (withObject "settings" parser))
    invalid :: String -> IO b
    invalid message = ioError (userError (show path <> ": " <> message))

ifPresent :: IO a -> IO (Maybe a)
ifPresent action = do
  result <- tryJust (\err -> if isDoesNotExistError err then Just () else Nothing) action
  pure (either (const Nothing) Just result)

isGoalWorkspaceTrusted :: FilePath -> FilePath -> [FilePath] -> IO Bool
isGoalWorkspaceTrusted workspace home extraLocal = do
  raw <- lookupEnv "HACH_GOAL_TRUST"
  decisions <- case raw of
    Nothing -> pure Map.empty
    Just value -> either (const invalidTrust) pure (Aeson.eitherDecodeStrict (TE.encodeUtf8 (T.pack value)))
  case asum (map (`Map.lookup` decisions) (ancestorDirectories workspace)) of
    Just decision -> pure decision
    Nothing -> do
      requiresTrust <- orM
        [ hasProjectConfig workspace
        , pure (not (null extraLocal))
        , orM [pathExists (dir </> ".agents" </> "skills") | dir <- takeWhile (/= home) ancestors]
        ]
      if requiresTrust then hasSavedGoalTrust workspace else pure True
  where
    ancestors = ancestorDirectories workspace
    invalidTrust = ioError (userError "HACH_GOAL_TRUST must be a JSON object mapping workspace paths to booleans")
    hasProjectConfig dir
      | dir == home = pure False
      | otherwise = do
          found <- orM (map (pathExists . (dir </>)) trustRequiringPaths)
          let parent = takeDirectory dir
          if found
            then pure True
            else do
              boundary <- pathExists (dir </> ".git")
              if boundary || parent == dir then pure False else hasProjectConfig parent

pathExists :: FilePath -> IO Bool
pathExists path = isJust <$> ifPresent (getSymbolicLinkStatus path)

ancestorDirectories :: FilePath -> [FilePath]
ancestorDirectories dir = dir : if parent == dir then [] else ancestorDirectories parent
  where parent = takeDirectory dir

trustRequiringPaths :: [FilePath]
trustRequiringPaths =
  [dir </> item | dir <- [".claude", ".agents"], item <- projectResources]
  ++ ["CLAUDE.local.md", ".mcp.json"]
  ++ map (".pi" </>) ["settings.json", "mcp.json", "agents", "extensions", "skills", "prompts", "themes", "SYSTEM.md", "APPEND_SYSTEM.md"]
  where
    projectResources = ["settings.json", "settings.local.json", "agents", "hooks", "output-styles", "rules", "skills", "commands", "CLAUDE.md"]

orM :: [IO Bool] -> IO Bool
orM [] = pure False
orM (check : rest) = do
  found <- check
  if found then pure True else orM rest
