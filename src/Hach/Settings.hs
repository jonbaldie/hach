{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE DeriveGeneric #-}

module Hach.Settings
  ( Settings(..)
  , CriticSettings(..)
  , emptyCriticSettings
  , mergeCriticSettings
  , SettingsError(..)
  , renderSettingsError
  , defaultSettings
  , finiteNonNegativeUsd
  , parseSessionEffortLevel
  , mergeSettings
  , loadSettingsFromFile
  , loadLayeredSettings
  , loadLayeredSettingsWithUser
  , loadUserSettings
  , TrustGate
  , Withheld
  , withholdUntrusted
  , warnWithheld
  , GoalAvailability(..)
  , goalAvailability
  , goalUnavailableReason
  , goalUnavailable
  , goalUnavailableWithManagedFile
  ) where

import Hach.Types
import Hach.GoalTrust (GoalWorkspace, canonicalGoalWorkspace, goalWorkspacePath, hasSavedGoalTrust)
import Hach.Inference
  ( InferenceInterface
  , NormalizedBaseUrl
  , interfaceName
  , normalizedBaseUrlRoot
  , parseInferenceInterface
  , parseNormalizedBaseUrl
  )
import Control.Applicative ((<|>))
import Control.Exception (tryJust)
import Control.Monad (unless, (>=>))
import Data.Bifunctor (first)
import Data.Aeson
  ( FromJSON(..), ToJSON(..), (.:?), (.!=), object, (.=), withObject
  )
import qualified Data.Aeson as Aeson
import Data.Aeson.Types (Parser, explicitParseFieldMaybe, parseEither)
import qualified Data.ByteString as BS
import Data.Char (isUpper)
import Data.Fixed (Pico)
import Data.Foldable (asum, traverse_)
import Data.List (sortOn)
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Generics (Generic)
import System.Directory (canonicalizePath, getHomeDirectory, listDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>), takeDirectory, takeExtension, takeFileName)
import System.Info (os)
import System.IO (stderr)
import qualified Data.Text.IO as TIO
import System.IO.Error (ioeGetErrorString, isDoesNotExistError, tryIOError)
import System.Posix.Files (fileOwner, getFileStatus, getSymbolicLinkStatus, isRegularFile)
import System.Posix.User (getEffectiveUserID)

data CriticSettings = CriticSettings
  { csProvider    :: !(Maybe InferenceInterface)
  , csModel       :: !(Maybe Text)
  , csEffortLevel :: !(Maybe (Maybe EffortLevel))
  , csBaseUrl     :: !(Maybe NormalizedBaseUrl)
  } deriving (Show, Eq, Generic)

emptyCriticSettings :: CriticSettings
emptyCriticSettings = CriticSettings Nothing Nothing Nothing Nothing

mergeCriticSettings :: CriticSettings -> CriticSettings -> CriticSettings
mergeCriticSettings earlier later = CriticSettings
  { csProvider    = csProvider later <|> csProvider earlier
  , csModel       = csModel later <|> csModel earlier
  , csEffortLevel = csEffortLevel later <|> csEffortLevel earlier
  , csBaseUrl     = csBaseUrl later <|> csBaseUrl earlier
  }

instance ToJSON CriticSettings where
  toJSON CriticSettings{..} = object
    [ "provider"     .= fmap interfaceName csProvider
    , "model"        .= csModel
    , "effort_level" .= fmap (maybe ("auto" :: Text) effortLevelName) csEffortLevel
    , "base_url"     .= fmap normalizedBaseUrlRoot csBaseUrl
    ]

instance FromJSON CriticSettings where
  parseJSON = withObject "CriticSettings" $ \o ->
    CriticSettings
      <$> explicitParseFieldMaybe (parsedSettingsText parseInferenceInterface) o "provider"
      <*> explicitParseFieldMaybe (parsedSettingsText requireNonBlankModel) o "model"
      <*> explicitParseFieldMaybe (parsedSettingsText parseSessionEffortLevel) o "effort_level"
      <*> explicitParseFieldMaybe (parsedSettingsText parseNormalizedBaseUrl) o "base_url"
    where
      requireNonBlankModel raw
        | T.null (T.strip raw) = Left "critic.model must not be blank."
        | otherwise = Right (T.strip raw)

parsedSettingsText :: (Text -> Either String a) -> Aeson.Value -> Parser a
parsedSettingsText parse = parseJSON >=> either fail pure . parse

checkedSettingsText :: (Text -> Either String a) -> Aeson.Value -> Parser Text
checkedSettingsText check = parsedSettingsText (\raw -> raw <$ check raw)

-- | Global, project, and local settings record.
data Settings = Settings
  { setModel            :: !(Maybe Text)
  , setFallbackModel    :: !(Maybe Text)
  , setEffortLevel      :: !(Maybe Text)
  , setMaxBudgetUsd     :: !(Maybe Pico)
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
  , setUsageLog         :: !(Maybe FilePath)
  , setLlmProvider      :: !(Maybe Text)
  , setLlmBaseUrl       :: !(Maybe NormalizedBaseUrl)
  , setCritic           :: !CriticSettings
  } deriving (Show, Eq, Generic)

finiteNonNegativeUsd :: Pico -> Maybe Pico
finiteNonNegativeUsd = nonNegativeUsdPico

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
  , setUsageLog         = Nothing
  , setLlmProvider      = Nothing
  , setLlmBaseUrl       = Nothing
  , setCritic           = emptyCriticSettings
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
    , "usage_log"           .= setUsageLog
    , "llm_provider"        .= setLlmProvider
    , "llm_base_url"        .= fmap normalizedBaseUrlRoot setLlmBaseUrl
    , "critic"              .= setCritic
    ]

instance FromJSON Settings where
  parseJSON = withObject "Settings" $ \o ->
    Settings
      <$> o .:? "model"
      <*> explicitParseFieldMaybe (checkedSettingsText rejectFallbackModel) o "fallback_model"
      <*> explicitParseFieldMaybe (checkedSettingsText parseSessionEffortLevel) o "effort_level"
      <*> explicitParseFieldMaybe parseSettingsBudget o "max_budget_usd"
      <*> o .:? "permission_mode"
      <*> o .:? "permission_rules" .!= []
      <*> (explicitParseFieldMaybe parseHooks o "hooks" .!= Map.empty)
      <*> o .:? "theme"
      <*> o .:? "keybindings"      .!= Map.empty
      <*> o .:? "status_line"
      <*> explicitParseFieldMaybe parseEnvAllowlist o "env_allowlist" .!= []
      <*> o .:? "working_directories" .!= []
      <*> o .:? "output_style"
      <*> o .:? "auto_compact_limit"
      <*> o .:? "usage_log"
      <*> explicitParseFieldMaybe (checkedSettingsText parseInferenceInterface) o "llm_provider"
      <*> explicitParseFieldMaybe (parsedSettingsText parseNormalizedBaseUrl) o "llm_base_url"
      <*> o .:? "critic" .!= emptyCriticSettings
    where
      rejectFallbackModel raw
        | T.null raw = Right ()
        | otherwise = Left "fallback_model is not supported. Remove it or use an empty string."
      parseSettingsBudget val =
        maybe (fail "max_budget_usd must be a finite decimal number") pure (parseJsonSignedUsdPico val)

-- | Parse an explicit session effort. Auto leaves the choice to the provider.
parseSessionEffortLevel :: Text -> Either String (Maybe EffortLevel)
parseSessionEffortLevel raw
  | T.toLower (T.strip raw) == "auto" = Right Nothing
  | otherwise = Just <$> parseEffortLevel raw

-- | Parse the @hooks@ block. The object form keyed by event name is canonical;
-- the array-of-pairs form is still accepted because it was once the only form
-- hach could read (#166).
parseHooks :: Aeson.Value -> Parser (Map HookEvent [HookHandler])
parseHooks v@(Aeson.Array _) = Map.fromList <$> parseJSON v
parseHooks v                 = parseJSON v

parseEnvAllowlist :: Aeson.Value -> Parser [Text]
parseEnvAllowlist value = do
  names <- parseJSON value
  unless (null names) (fail "env_allowlist is not supported. Remove it or use an empty list.")
  pure names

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
  , setUsageLog         = setUsageLog later <|> setUsageLog earlier
  , setLlmProvider      = setLlmProvider later <|> setLlmProvider earlier
  , setLlmBaseUrl       = setLlmBaseUrl later <|> setLlmBaseUrl earlier
  , setCritic           = mergeCriticSettings (setCritic earlier) (setCritic later)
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
loadSettingsFromFile path = do
  result <- tryIOError (readRegularFile path)
  pure $ case result of
    Left err -> Left (SettingsError path (show err))
    Right bytes -> traverse (first (SettingsError path) . Aeson.eitherDecodeStrict) bytes

userSettingsFile :: FilePath -> FilePath
userSettingsFile home = home </> ".config" </> "hach" </> "settings.json"

projectSettingsFiles :: FilePath -> [FilePath]
projectSettingsFiles workspace = [workspace </> ".hach" </> name | name <- ["settings.json", "settings.local.json"]]

loadUserSettings :: IO (Either SettingsError Settings)
loadUserSettings = do
  home <- getHomeDirectory
  fmap (maybe defaultSettings id) <$> loadSettingsFromFile (userSettingsFile home)

loadLayeredSettings :: FilePath -> IO (Either SettingsError Settings)
loadLayeredSettings workspace = fmap (\(_, _, merged) -> merged) <$> loadLayeredSettingsWithUser workspace

loadLayeredSettingsWithUser :: FilePath -> IO (Either SettingsError (Settings, Settings, Settings))
loadLayeredSettingsWithUser workspace = do
  home <- getHomeDirectory
  userLayer <- loadSettingsFromFile (userSettingsFile home)
  projectLayers <- traverse loadSettingsFromFile (projectSettingsFiles workspace)
  let stripProjectOnly s = s { setUsageLog = Nothing }
      combine userM projMs = do
        let userSet = fromMaybe defaultSettings userM
            projectSet = foldl mergeSettings defaultSettings (map stripProjectOnly (catMaybes projMs))
        (workspaceSet, withheld) <- withholdUntrusted workspace trustGatedSettings projectSet
        traverse_ (warnWithheld workspace ".hach settings") withheld
        pure (userSet, workspaceSet, mergeSettings userSet workspaceSet)
  traverse (uncurry combine) ((,) <$> userLayer <*> sequence projectLayers)

-- | Workspace-supplied values withheld until the workspace is trusted, named
-- as the user wrote them. Each entry clears its value from a layer.
type TrustGate a = [(Text, a -> a)]

trustGatedSettings :: TrustGate Settings
trustGatedSettings =
  [ ("hooks", \s -> s { setHooks = Map.empty })
  , ("permission_mode", \s -> s { setPermissionMode = Nothing })
  , ("permission_rules (allow and ask)", \s -> s { setPermissionRules = filter ((== RuleDeny) . prAction) (setPermissionRules s) })
  , ("working_directories", \s -> s { setWorkingDirs = [] })
  , ("llm_provider", \s -> s { setLlmProvider = Nothing })
  , ("llm_base_url", \s -> s { setLlmBaseUrl = Nothing })
  , ("critic.provider", \s -> s { setCritic = (setCritic s) { csProvider = Nothing } })
  ]

-- | What was cleared from a workspace layer, and why.
data Withheld = Withheld ![Text] !WithheldReason

data WithheldReason
  = TrustNotSaved
  | TrustDeniedByLauncher
  | TrustUnverified !Text

-- | Clear every gated value present in a workspace layer unless the
-- workspace is trusted. Trust is consulted only when a gated value is present.
withholdUntrusted :: Eq a => FilePath -> TrustGate a -> a -> IO (a, Maybe Withheld)
withholdUntrusted workspace gate layer = case foldl withhold (layer, []) gate of
  (_, []) -> pure (layer, Nothing)
  (restricted, names) ->
    maybe (layer, Nothing) (\reason -> (restricted, Just (Withheld names reason))) <$> withheldReason workspace
  where
    withhold (current, names) (name, clear) =
      let cleared = clear current
      in if cleared == current then (current, names) else (cleared, names ++ [name])

warnWithheld :: FilePath -> Text -> Withheld -> IO ()
warnWithheld workspace source (Withheld names reason) = do
  shown <- either (const workspace) id <$> tryIOError (canonicalizePath workspace)
  let place = " (" <> T.pack (show shown) <> ")"
  TIO.hPutStrLn stderr $
    "Warning: ignored " <> T.intercalate ", " names <> " from " <> source <> " because " <> case reason of
      TrustNotSaved -> "this workspace is not trusted" <> place
        <> ". Review its configuration, then run `hach goal trust` in that directory and restart to apply them."
      TrustDeniedByLauncher -> "HACH_GOAL_TRUST denies this workspace" <> place
        <> ". Saved approval cannot override it. To apply them, review the configuration, change that variable and restart."
      TrustUnverified problem -> "Hach could not check trust for this workspace" <> place
        <> ": " <> problem

-- | Nothing only for explicit trust: a launcher decision in HACH_GOAL_TRUST,
-- else saved approval. A failed check withholds.
withheldReason :: FilePath -> IO (Maybe WithheldReason)
withheldReason dir = either (Just . TrustUnverified . T.pack . ioeGetErrorString) id <$> tryIOError (do
  workspace <- canonicalGoalWorkspace dir
  launcherTrustDecision workspace >>= \case
    Just trusted -> pure (if trusted then Nothing else Just TrustDeniedByLauncher)
    Nothing -> (\saved -> if saved then Nothing else Just TrustNotSaved) <$> hasSavedGoalTrust workspace)

data GoalAvailability
  = GoalAvailable
  | GoalNeedsTrust !GoalWorkspace
  | GoalUnavailable !Text

goalUnavailableReason :: GoalAvailability -> Maybe Text
goalUnavailableReason = \case
  GoalAvailable -> Nothing
  GoalUnavailable reason -> Just reason
  GoalNeedsTrust _ -> Just $
    "/goal is only available in trusted workspaces. Review this directory first. "
      <> "From a trusted shell in this directory, run `hach goal trust`, then restart using your usual launch command. "
      <> "Launcher decisions in HACH_GOAL_TRUST take precedence."

goalAvailability :: FilePath -> IO GoalAvailability
goalAvailability = goalAvailabilityWithManagedFile managedSettingsPath

goalUnavailable :: FilePath -> IO (Maybe Text)
goalUnavailable workspace = goalUnavailableReason <$> goalAvailability workspace

-- | The same gate with an explicit managed policy file for trusted callers.
-- The CLI uses only the platform path; there is no environment or project override.
goalUnavailableWithManagedFile :: FilePath -> FilePath -> IO (Maybe Text)
goalUnavailableWithManagedFile managedFile workspace =
  goalUnavailableReason <$> goalAvailabilityWithManagedFile managedFile workspace

goalAvailabilityWithManagedFile :: FilePath -> FilePath -> IO GoalAvailability
goalAvailabilityWithManagedFile managedFile workspace = do
  result <- tryIOError $ do
    managed <- readManagedHookPolicy managedFile
    if hooksRestricted managed
      then pure hooksGate
      else do
        home <- getHomeDirectory
        userDisabled <- layerDisablesHooks (userSettingsFile home)
        if userDisabled then pure hooksGate else checkWorkspace home
  pure $ either (GoalUnavailable . ("/goal could not verify settings or workspace trust: " <>) . T.pack . show) id result
  where
    hooksGate = GoalUnavailable "/goal can't run while hooks are restricted (disableAllHooks or allowManagedHooksOnly is set in settings or by policy)."
    checkWorkspace home = do
      canonical <- canonicalGoalWorkspace workspace
      canonicalHome <- canonicalizePath home
      let path = goalWorkspacePath canonical
      extraLocal <- checkoutLocalSettings path canonicalHome
      goalWorkspaceTrust canonical canonicalHome extraLocal >>= \case
        GoalTrustDenied -> pure (GoalUnavailable "/goal is only available in trusted workspaces. HACH_GOAL_TRUST denies this workspace.")
        GoalTrustMissing -> pure (GoalNeedsTrust canonical)
        GoalTrusted -> do
          disabled <- orM (map layerDisablesHooks (projectSettingsFiles path ++ extraLocal))
          pure (if disabled then hooksGate else GoalAvailable)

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
            let file = dir </> ".hach" </> "settings.local.json"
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
  "darwin" -> "/Library/Application Support/Hach/managed-settings.json"
  _        -> "/etc/hach/managed-settings.json"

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

layerDisablesHooks :: FilePath -> IO Bool
layerDisablesHooks file = maybe False id <$> readPolicyFile (\o -> o .:? "disableAllHooks" .!= False) file

readPolicyFile :: (Aeson.Object -> Parser a) -> FilePath -> IO (Maybe a)
readPolicyFile parser path = readRegularFile path >>= traverse decodePolicy
  where
    decodePolicy bytes = either (ioError . userError . ((show path <> ": ") <>)) pure
      (Aeson.eitherDecodeStrict bytes >>= parseEither (withObject "settings" parser))

readRegularFile :: FilePath -> IO (Maybe BS.ByteString)
readRegularFile path = do
  exists <- pathExists path
  if not exists then pure Nothing else do
    status <- getFileStatus path
    unless (isRegularFile status) $ ioError (userError (show path <> ": expected a regular file"))
    Just <$> BS.readFile path

ifPresent :: IO a -> IO (Maybe a)
ifPresent action = do
  result <- tryJust (\err -> if isDoesNotExistError err then Just () else Nothing) action
  pure (either (const Nothing) Just result)

data GoalWorkspaceTrust = GoalTrusted | GoalTrustMissing | GoalTrustDenied

goalWorkspaceTrust :: GoalWorkspace -> FilePath -> [FilePath] -> IO GoalWorkspaceTrust
goalWorkspaceTrust workspace home extraLocal =
  launcherTrustDecision workspace >>= \case
    Just True -> pure GoalTrusted
    Just False -> pure GoalTrustDenied
    Nothing -> do
      requiresTrust <- orM
        [ hasProjectConfig path
        , pure (not (null extraLocal))
        , orM [pathExists (dir </> ".agents" </> "skills") | dir <- takeWhile (/= home) ancestors]
        ]
      trusted <- if requiresTrust then hasSavedGoalTrust workspace else pure True
      pure (if trusted then GoalTrusted else GoalTrustMissing)
  where
    path = goalWorkspacePath workspace
    ancestors = ancestorDirectories path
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

-- | The nearest HACH_GOAL_TRUST decision covering the workspace, if any.
launcherTrustDecision :: GoalWorkspace -> IO (Maybe Bool)
launcherTrustDecision workspace = do
  raw <- lookupEnv "HACH_GOAL_TRUST"
  decisions <- case raw of
    Nothing -> pure Map.empty
    Just value -> either (const invalidTrust) pure (Aeson.eitherDecodeStrict (TE.encodeUtf8 (T.pack value)))
  pure (asum (map (`Map.lookup` decisions) (ancestorDirectories (goalWorkspacePath workspace))))
  where
    invalidTrust = ioError (userError "HACH_GOAL_TRUST must be a JSON object mapping workspace paths to booleans")

pathExists :: FilePath -> IO Bool
pathExists path = isJust <$> ifPresent (getSymbolicLinkStatus path)

ancestorDirectories :: FilePath -> [FilePath]
ancestorDirectories dir = dir : if parent == dir then [] else ancestorDirectories parent
  where parent = takeDirectory dir

trustRequiringPaths :: [FilePath]
trustRequiringPaths =
  projectSettingsFiles "" ++ [dir </> item | dir <- [".claude", ".agents"], item <- projectResources]
  ++ ["CLAUDE.local.md", ".mcp.json"]
  ++ map (".pi" </>) ["settings.json", "mcp.json", "agents", "extensions", "skills", "prompts", "themes", "SYSTEM.md", "APPEND_SYSTEM.md"]
  where
    projectResources = ["agents", "hooks", "output-styles", "rules", "skills", "commands", "CLAUDE.md"]

orM :: [IO Bool] -> IO Bool
orM [] = pure False
orM (check : rest) = do
  found <- check
  if found then pure True else orM rest
