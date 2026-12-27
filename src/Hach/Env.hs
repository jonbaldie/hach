{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.Env
  ( EnvConfig(..)
  , StartupConfig
  , StartupEnvSnapshot(..)
  , snapshotPrimaryTrust
  , EnvError(..)
  , renderEnvError
  , parseEnvContent
  , parseLineTwoModel
  , resolvePermissionMode
  , resolveMaxBudgetUsd
  , resolveAutoCompactLimit
  , resolveUsageLog
  , resolveWorkingDirs
  , resolveEffortLevel
  , InferenceFlags(..)
  , noInferenceFlags
  , inferenceEnvNames
  , resolveInferenceConfig
  , readDotEnv
  , withholdUntrustedDotEnv
  , resolveStoredInferenceConfig
  , resolveConfigWith
  , resolveConfigWithSettings
  , resolveEnvConfig
  , resolveEnvConfigSnapshot
  , resolveStartupCriticWithTrust
  , resolveTuiModelConfig
  , loadEnvConfig
  , loadProjectInstructions
  , loadProjectInstructionsFile
  , buildSystemPrompt
  , buildSystemPromptWithAppend
  , loadProfilePrompt
  ) where

import Hach.CredentialStore (readStartupContextBytes)
import Hach.Critic
  ( CriticFlags
  , CriticResolveCtx(..)
  , CriticResolvedStartup
  , PrimaryTrust
  , criticEnvNames
  , resolveCriticConfigWith
  , resolvePrimaryTrust
  )
import Hach.OpenRouterAuth (savedOpenRouterKey)
import Hach.Memory (loadProjectInstructions, loadProjectInstructionsFile)
import Hach.Settings
  ( Settings(..)
  , SettingsError
  , defaultSettings
  , finiteNonNegativeUsd
  , loadLayeredSettingsWithUser
  , loadUserSettings
  , parseSessionEffortLevel
  , renderSettingsError
  , TrustGate
  , Withheld
  , warnWithheld
  , withholdUntrusted
  )
import Hach.Inference
  ( InferenceConnection
  , InferenceInterface(..)
  , interfaceName
  , antigravityEndpoint
  , xaiEndpoint
  , mkInferenceConnection
  , mkNormalizedInferenceConnection
  , defaultInferenceEffort
  , openAIBaseUrl
  , openAINormalizedBaseUrl
  , openCodeGoBaseUrl
  , openRouterBaseUrl
  , parseInferenceInterface
  , parseNormalizedBaseUrl
  )
import Hach.Types
  ( ToolProfile(..)
  , EffortLevel
  , PermissionMode(..)
  )
import Control.Monad.Trans.Except (ExceptT(..), except, runExceptT)
import Data.Functor.Identity (runIdentity)
import Control.Applicative ((<|>))
import Data.Bifunctor (first)
import Data.List (isPrefixOf)
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Traversable (for)
import Data.Char (isSpace)
import Data.Fixed (Pico)
import Data.Foldable (traverse_)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Control.Monad.Trans.Class (lift)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory)
import System.IO.Error (ioeGetErrorString, isDoesNotExistError, tryIOError)

-- | Parsed environment configuration for running the agent harness.
type StartupConfig = EnvConfig (Maybe Text)

data EnvConfig model = EnvConfig
  { envConnection :: !InferenceConnection
  , envModel    :: !model
  , envSettings :: !Settings
  } deriving (Show, Eq)

data StartupEnvSnapshot = StartupEnvSnapshot
  { sesProcessEnv        :: !(Map Text Text)
  , sesDotEnv            :: !(Map Text Text)
  , sesUserSettings      :: !Settings
  , sesWorkspaceSettings :: !Settings
  } deriving (Eq)

instance Show StartupEnvSnapshot where
  show StartupEnvSnapshot{..} =
    "StartupEnvSnapshot {processEnvEntries = " <> show (Map.size sesProcessEnv)
      <> ", dotEnvEntries = " <> show (Map.size sesDotEnv)
      <> ", settings = <redacted>}"

snapshotPrimaryTrust :: InferenceFlags -> InferenceInterface -> StartupEnvSnapshot -> PrimaryTrust
snapshotPrimaryTrust primaryFlags primaryIface StartupEnvSnapshot{..} =
  resolvePrimaryTrust
    (flagProvider primaryFlags) (flagBaseUrl primaryFlags)
    primaryIface sesProcessEnv sesDotEnv sesUserSettings sesWorkspaceSettings

-- | Effective permission mode for a run. Precedence:
-- @--dangerously-skip-permissions@ > @--permission-mode@ flag > layered
-- settings > 'ModeDefault'.
resolvePermissionMode
  :: Maybe PermissionMode   -- ^ @--permission-mode@ flag
  -> Bool                   -- ^ @--dangerously-skip-permissions@
  -> Settings               -- ^ Layered settings
  -> PermissionMode
resolvePermissionMode mFlag skipPerms settings
  | skipPerms = ModeBypassPermissions
  | otherwise = fromMaybe ModeDefault (mFlag <|> setPermissionMode settings)

-- | Spending ceiling for a run. The CLI flag overrides settings.json.
-- Non-finite or negative settings values are ignored.
resolveMaxBudgetUsd
  :: Maybe Pico
  -> Settings
  -> Maybe Pico
resolveMaxBudgetUsd mFlag settings =
  mFlag <|> (setMaxBudgetUsd settings >>= finiteNonNegativeUsd)

resolveAutoCompactLimit :: Maybe Int -> Settings -> Maybe Int
resolveAutoCompactLimit mFlag settings = do
  limit <- mFlag <|> setAutoCompactLimit settings
  if limit > 0 then Just limit else Nothing

resolveUsageLog :: Maybe FilePath -> Settings -> Maybe FilePath
resolveUsageLog mFlag settings =
  (mFlag >>= trimNonEmptyPath) <|> (setUsageLog settings >>= trimNonEmptyPath)
  where
    trimNonEmptyPath raw =
      let trimmed = T.strip (T.pack raw)
      in if T.null trimmed then Nothing else Just (T.unpack trimmed)

-- | Additional directories tools may reach, beyond the primary workspace
-- root. @--add-dir@ flags and the @working_directories@ setting accumulate
-- rather than override: a repeated directory is kept once, flags first.
resolveWorkingDirs
  :: [FilePath]             -- ^ @--add-dir@ flags, in command-line order
  -> Settings               -- ^ Layered settings
  -> [FilePath]
resolveWorkingDirs flagDirs settings =
  ordNubPaths (flagDirs ++ setWorkingDirs settings)

-- | Order-preserving unique: first occurrence wins.
ordNubPaths :: [FilePath] -> [FilePath]
ordNubPaths = go Set.empty
  where
    go _ [] = []
    go seen (x:xs)
      | x `Set.member` seen = go seen xs
      | otherwise           = x : go (Set.insert x seen) xs

-- | Resolve the main session's effort after layering settings.
resolveEffortLevel :: InferenceInterface -> Settings -> Either String (Maybe EffortLevel)
resolveEffortLevel iface settings =
  maybe (Right (defaultInferenceEffort iface)) parseSessionEffortLevel (setEffortLevel settings)

-- | Extract the model specifically from line two of the lines of .env.
-- Follows the requirement: "always use the model on line two of the .env".
-- An assignment to a provider-selection or OpenAI variable is never a
-- model: it would otherwise send a provider name, endpoint, or credential
-- to OpenRouter as the model identifier.
parseLineTwoModel :: [Text] -> Maybe Text
parseLineTwoModel rawLines =
  case drop 1 rawLines of
    (line2 : _) ->
      let trimmed = T.strip line2
      in if T.null trimmed || T.isPrefixOf "#" trimmed
           then Nothing
           else case T.breakOn "=" trimmed of
                  (name, val)
                    | not (T.null val) ->
                        if T.strip (stripExport name) `elem` notModels
                          then Nothing
                          else Just (cleanVal (T.drop 1 val))
                  _ -> Just (cleanVal trimmed)
    _ -> Nothing
  where
    cleanVal = T.dropAround (\c -> c == '"' || c == '\'' || isSpace c)
    stripExport s = fromMaybe s (T.stripPrefix "export " s)
    notModels =
      [ "HACH_PROVIDER", "OPENROUTER_API_KEY", "OPENAI_API_KEY", "OPENAI_MODEL", "OPENAI_BASE_URL", "OPENCODE_API_KEY" ]
        ++ criticEnvNames

-- | Parse key-value pairs from .env content, respecting comments and quotes.
parseEnvContent :: Text -> Map Text Text
parseEnvContent = Map.fromList . mapMaybe dotEnvAssignment . T.lines

dotEnvAssignment :: Text -> Maybe (Text, Text)
dotEnvAssignment line
  | T.null value || "#" `T.isPrefixOf` trimmed = Nothing
  | otherwise = Just (T.strip name, clean (T.drop 1 value))
  where
    trimmed = stripExport (T.strip line)
    (name, value) = T.breakOn "=" trimmed
    clean = T.dropAround (\c -> c == '"' || c == '\'' || isSpace c)
    stripExport s = fromMaybe s (T.stripPrefix "export " s)

-- | Endpoint-selecting .env entries an untrusted workspace may not supply.
-- A withheld line is blanked so line two keeps its position.
trustGatedDotEnv :: TrustGate Text
trustGatedDotEnv = [(name, blankAssignments name) | name <- ["HACH_PROVIDER", "OPENAI_BASE_URL", "HACH_CRITIC_PROVIDER"]]
  where
    blankAssignments name = T.intercalate "\n" . map (blankIf name) . T.splitOn "\n"
    blankIf name line = if (fst <$> dotEnvAssignment line) == Just name then "" else line

withholdUntrustedDotEnv :: FilePath -> Text -> IO (Text, Maybe Withheld)
withholdUntrustedDotEnv path = withholdUntrusted (takeDirectory path) trustGatedDotEnv

-- | Command-line choices that shape the inference connection. Values are
-- raw: they are validated during resolution, after precedence is applied.
data InferenceFlags = InferenceFlags
  { flagProvider :: !(Maybe Text)  -- ^ @--provider@
  , flagBaseUrl  :: !(Maybe Text)  -- ^ @--base-url@
  , flagModel    :: !(Maybe Text)  -- ^ @--model@
  } deriving (Show, Eq)

-- | No inference flags given.
noInferenceFlags :: InferenceFlags
noInferenceFlags = InferenceFlags Nothing Nothing Nothing

-- | Environment variables that can shape the inference connection.
inferenceEnvNames :: [Text]
inferenceEnvNames =
  [ "HACH_PROVIDER"
  , "OPENROUTER_API_KEY", "OPENROUTER_MODEL"
  , "OPENAI_API_KEY", "OPENAI_MODEL", "OPENAI_BASE_URL"
  , "OPENCODE_API_KEY"
  ]

-- | Resolve the inference connection and model. The interface is chosen
-- first (@--provider@ > process @HACH_PROVIDER@ > dotenv @HACH_PROVIDER@ >
-- @llm_provider@ > openrouter); only then are that interface's own endpoint,
-- key, and model looked up, so one service's credentials can never be sent
-- to another.
--
-- * @openai-compatible@: base URL from @--base-url@ > @OPENAI_BASE_URL@
--   (process, then dotenv) > @llm_base_url@ > the OpenAI API; optional key
--   from @OPENAI_API_KEY@; model from @--model@ > @OPENAI_MODEL@ > settings.
-- * @openrouter@: base URL from @--base-url@ or OpenRouter's; required
--   @OPENROUTER_API_KEY@; model from @--model@ > process @OPENROUTER_MODEL@ >
--   line two of .env > dotenv @OPENROUTER_MODEL@ > settings.
resolveInferenceConfig
  :: InferenceFlags
  -> Map Text Text   -- ^ Process environment (see 'inferenceEnvNames')
  -> Maybe Text      -- ^ .env file content
  -> Settings        -- ^ Layered settings
  -> Either String StartupConfig
resolveInferenceConfig flags env content settings = runIdentity $ runExceptT $
  resolveWithSaved (pure Nothing) flags env content settings

resolveStoredInferenceConfig :: InferenceFlags -> Map Text Text -> Maybe Text -> Settings -> IO (Either String StartupConfig)
resolveStoredInferenceConfig flags env content settings = runExceptT $
  resolveWithSaved (ExceptT (first T.unpack <$> savedOpenRouterKey)) flags env content settings

data InferenceContext = InferenceContext
  { ctxFlags      :: !InferenceFlags
  , ctxProcessEnv :: !(Map Text Text)
  , ctxDotEnv     :: !(Map Text Text)
  , ctxDotEnvText :: !(Maybe Text)
  , ctxSettings   :: !Settings
  }

nonBlankText :: Text -> Maybe Text
nonBlankText t =
  let stripped = T.strip t
  in if T.null stripped then Nothing else Just stripped

lookupNonBlank :: Text -> InferenceContext -> Maybe Text
lookupNonBlank name InferenceContext{..} =
  (Map.lookup name ctxProcessEnv >>= nonBlankText)
    <|> (Map.lookup name ctxDotEnv >>= nonBlankText)

selectedModelOrSettings :: InferenceContext -> Maybe Text
selectedModelOrSettings InferenceContext{..} =
  (flagModel ctxFlags >>= nonBlankText) <|> (setModel ctxSettings >>= nonBlankText)

rejectBaseUrlFor :: String -> InferenceFlags -> Either String ()
rejectBaseUrlFor label InferenceFlags{..} = case flagBaseUrl of
  Just _ -> Left ("--base-url cannot be used with " <> label <> ".")
  Nothing -> Right ()

mkKeyedConnection :: String -> InferenceInterface -> Text -> Maybe Text -> Either String InferenceConnection
mkKeyedConnection keyName iface baseUrl mKey =
  first formatErr (mkInferenceConnection iface baseUrl mKey)
  where
    formatErr err
      | "Invalid base URL" `isPrefixOf` err = err
      | otherwise = keyName <> " is invalid: " <> err

resolveChatGPTConfig :: InferenceContext -> Either String StartupConfig
resolveChatGPTConfig ctx@InferenceContext{..} = do
  rejectBaseUrlFor "the ChatGPT plan" ctxFlags
  conn <- mkInferenceConnection InterfaceChatGPT openAIBaseUrl Nothing
  pure (EnvConfig conn (selectedModelOrSettings ctx) ctxSettings)

resolveExternalAgentConfig :: InferenceInterface -> String -> Text -> InferenceContext -> Either String StartupConfig
resolveExternalAgentConfig iface label endpoint ctx@InferenceContext{..} = do
  rejectBaseUrlFor label ctxFlags
  let model = selectedModelOrSettings ctx
  conn <- mkInferenceConnection iface endpoint Nothing
  pure (EnvConfig conn model ctxSettings)

resolveOpenAICompatibleConfig :: InferenceContext -> Either String StartupConfig
resolveOpenAICompatibleConfig ctx@InferenceContext{..} = do
  nbu <- case flagBaseUrl ctxFlags <|> Map.lookup "OPENAI_BASE_URL" ctxProcessEnv <|> Map.lookup "OPENAI_BASE_URL" ctxDotEnv of
    Just raw -> parseNormalizedBaseUrl raw
    Nothing  -> Right (fromMaybe openAINormalizedBaseUrl (setLlmBaseUrl ctxSettings))
  let mKey = lookupNonBlank "OPENAI_API_KEY" ctx
      mModel = (flagModel ctxFlags >>= nonBlankText)
        <|> lookupNonBlank "OPENAI_MODEL" ctx
        <|> (setModel ctxSettings >>= nonBlankText)
  if mKey == Nothing && mModel == Nothing then Left compatibleModelMissing else pure ()
  conn <- mkNormalizedInferenceConnection "OPENAI_API_KEY" InterfaceOpenAICompatible nbu mKey
  pure (EnvConfig conn mModel ctxSettings)
  where
    compatibleModelMissing =
      "openai-compatible model not specified (use --model CLI flag, OPENAI_MODEL env var or .env entry, or settings.json)"

resolveOpenCodeGoConfig :: InferenceContext -> Either String StartupConfig
resolveOpenCodeGoConfig ctx@InferenceContext{..} = do
  rejectBaseUrlFor "OpenCode Go" ctxFlags
  key <- maybe (Left "OPENCODE_API_KEY is required for OpenCode Go.") Right (lookupNonBlank "OPENCODE_API_KEY" ctx)
  conn <- mkKeyedConnection "OPENCODE_API_KEY" InterfaceOpenCodeGo openCodeGoBaseUrl (Just key)
  pure (EnvConfig conn (selectedModelOrSettings ctx) ctxSettings)

resolveOpenRouterKey :: Monad m => ExceptT String m (Maybe Text) -> Text -> InferenceContext -> ExceptT String m Text
resolveOpenRouterKey saved baseUrl ctx = case lookupNonBlank "OPENROUTER_API_KEY" ctx of
  Just explicit -> pure explicit
  Nothing
    | baseUrl == openRouterBaseUrl -> saved >>= except . maybe (Left openRouterKeyMissing) Right
    | otherwise -> except (Left openRouterKeyMissing)

resolveOpenRouterConfig :: Monad m => ExceptT String m (Maybe Text) -> InferenceContext -> ExceptT String m StartupConfig
resolveOpenRouterConfig saved ctx@InferenceContext{..} = do
  let baseUrl = fromMaybe openRouterBaseUrl (flagBaseUrl ctxFlags)
      mModel = (flagModel ctxFlags >>= nonBlankText)
        <|> (Map.lookup "OPENROUTER_MODEL" ctxProcessEnv >>= nonBlankText)
        <|> (ctxDotEnvText >>= parseLineTwoModel . T.lines >>= nonBlankText)
        <|> (Map.lookup "OPENROUTER_MODEL" ctxDotEnv >>= nonBlankText)
        <|> (setModel ctxSettings >>= nonBlankText)
  key <- resolveOpenRouterKey saved baseUrl ctx
  conn <- except $ mkKeyedConnection "OPENROUTER_API_KEY" InterfaceOpenRouter baseUrl (Just key)
  pure (EnvConfig conn mModel ctxSettings)

resolveWithSaved :: Monad m => ExceptT String m (Maybe Text) -> InferenceFlags -> Map Text Text -> Maybe Text -> Settings -> ExceptT String m StartupConfig
resolveWithSaved saved flags processEnv mDotEnvContent settings = do
  let dotEnv = maybe Map.empty parseEnvContent mDotEnvContent
      ctx = InferenceContext flags processEnv dotEnv mDotEnvContent settings
      rawProvider = flagProvider flags
        <|> Map.lookup "HACH_PROVIDER" processEnv
        <|> Map.lookup "HACH_PROVIDER" dotEnv
        <|> setLlmProvider settings
  iface <- except $ maybe (Right InterfaceOpenRouter) parseInferenceInterface rawProvider
  case iface of
    InterfaceChatGPT -> except (resolveChatGPTConfig ctx)
    InterfaceAntigravity -> except (resolveExternalAgentConfig iface "Antigravity" antigravityEndpoint ctx)
    InterfaceXAI -> except (resolveExternalAgentConfig iface "Grok Build" xaiEndpoint ctx)
    InterfaceOpenAICompatible -> except (resolveOpenAICompatibleConfig ctx)
    InterfaceOpenCodeGo -> except (resolveOpenCodeGoConfig ctx)
    InterfaceOpenRouter -> resolveOpenRouterConfig saved ctx

openRouterKeyMissing :: String
openRouterKeyMissing =
      "OPENROUTER_API_KEY is missing from both process environment and .env. "
        <> "Run hach auth login openrouter, set it, or select another provider with --provider or HACH_PROVIDER."

-- | OpenRouter-only configuration resolver with layered Settings. Provider
-- selection from dotenv or settings is ignored.
resolveConfigWithSettings
  :: Maybe Text      -- ^ CLI model override (e.g. from --model flag)
  -> Maybe Text      -- ^ OS process environment OPENROUTER_API_KEY
  -> Maybe Text      -- ^ OS process environment OPENROUTER_MODEL
  -> Maybe Text      -- ^ .env file content
  -> Settings        -- ^ Layered settings
  -> Either String StartupConfig
resolveConfigWithSettings mCliModel mOsApiKey mOsModel =
  resolveInferenceConfig
    noInferenceFlags { flagProvider = Just "openrouter", flagModel = mCliModel }
    (Map.fromList (catMaybes
      [ (,) "OPENROUTER_API_KEY" <$> mOsApiKey
      , (,) "OPENROUTER_MODEL" <$> mOsModel
      ]))

-- | Pure OpenRouter configuration resolver implementing precedence:
-- 1. API key: OS process environment -> .env file.
-- 2. Model: CLI flag -> OS process environment -> line 2 of .env -> OPENROUTER_MODEL in .env.
resolveConfigWith
  :: Maybe Text      -- ^ CLI model override (e.g. from --model flag)
  -> Maybe Text      -- ^ OS process environment OPENROUTER_API_KEY
  -> Maybe Text      -- ^ OS process environment OPENROUTER_MODEL
  -> Maybe Text      -- ^ .env file content
  -> Either String StartupConfig
resolveConfigWith mCliModel mOsApiKey mOsModel mDotEnvContent =
  resolveConfigWithSettings mCliModel mOsApiKey mOsModel mDotEnvContent defaultSettings

-- | Why startup configuration could not be resolved.
data EnvError
  = EnvSettingsInvalid SettingsError  -- ^ A settings file exists but could not be loaded.
  | EnvDotEnvInvalid FilePath String
  | EnvConfigUnresolved String        -- ^ Provider, endpoint, key, or model could not be resolved.
  deriving (Show, Eq)

-- | Render a startup failure, with the hint that fits the cause.
renderEnvError :: EnvError -> String
renderEnvError (EnvSettingsInvalid err) =
  "Configuration error: " <> renderSettingsError err <> "\n" <>
  "Fix that file or move it aside; hach will not run with its settings ignored."
renderEnvError (EnvDotEnvInvalid path err) =
  "Configuration error: Could not load " <> show path <> ": " <> err <> "\n" <>
  "Fix that file or move it aside."
renderEnvError (EnvConfigUnresolved err) =
  "Configuration error: " <> err <> "\n" <>
  "Run hach --help for the inference configuration options."

-- | Resolve configuration from process environment, .env file, and layered settings.
resolveEnvConfig
  :: InferenceFlags   -- ^ Command-line inference choices
  -> Maybe FilePath   -- ^ Optional path to .env file
  -> IO (Either EnvError StartupConfig)
resolveEnvConfig flags mDotEnvPath =
  fmap fst <$> resolveEnvConfigSnapshot flags mDotEnvPath Nothing

resolveEnvConfigSnapshot
  :: InferenceFlags
  -> Maybe FilePath
  -> Maybe (Settings, Settings, Settings)
  -> IO (Either EnvError (StartupConfig, StartupEnvSnapshot))
resolveEnvConfigSnapshot flags mDotEnvPath mPreloadedSettings = runExceptT $ do
  content <- case mDotEnvPath of
    Nothing -> pure Nothing
    Just path -> do
      raw <- ExceptT (first (EnvDotEnvInvalid path . ioeGetErrorString) <$> tryIOError (readDotEnv path))
      lift (traverse (restrictDotEnv path) raw)
  (userSettings, workspaceSettings, layeredSettings) <-
    ExceptT (first EnvSettingsInvalid <$> maybe (loadLayeredSettingsWithUser ".") (pure . Right) mPreloadedSettings)
  ExceptT $ do
    processEnv <- readEnvVars (inferenceEnvNames ++ criticEnvNames)
    let snapshot = StartupEnvSnapshot processEnv (maybe Map.empty parseEnvContent content) userSettings workspaceSettings
    fmap (, snapshot) . first EnvConfigUnresolved
      <$> resolveStoredInferenceConfig flags processEnv content layeredSettings

restrictDotEnv :: FilePath -> Text -> IO Text
restrictDotEnv path content = do
  (kept, withheld) <- withholdUntrustedDotEnv path content
  traverse_ (warnWithheld (takeDirectory path) ".env") withheld
  pure kept

-- An alternate catalog must not send process or saved credentials to an
-- endpoint supplied by the workspace. The startup connection is reused as-is.
resolveTuiModelConfig :: InferenceInterface -> Text -> IO (Either EnvError StartupConfig)
resolveTuiModelConfig iface model = do
  env <- readInferenceEnv
  loadUserSettings >>= \case
    Left err -> pure (Left (EnvSettingsInvalid err))
    Right settings
      | iface == InterfaceOpenAICompatible && not (configured env settings) ->
          pure (Left (EnvConfigUnresolved "Configure openai-compatible with OPENAI_BASE_URL or OPENAI_API_KEY first."))
      | otherwise -> first EnvConfigUnresolved <$> resolveStoredInferenceConfig flags env Nothing settings
  where
    flags = noInferenceFlags { flagProvider = Just (interfaceName iface), flagModel = Just model }
    configured env settings =
      any (maybe False (not . T.null . T.strip) . (`Map.lookup` env)) ["OPENAI_BASE_URL", "OPENAI_API_KEY"]
        || (T.strip <$> Map.lookup "HACH_PROVIDER" env) == Just "openai-compatible"
        || (T.strip <$> setLlmProvider settings) == Just "openai-compatible"

resolveStartupCriticWithTrust
  :: PrimaryTrust
  -> CriticFlags
  -> InferenceInterface
  -> Maybe Text
  -> Maybe EffortLevel
  -> StartupEnvSnapshot
  -> IO (Either EnvError CriticResolvedStartup)
resolveStartupCriticWithTrust primaryTrust flags primaryIface mPrimaryModel primaryEffort StartupEnvSnapshot{..} =
  first EnvConfigUnresolved
    <$> resolveCriticConfigWith (first T.unpack <$> savedOpenRouterKey)
          CriticResolveCtx
            { crcFlags = flags
            , crcPrimaryIface = primaryIface
            , crcPrimaryTrust = primaryTrust
            , crcPrimaryModel = mPrimaryModel
            , crcPrimaryEffort = primaryEffort
            , crcProcessEnv = sesProcessEnv
            , crcDotEnv = sesDotEnv
            , crcUserSettings = sesUserSettings
            , crcWorkspaceSettings = sesWorkspaceSettings
            }

readInferenceEnv :: IO (Map Text Text)
readInferenceEnv = readEnvVars inferenceEnvNames

readEnvVars :: [Text] -> IO (Map Text Text)
readEnvVars names = fmap (Map.fromList . catMaybes) . for names $ \name ->
  fmap ((,) name . T.pack) <$> lookupEnv (T.unpack name)

readDotEnv :: FilePath -> IO (Maybe Text)
readDotEnv path = do
  result <- tryIOError (readStartupContextBytes path)
  case result of
    Left err | isDoesNotExistError err -> pure Nothing
             | otherwise -> ioError err
    Right bytes -> either (const (ioError (userError "Invalid UTF-8"))) (pure . Just) (TE.decodeUtf8' bytes)

-- | Load configuration from the environment and a .env file, as the live
-- integration executable does.
loadEnvConfig :: FilePath -> IO (Either EnvError StartupConfig)
loadEnvConfig path = resolveEnvConfig noInferenceFlags (Just path)

-- Project instruction discovery is owned by Hach.Memory; these exports remain
-- compatibility shims for callers of the environment API.

-- | Build the combined system prompt, appending project guidelines if present.
buildSystemPrompt :: Maybe Text -> Text
buildSystemPrompt mProjectGuidelines =
  let basePrompt =
        "You are an expert autonomous coding assistant. You have access to tools " <>
        "to inspect files, write code, run shell commands, and explore the workspace. " <>
        "You can also invoke the `critic` tool for an independent devil's-advocate review of your work; " <>
        "treat its feedback seriously against observed evidence, while keeping the user's requirements authoritative. " <>
        "Always inspect existing code before making changes, verify your work by running commands, " <>
        "and provide a concise final summary when complete."
  in case mProjectGuidelines of
    Just guidelines | not (T.null (T.strip guidelines)) ->
      basePrompt <> "\n\n# Project Guidelines:\n" <> guidelines
    _ -> basePrompt

-- | Build the combined system prompt, appending project guidelines and optional custom instructions.
buildSystemPromptWithAppend :: Maybe Text -> Maybe Text -> Text
buildSystemPromptWithAppend mProjectGuidelines =
  appendInstructions (buildSystemPrompt mProjectGuidelines)

loadProfilePrompt :: ToolProfile -> FilePath -> Maybe Text -> IO (Text, Maybe FilePath)
loadProfilePrompt StandardTools workspace extra = do
  file <- loadProjectInstructionsFile workspace
  let loaded = case file of
        Just (path, content) | not (T.null (T.strip content)) -> Just path
        _ -> Nothing
  pure (buildSystemPromptWithAppend (snd <$> file) extra, loaded)
loadProfilePrompt Slimline _ extra = pure (appendInstructions prompt extra, Nothing)
  where
    prompt = "Use bash to work in the workspace. Before working, read and follow the first existing file: AGENTS.md, AGENT.md, or CLAUDE.md. Verify changes."

appendInstructions :: Text -> Maybe Text -> Text
appendInstructions basePrompt mAppend =
  case mAppend of
    Just extra | not (T.null (T.strip extra)) ->
      basePrompt <> "\n\n" <> extra
    _ -> basePrompt
