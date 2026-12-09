{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Hach.CLI
  ( CliOptions(..)
  , OutputFormat(..)
  , defaultCliOptions
  , defaultExecTimeoutSeconds
  , maxExecTimeoutSeconds
  , parseOutputFormat
  , parsePermMode
  , parseCliArgs
  , CliFlag(..)
  , cliFlags
  , cliHelpText
  , cliUsageHint
  , validateProviderOptions
  , StartupIntent(..)
  , startupIntent
  , headlessEmitsBanners
  , headlessVerbose
  , formatPrintResult
  , renderRunOutcome
  , isHeadlessGoalSuccess
  , resolveHeadlessExitCode
  , formatHeadlessGoalOutcome
  , formatPrintGoalResult
  , formatUsd
  ) where

import Hach.Core (RunFailure(..), RunOutcome(..), StopReason(..), runOutcome)
import Hach.Inference (ProviderCapabilities(..))
import Hach.Settings (Settings(..), finiteNonNegativeUsd, parseSessionEffortLevel)
import Hach.Types
  ( AgentResult(..)
  , externalAgentRunnerLabel
  , GoalState(..)
  , GoalStatus(..)
  , goalStatusName
  , PermissionMode(..)
  , ToolExecutionOwner(..)
  , ToolProfile(..)
  , EffortLevel
  )
import Control.Monad (guard, (>=>))
import Data.Foldable (traverse_)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import System.Exit (ExitCode(..))
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isDigit, isSpace, ord, toLower)
import Data.List (intercalate, isPrefixOf)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Text.Printf (printf)
import Text.Read (readMaybe)

-- | Output format for CLI.
data OutputFormat = OutputText | OutputJson
  deriving (Show, Eq)

-- | CLI options parsed from command line arguments.
data CliOptions = CliOptions
  { optModel                :: !(Maybe Text)
  , optProvider             :: !(Maybe Text)
  , optBaseUrl              :: !(Maybe Text)
  , optPrompt               :: !(Maybe Text)
  , optToolProfile          :: !(Maybe ToolProfile)
  , optMouse                :: !Bool
  , optNoTui                :: !Bool
  , optPrint                :: !Bool
  , optOutputFormat         :: !OutputFormat
  , optContinue             :: !Bool
  , optResume               :: !Bool
  , optSessionId            :: !(Maybe Text)
  , optEffort               :: !(Maybe (Maybe EffortLevel))
  , optMaxTurns             :: !(Maybe Int)
  , optMaxBudgetUsd         :: !(Maybe Double)
  , optAutoCompactLimit     :: !(Maybe Int)
  , optUsageLog             :: !(Maybe FilePath)
  , optAppendSystemPrompt   :: !(Maybe Text)
  , optAddDir               :: ![FilePath]
  , optWorktree             :: !(Maybe Text)
  , optInit                 :: !Bool
  , optExec                 :: !(Maybe Text)
  , optExecTimeout          :: !(Maybe Int)
  , optPermissionMode       :: !(Maybe PermissionMode)
  , optDangerouslySkipPerms :: !Bool
  , optVersion              :: !Bool
  , optHelp                 :: !Bool
  } deriving (Show, Eq)

-- | Default empty CLI options.
defaultCliOptions :: CliOptions
defaultCliOptions = CliOptions
  { optModel                = Nothing
  , optProvider             = Nothing
  , optBaseUrl              = Nothing
  , optPrompt               = Nothing
  , optToolProfile          = Nothing
  , optMouse                = False
  , optNoTui                = False
  , optPrint                = False
  , optOutputFormat         = OutputText
  , optContinue             = False
  , optResume               = False
  , optSessionId            = Nothing
  , optEffort               = Nothing
  , optMaxTurns             = Nothing
  , optMaxBudgetUsd         = Nothing
  , optAutoCompactLimit     = Nothing
  , optUsageLog             = Nothing
  , optAppendSystemPrompt   = Nothing
  , optAddDir               = []
  , optWorktree             = Nothing
  , optInit                 = False
  , optExec                 = Nothing
  , optExecTimeout          = Nothing
  , optPermissionMode       = Nothing
  , optDangerouslySkipPerms = False
  , optVersion              = False
  , optHelp                 = False
  }

-- | Seconds a '--exec' command may run when '--exec-timeout' is not given.
-- The CLI passes this value to the runner, so help and runtime agree.
defaultExecTimeoutSeconds :: Int
defaultExecTimeoutSeconds = 60

-- | Largest accepted '--exec-timeout': one week. The bound keeps the
-- microsecond count handed to 'System.Timeout.timeout' far from overflow.
maxExecTimeoutSeconds :: Int
maxExecTimeoutSeconds = 7 * 24 * 60 * 60

-- | Parse an '--exec-timeout' value: a whole number of seconds from 1 to
-- 'maxExecTimeoutSeconds', in plain decimal digits. Read as 'Integer' so
-- overflow cannot wrap.
parseExecTimeout :: String -> Maybe Int
parseExecTimeout val
  | null val || not (all isDigit val) = Nothing
  | otherwise = case readMaybe val :: Maybe Integer of
      Just n | n >= 1 && n <= toInteger maxExecTimeoutSeconds -> Just (fromInteger n)
      _ -> Nothing

parseMaxTurns :: String -> Maybe Int
parseMaxTurns val = case readMaybe val :: Maybe Integer of
  Just n | n > 0 && n <= toInteger (maxBound :: Int) -> Just (fromInteger n)
  _ -> Nothing

autoCompactMultipliers :: Map.Map String Int
autoCompactMultipliers = Map.fromList
  [ ("", 1)
  , ("k", 1000)
  , ("K", 1000)
  , ("m", 1000000)
  , ("M", 1000000)
  ]

parseBoundedPositiveInt :: String -> Maybe Int
parseBoundedPositiveInt = go 0
  where
    go !n [] = if n > 0 then Just n else Nothing
    go !n (c : rest) = do
      let digit = ord c - ord '0'
      guard (n <= (maxBound - digit) `quot` 10)
      go (n * 10 + digit) rest

scaleAutoCompactCount :: Int -> Int -> Maybe Int
scaleAutoCompactCount count factor
  | count <= maxBound `quot` factor = Just (count * factor)
  | otherwise = Nothing

parseAutoCompactLimit :: String -> Maybe Int
parseAutoCompactLimit raw = do
  let (digitPart, suffix) = span isDigit raw
  factor <- Map.lookup suffix autoCompactMultipliers
  count <- parseBoundedPositiveInt digitPart
  scaleAutoCompactCount count factor

-- | Parse output format string.
parseOutputFormat :: String -> Maybe OutputFormat
parseOutputFormat s = case map toLower s of
  "json" -> Just OutputJson
  "text" -> Just OutputText
  _      -> Nothing

permModeTable :: Map.Map String PermissionMode
permModeTable = Map.fromList
  [ ("default", ModeDefault)
  , ("acceptedits", ModeAcceptEdits)
  , ("accept_edits", ModeAcceptEdits)
  , ("accept-edits", ModeAcceptEdits)
  , ("plan", ModePlan)
  , ("auto", ModeAuto)
  , ("dontask", ModeDontAsk)
  , ("dont_ask", ModeDontAsk)
  , ("dont-ask", ModeDontAsk)
  , ("bypasspermissions", ModeBypassPermissions)
  , ("bypass_permissions", ModeBypassPermissions)
  , ("bypass-permissions", ModeBypassPermissions)
  ]

-- | Parse permission mode from string.
parsePermMode :: String -> Maybe PermissionMode
parsePermMode = (`Map.lookup` permModeTable) . map toLower

formatUsd :: Double -> Text
formatUsd d = T.pack (printf "$%.2f" d)

-- | What the CLI should do after parsing. '--exec' is a real command to run,
-- not a prompt for the headless agent; '--init' initialises the workspace
-- guidelines file and exits; '--version' outranks both, and '--help'
-- outranks everything.
data StartupIntent
  = IntentHelp
  | IntentVersion
  | IntentExec !Text
  | IntentInit
  | IntentTui
  | IntentHeadless
  deriving (Show, Eq)

-- | Map parsed options onto a startup intent. '--exec' must not fall through
-- to the headless agent loop just because it also sets 'optNoTui'. '--init'
-- must not fall through to the TUI or headless loop (Issue #118).
startupIntent :: CliOptions -> StartupIntent
startupIntent CliOptions{..}
  | optHelp = IntentHelp
  | optVersion = IntentVersion
  | Just cmd <- optExec = IntentExec cmd
  | optInit = IntentInit
  | optNoTui = IntentHeadless
  | otherwise = IntentTui

-- | Decorative startup banners belong to interactive/--no-tui headless
-- runs. '--print' / '-p' is scripted: stdout is only the final answer.
headlessEmitsBanners :: CliOptions -> Bool
headlessEmitsBanners CliOptions{..} = not optPrint

-- | Intermediate turn/tool events are logged unless '--print' / '-p'.
headlessVerbose :: CliOptions -> Bool
headlessVerbose CliOptions{..} = not optPrint

-- | Format the agent result for '--print' / '-p' stdout.
formatPrintResult :: OutputFormat -> AgentResult -> Text
formatPrintResult fmt result = case fmt of
  OutputText -> renderRunOutcome (runOutcome result Nothing)
  OutputJson ->
    TE.decodeUtf8 . LBS.toStrict . Aeson.encode $ case result of
      AgentCompleted ans ->
        Aeson.object ["answer" .= ans]
      AgentMaxTurnsReached turns ->
        Aeson.object
          [ "error" .= ("max_turns" :: Text)
          , "turns" .= turns
          ]
      AgentBudgetExceeded spent budget ->
        Aeson.object
          [ "error" .= ("max_budget" :: Text)
          , "spent" .= spent
          , "budget" .= budget
          ]
      AgentFailed err ->
        Aeson.object ["error" .= err]

-- | Plain-text description of a run outcome. Success renders the answer
-- itself; every other outcome renders the reason the run did not succeed.
renderRunOutcome :: RunOutcome -> Text
renderRunOutcome = \case
  RunSucceeded ans -> ans
  RunStopped (StopMaxTurns turns) ->
    T.pack ("Agent reached maximum turn limit of " <> show turns <> ".")
  RunStopped (StopBudget spent budget) ->
    "Agent reached the spending budget of "
      <> formatUsd budget
      <> " (spent "
      <> formatUsd spent
      <> ")."
  RunFailed (AgentError err)    -> err
  RunFailed (GoalNotMet reason) -> "Goal not met: " <> reason

-- | Check if a headless goal execution completed successfully (goal was achieved and agent did not fail).
isHeadlessGoalSuccess :: AgentResult -> GoalState -> Bool
isHeadlessGoalSuccess result gs = case runOutcome result (Just gs) of
  RunSucceeded _ -> True
  _              -> False

-- | Determine the process exit code for a headless run, taking goal state into account if present.
resolveHeadlessExitCode :: AgentResult -> Maybe GoalState -> ExitCode
resolveHeadlessExitCode result mGs = case runOutcome result mGs of
  RunSucceeded _ -> ExitSuccess
  _              -> ExitFailure 1

-- | Why a goal run fell short: the evaluator's last reason, else the
-- reason the agent loop stopped.
goalShortfallReason :: GoalState -> AgentResult -> Text
goalShortfallReason gs result = case gsLastReason gs of
  Just r | not (T.null (T.strip r)) -> r
  _ -> case result of
    AgentFailed err -> err
    AgentMaxTurnsReached n -> "maximum turn limit reached (" <> T.pack (show n) <> ")"
    AgentBudgetExceeded spent budget ->
      "spending budget exceeded (" <> formatUsd spent <> " spent of " <> formatUsd budget <> ")"
    AgentCompleted _ -> "condition not satisfied"

-- | Formats the final outcome message for a headless goal run.
formatHeadlessGoalOutcome :: GoalState -> AgentResult -> Text
formatHeadlessGoalOutcome gs result =
  case gsStatus gs of
    GoalAchieved -> "Task completed."
    _            -> "Goal not met: " <> goalShortfallReason gs result

-- | Format the goal result for '--print' / '-p' stdout.
formatPrintGoalResult :: OutputFormat -> GoalState -> AgentResult -> Text
formatPrintGoalResult fmt gs result = case fmt of
  OutputText -> renderRunOutcome (runOutcome result (Just gs))
  OutputJson ->
    TE.decodeUtf8 . LBS.toStrict . Aeson.encode $
      let statusText = goalStatusName (gsStatus gs)
          baseFields =
            [ "status"      .= statusText
            , "goal_status" .= statusText
            ]
      in case gsStatus gs of
        GoalAchieved -> case result of
          AgentCompleted ans ->
            Aeson.object (("answer" .= ans) : baseFields)
          AgentMaxTurnsReached turns ->
            Aeson.object
              ( [ "error" .= ("max_turns" :: Text)
                , "turns" .= turns
                ]
                ++ baseFields
              )
          AgentBudgetExceeded spent budget ->
            Aeson.object
              ( [ "error" .= ("max_budget" :: Text)
                , "spent" .= spent
                , "budget" .= budget
                ]
                ++ baseFields
              )
          AgentFailed err ->
            Aeson.object (("error" .= err) : baseFields)
        _ ->
          let outcome = formatHeadlessGoalOutcome gs result
              errReason = goalShortfallReason gs result
              extraFields = case result of
                AgentCompleted ans | not (T.null ans) -> ["answer" .= ans]
                AgentMaxTurnsReached n -> ["turns" .= n]
                AgentBudgetExceeded spent budget -> ["spent" .= spent, "budget" .= budget]
                AgentFailed err -> ["failure_error" .= err]
                _ -> []
          in Aeson.object
            ( [ "error"   .= outcome
              , "reason"  .= errReason
              ]
              ++ baseFields
              ++ extraFields
            )

-- | One documented command-line option. 'cliFlags' sits beside
-- 'parseCliArgs' so the help text and the parser are kept in step; the test
-- suite checks each direction (Issue #153).
data CliFlag = CliFlag
  { cliFlagNames   :: ![String]
  , cliFlagMetavar :: !(Maybe String)
  , cliFlagSummary :: !String
  } deriving (Show, Eq)

-- | Every option 'parseCliArgs' accepts, in help-text order.
cliFlags :: [CliFlag]
cliFlags =
  [ CliFlag ["-h", "--help"] Nothing "Show this help and exit"
  , CliFlag ["-v", "--version"] Nothing "Print the version and exit"
  , CliFlag ["-m", "--model"] (Just "MODEL") "Model identifier to request, passed unchanged (overrides .env)"
  , CliFlag ["--provider"] (Just "PROVIDER")
      "Inference provider: openrouter (default), openai-compatible, chatgpt, antigravity, or xai"
  , CliFlag ["--base-url"] (Just "URL")
      "Inference API root, e.g. http://localhost:8080/v1 (/chat/completions is appended)"
  , CliFlag ["--extended"] Nothing "Use the full tool set and include project instructions (Hach-owned tools only)"
  , CliFlag ["--slimline"] Nothing "Alias for the default Bash-only tool set; read project instructions on demand"
  , CliFlag ["--mouse"] Nothing "Enable TUI mouse controls for wheel and click"
  , CliFlag ["--no-mouse"] Nothing "Use native terminal text selection (default)"
  , CliFlag ["--no-tui"] Nothing "Run the agent headless instead of the terminal UI"
  , CliFlag ["-p", "--print"] Nothing "Run headless and print only the final answer"
  , CliFlag ["--output-format"] (Just "text|json") "Format of the --print answer (default: text)"
  , CliFlag ["-c", "--continue"] Nothing "Continue the most recent session in this workspace"
  , CliFlag ["-r", "--resume"] Nothing "Resume the most recent session in this workspace"
  , CliFlag ["--session-id"] (Just "ID") "Resume the session with this ID"
  , CliFlag ["--effort"] (Just "LEVEL") "Session reasoning effort (overrides effort_level; auto omits the field)"
  , CliFlag ["--max-turns"] (Just "N") "Stop the agent after N turns"
  , CliFlag ["--max-budget-usd"] (Just "USD") "Stop the agent after spending this many US dollars"
  , CliFlag ["--autocompact"] (Just "TOKENS") "Compact conversation history at this token threshold (e.g. 150k)"
  , CliFlag ["--usage-log"] (Just "PATH") "Append per-request token and cache telemetry JSONL to PATH"
  , CliFlag ["--append-system-prompt"] (Just "TEXT") "Append TEXT to the system prompt"
  , CliFlag ["--add-dir"] (Just "DIR") "Add a working directory tools may reach (repeatable)"
  , CliFlag ["-w", "--worktree"] (Just "NAME") "Work in the git worktree NAME, creating it if needed"
  , CliFlag ["--init"] Nothing "Create a CLAUDE.md guidelines template and exit"
  , CliFlag ["--exec"] (Just "CMD")
      "Run the shell command CMD in the workspace and exit (stopped after --exec-timeout)"
  , CliFlag ["--exec-timeout"] (Just "SECONDS")
      ( "Stop --exec CMD after SECONDS seconds (default "
          ++ show defaultExecTimeoutSeconds ++ ", max " ++ show maxExecTimeoutSeconds ++ ")" )
  , CliFlag ["--permission-mode"] (Just "MODE")
      "default, acceptEdits, plan, auto, dontAsk or bypassPermissions"
  , CliFlag ["--dangerously-skip-permissions"] Nothing "Skip all permission prompts"
  , CliFlag ["--"] Nothing "Treat every remaining argument as prompt text"
  ]

-- | Full '--help' output: a usage line and one aligned row per 'CliFlag'.
cliHelpText :: String
cliHelpText = unlines $
  [ "Usage: hach [options] [task prompt...]"
  , "       hach goal {trust|untrust}"
  , ""
  , "Options:"
  ] ++ map row cliFlags ++
  [ ""
  , "Update: hach update"
  , "Sign out: hach auth logout {openrouter|chatgpt|antigravity|xai}"
  , "OpenRouter: hach auth login openrouter"
  , "ChatGPT plan: hach auth login chatgpt; hach auth models chatgpt"
  , "  Use --provider chatgpt --model SLUG. Manage usage: https://chatgpt.com/settings/usage"
  , "Grok Build: hach auth login xai; hach auth models xai"
  , "  Use --provider xai [--model ID]. Grok runs tools. Hach cannot enforce permission rules or hooks."
  , "Antigravity (Google AI subscription): hach auth login antigravity; hach auth models antigravity"
  , "  Use --provider antigravity [--model ID]. Runs tools via Antigravity (agy)."
  , ""
  , "Workspace /goal approval:"
  , "  hach goal trust    Save approval for the current directory after reviewing it."
  , "  hach goal untrust  Remove saved approval for the current directory."
  , "  Saved approval applies only to this directory. Restart with your usual launch command."
  , ""
  , "Inference (each setting: flag > process environment > .env > settings.json):"
  , "  Effort    --effort LEVEL overrides effort_level for this session; default medium."
  , "  Provider  --provider, HACH_PROVIDER, or llm_provider; openrouter by default."
  , "  openrouter         saved login or OPENROUTER_API_KEY, model OPENROUTER_MODEL;"
  , "                     API root --base-url, else https://openrouter.ai/api/v1."
  , "  openai-compatible  key OPENAI_API_KEY (optional), model OPENAI_MODEL;"
  , "                     API root --base-url, OPENAI_BASE_URL, or llm_base_url,"
  , "                     else https://api.openai.com/v1."
  , "  The API root ends before /chat/completions, which Hach appends."
  , "  Keys and models never carry over from one provider to the other."
  ]
  where
    label CliFlag{..} =
      intercalate ", " cliFlagNames ++ maybe "" (' ' :) cliFlagMetavar
    width = maximum (map (length . label) cliFlags)
    row flag = "  " ++ padRight width (label flag) ++ "  " ++ cliFlagSummary flag
    padRight n s = s ++ replicate (n - length s) ' '

-- | A value that is really the next option: any long flag, or one of the
-- documented short flags.
isFlagLike :: String -> Bool
isFlagLike val = "--" `isPrefixOf` val || val `elem` concatMap cliFlagNames cliFlags

-- | Usage shown after an argument error.
cliUsageHint :: String
cliUsageHint = "Usage: hach [options] [task prompt...]\nRun 'hach --help' to list every option."

data CapabilityCheck = CapabilityCheck
  { ccSupported :: !(ProviderCapabilities -> Bool)
  , ccActive    :: !(CliOptions -> Settings -> Bool)
  , ccMessage   :: !(String -> String)
  }

providerCapabilityChecks :: [CapabilityCheck]
providerCapabilityChecks =
  [ CapabilityCheck pcSupportsCustomBaseUrl (\o _ -> isJust (optBaseUrl o))
      (\r -> "--base-url cannot be used with " <> r <> ".")
  , CapabilityCheck pcSupportsMaxBudgetUsd (\o _ -> isJust (optMaxBudgetUsd o))
      (\r -> "--max-budget-usd is not supported when " <> r <> " runs.")
  , CapabilityCheck pcSupportsMaxBudgetUsd (\_ s -> isJust (setMaxBudgetUsd s))
      (\r -> "settings max_budget_usd is not supported when " <> r <> " runs.")
  , CapabilityCheck pcSupportsCompaction (\o _ -> isJust (optAutoCompactLimit o))
      (\r -> "--autocompact is not supported; context compaction is managed by " <> r <> ".")
  , CapabilityCheck pcSupportsCompaction (\_ s -> isJust (setAutoCompactLimit s))
      (\r -> "settings auto_compact_limit is not supported; context compaction is managed by " <> r <> ".")
  , CapabilityCheck ((== HachOwnedTools) . pcToolOwner) (\o _ -> isJust (optUsageLog o))
      (\r -> "--usage-log is not supported when " <> r <> " runs tools.")
  , CapabilityCheck ((== HachOwnedTools) . pcToolOwner) (\_ s -> isJust (setUsageLog s))
      (\r -> "settings usage_log is not supported when " <> r <> " runs tools.")
  , CapabilityCheck pcSupportsToolProfiles (\o _ -> isJust (optToolProfile o))
      (\r -> "--extended and --slimline are not supported when " <> r <> " owns tools.")
  , CapabilityCheck pcSupportsAppendSystemPrompt (\o _ -> isJust (optAppendSystemPrompt o))
      (\r -> "--append-system-prompt is not supported when " <> r <> " owns the session prompt.")
  , CapabilityCheck pcSupportsAddDir (\o _ -> not (null (optAddDir o)))
      (\r -> "--add-dir is not supported when " <> r <> " runs tools.")
  , CapabilityCheck pcSupportsAddDir (\_ s -> not (null (setWorkingDirs s)))
      (\r -> "settings working_directories is not supported when " <> r <> " runs tools.")
  , CapabilityCheck pcSupportsMaxTurns (\o _ -> isJust (optMaxTurns o))
      (\r -> "--max-turns is not supported when " <> r <> " runs tools.")
  , CapabilityCheck pcSupportsEffortLevel (\o _ -> isJust (optEffort o))
      (\r -> "--effort is not supported when " <> r <> " runs.")
  , CapabilityCheck pcSupportsEffortLevel (\_ s -> isJust (setEffortLevel s))
      (\r -> "settings effort_level is not supported when " <> r <> " runs.")
  , CapabilityCheck pcSupportsHachPermissions (\o _ -> optPermissionMode o == Just ModePlan)
      (\r -> "--permission-mode plan is not supported when " <> r <> " runs tools.")
  , CapabilityCheck pcSupportsHachPermissions (\_ s -> setPermissionMode s == Just ModePlan)
      (\r -> "settings permission_mode=\"plan\" is not supported when " <> r <> " runs tools.")
  , CapabilityCheck pcSupportsHachPermissions (\_ s -> not (null (setPermissionRules s)))
      (\r -> "Configured permission_rules are not supported when " <> r <> " runs tools.")
  , CapabilityCheck pcSupportsHachPermissions (\_ s -> not (all null (Map.elems (setHooks s))))
      (\r -> "Configured hooks are not supported when " <> r <> " runs tools.")
  ]

capabilityRunnerLabel :: ProviderCapabilities -> String
capabilityRunnerLabel caps = case pcToolOwner caps of
  ExternalAgentTools agent -> T.unpack (externalAgentRunnerLabel agent)
  HachOwnedTools -> "this provider"

runCapabilityCheck :: ProviderCapabilities -> CliOptions -> Settings -> CapabilityCheck -> Either String ()
runCapabilityCheck caps opts settings CapabilityCheck{..}
  | not (ccSupported caps) && ccActive opts settings = Left (ccMessage (capabilityRunnerLabel caps))
  | otherwise = Right ()

-- | Reject CLI flags and settings that the active provider's capability model
-- cannot enforce so unsupported Hach-owned features fail closed.
validateProviderOptions :: ProviderCapabilities -> CliOptions -> Settings -> Either String ()
validateProviderOptions caps opts settings =
  traverse_ (runCapabilityCheck caps opts settings) providerCapabilityChecks

data FlagValueForm = SeparateValue !String | EqualsValue !String

flagSpelling :: FlagValueForm -> String
flagSpelling (SeparateValue flag) = flag
flagSpelling (EqualsValue flag) = flag ++ "="

data FlagHandler
  = ShortCircuitFlag !(CliOptions -> CliOptions)
  | SwitchFlag !(CliOptions -> CliOptions)
  | ValueFlag !(FlagValueForm -> String -> CliOptions -> Either String CliOptions)

data CliParseStep
  = ParseContinue ![String] !CliOptions ![String]
  | ParseDone !CliOptions

isBlankString :: String -> Bool
isBlankString = all isSpace

nonEmptyTextFlag :: Bool -> (Text -> CliOptions -> CliOptions) -> FlagHandler
nonEmptyTextFlag rejectFlagLike setter = ValueFlag $ \form val opts ->
  if isBlankString val
    then Left (flagSpelling form ++ " requires a non-empty argument")
    else case form of
      SeparateValue flag | rejectFlagLike && isFlagLike val ->
        Left (flag ++ " requires a non-flag argument")
      _ -> Right (setter (T.strip (T.pack val)) opts)

rawValueFlag :: (String -> CliOptions -> CliOptions) -> FlagHandler
rawValueFlag setter = ValueFlag $ \_ val opts -> Right (setter val opts)

parsedValueFlag
  :: (String -> Maybe a)
  -> (FlagValueForm -> String -> String)
  -> (a -> CliOptions -> CliOptions)
  -> FlagHandler
parsedValueFlag parseVal mkErr setter = ValueFlag $ \form val opts ->
  case parseVal val of
    Just parsed -> Right (setter parsed opts)
    Nothing -> Left (mkErr form val)

parseEffortFlag :: FlagValueForm -> String -> CliOptions -> Either String CliOptions
parseEffortFlag (SeparateValue _) val _ | isFlagLike val =
  Left "--effort requires a non-flag argument"
parseEffortFlag _ val opts
  | isBlankString val = Left "--effort requires a non-empty argument"
  | otherwise = case parseSessionEffortLevel (T.pack val) of
      Right effort -> Right opts { optEffort = Just effort }
      Left err -> Left ("--effort: " ++ err)

execTimeoutError :: String
execTimeoutError =
  "--exec-timeout requires a whole number of seconds from 1 to "
    ++ show maxExecTimeoutSeconds

autoCompactError :: String
autoCompactError =
  "--autocompact requires 1 to "
    ++ show (maxBound :: Int)
    ++ " tokens (optional k or m suffix)"

cliFlagHandlers :: Map.Map String FlagHandler
cliFlagHandlers = Map.fromList $ concatMap expand
  [ (["--help", "-h"], ShortCircuitFlag (\o -> o { optHelp = True }))
  , (["--slimline"], SwitchFlag (\o -> o { optToolProfile = Just Slimline }))
  , (["--extended"], SwitchFlag (\o -> o { optToolProfile = Just StandardTools }))
  , (["--no-mouse"], SwitchFlag (\o -> o { optMouse = False }))
  , (["--mouse"], SwitchFlag (\o -> o { optMouse = True }))
  , (["--no-tui"], SwitchFlag (\o -> o { optNoTui = True }))
  , (["--print", "-p"], SwitchFlag (\o -> o { optPrint = True, optNoTui = True }))
  , (["--continue", "-c"], SwitchFlag (\o -> o { optContinue = True }))
  , (["--resume", "-r"], SwitchFlag (\o -> o { optResume = True }))
  , (["--init"], SwitchFlag (\o -> o { optInit = True }))
  , (["--dangerously-skip-permissions"], SwitchFlag (\o -> o { optDangerouslySkipPerms = True }))
  , (["--version", "-v"], SwitchFlag (\o -> o { optVersion = True }))
  , (["--provider"], nonEmptyTextFlag True (\v o -> o { optProvider = Just v }))
  , (["--base-url"], nonEmptyTextFlag True (\v o -> o { optBaseUrl = Just v }))
  , (["--model", "-m"], nonEmptyTextFlag True (\v o -> o { optModel = Just v }))
  , (["--usage-log"], nonEmptyTextFlag True (\v o -> o { optUsageLog = Just (T.unpack v) }))
  , (["--session-id"], nonEmptyTextFlag False (\v o -> o { optSessionId = Just v }))
  , (["--worktree", "-w"], nonEmptyTextFlag False (\v o -> o { optWorktree = Just v }))
  , (["--effort"], ValueFlag parseEffortFlag)
  , (["--output-format"], parsedValueFlag parseOutputFormat (\_ v -> "Invalid output format: " ++ v) (\fmt o -> o { optOutputFormat = fmt }))
  , (["--max-turns"], parsedValueFlag parseMaxTurns (\f _ -> flagSpelling f ++ " requires a positive integer") (\n o -> o { optMaxTurns = Just n }))
  , (["--autocompact"], parsedValueFlag parseAutoCompactLimit (\_ _ -> autoCompactError) (\n o -> o { optAutoCompactLimit = Just n }))
  , (["--max-budget-usd"], parsedValueFlag (readMaybe >=> finiteNonNegativeUsd) (\f _ -> flagSpelling f ++ " requires a positive number") (\d o -> o { optMaxBudgetUsd = Just d }))
  , (["--append-system-prompt"], rawValueFlag (\v o -> o { optAppendSystemPrompt = Just (T.pack v) }))
  , (["--add-dir"], rawValueFlag (\v o -> o { optAddDir = optAddDir o ++ [v] }))
  , (["--exec"], rawValueFlag (\v o -> o { optExec = Just (T.pack v), optNoTui = True }))
  , (["--exec-timeout"], parsedValueFlag parseExecTimeout (\_ _ -> execTimeoutError) (\n o -> o { optExecTimeout = Just n }))
  , (["--permission-mode"], parsedValueFlag parsePermMode (\_ v -> "Unknown permission mode: " ++ v) (\m o -> o { optPermissionMode = Just m }))
  ]
  where
    expand (names, handler) = map (, handler) names

finalizeCliArgs :: CliOptions -> [String] -> Either String CliOptions
finalizeCliArgs opts promptWords
  | isJust (optExecTimeout opts), Nothing <- optExec opts, not (optVersion opts) =
      Left "--exec-timeout only applies to --exec"
  | otherwise = Right opts { optPrompt = nonEmptyPrompt promptWords }

nonEmptyPrompt :: [String] -> Maybe Text
nonEmptyPrompt ws =
  let raw = T.strip (T.pack (unwords ws))
  in if T.null raw then Nothing else Just raw

applySeparateFlag
  :: String
  -> (FlagValueForm -> String -> CliOptions -> Either String CliOptions)
  -> [String]
  -> CliOptions
  -> [String]
  -> Either String CliParseStep
applySeparateFlag flag _ [] _ _ = Left (flag ++ " requires an argument")
applySeparateFlag flag parseVal (val : rest) opts promptWords =
  (\nextOpts -> ParseContinue rest nextOpts promptWords) <$> parseVal (SeparateValue flag) val opts

stepNonExactArg :: String -> [String] -> CliOptions -> [String] -> Either String CliParseStep
stepNonExactArg arg rest opts promptWords =
  case break (== '=') arg of
    (flag, '=' : val)
      | Just (ValueFlag parseVal) <- Map.lookup flag cliFlagHandlers ->
          (\nextOpts -> ParseContinue rest nextOpts promptWords) <$> parseVal (EqualsValue flag) val opts
    _
      | "-" `isPrefixOf` arg && arg /= "-" -> Left ("Unknown flag: " ++ arg)
      | otherwise -> Right (ParseContinue rest opts (promptWords ++ [arg]))

stepCliArg :: String -> [String] -> CliOptions -> [String] -> Either String CliParseStep
stepCliArg arg rest opts promptWords =
  case Map.lookup arg cliFlagHandlers of
    Just (ShortCircuitFlag f) -> Right (ParseDone (f opts))
    Just (SwitchFlag f) -> Right (ParseContinue rest (f opts) promptWords)
    Just (ValueFlag parseVal) -> applySeparateFlag arg parseVal rest opts promptWords
    Nothing -> stepNonExactArg arg rest opts promptWords

-- | Parse command line arguments into 'CliOptions'.
parseCliArgs :: [String] -> Either String CliOptions
parseCliArgs initialArgs = loop initialArgs defaultCliOptions []
  where
    loop [] opts promptWords = finalizeCliArgs opts promptWords
    loop ("--" : rest) opts promptWords = finalizeCliArgs opts (promptWords ++ rest)
    loop (arg : rest) opts promptWords =
      stepCliArg arg rest opts promptWords >>= \case
        ParseDone finalOpts -> Right finalOpts
        ParseContinue nextArgs nextOpts nextPrompt -> loop nextArgs nextOpts nextPrompt
