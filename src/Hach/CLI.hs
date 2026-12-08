{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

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
import Control.Monad (when)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import System.Exit (ExitCode(..))
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isDigit, isSpace, ord, toLower)
import Data.List (intercalate, isPrefixOf, stripPrefix)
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

parseAutoCompactLimit :: String -> Maybe Int
parseAutoCompactLimit = digits 0
  where
    digits !n (c : rest)
      | c >= '0' && c <= '9' =
          let digit = ord c - ord '0'
          in if n <= (maxBound - digit) `quot` 10
               then digits (n * 10 + digit) rest
               else Nothing
    digits n suffix = case suffix of
      ""  -> scale n 1
      "k" -> scale n 1000
      "K" -> scale n 1000
      "m" -> scale n 1000000
      "M" -> scale n 1000000
      _   -> Nothing

    scale n factor
      | n > 0 && n <= maxBound `quot` factor = Just (n * factor)
      | otherwise = Nothing

-- | Parse output format string.
parseOutputFormat :: String -> Maybe OutputFormat
parseOutputFormat s = case map toLower s of
  "json" -> Just OutputJson
  "text" -> Just OutputText
  _      -> Nothing

-- | Parse permission mode from string.
parsePermMode :: String -> Maybe PermissionMode
parsePermMode s = case map toLower s of
  "default"            -> Just ModeDefault
  "acceptedits"        -> Just ModeAcceptEdits
  "accept_edits"       -> Just ModeAcceptEdits
  "accept-edits"       -> Just ModeAcceptEdits
  "plan"               -> Just ModePlan
  "auto"               -> Just ModeAuto
  "dontask"            -> Just ModeDontAsk
  "dont_ask"           -> Just ModeDontAsk
  "dont-ask"           -> Just ModeDontAsk
  "bypasspermissions"  -> Just ModeBypassPermissions
  "bypass_permissions" -> Just ModeBypassPermissions
  "bypass-permissions" -> Just ModeBypassPermissions
  _                    -> Nothing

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

-- | Reject CLI flags and settings that the active provider's capability model
-- cannot enforce so unsupported Hach-owned features fail closed.
validateProviderOptions :: ProviderCapabilities -> CliOptions -> Settings -> Either String ()
validateProviderOptions ProviderCapabilities{..} CliOptions{..} Settings{..} = do
  rejectIf (not pcSupportsCustomBaseUrl && isJust optBaseUrl) $
    "--base-url cannot be used with " <> runnerLabel <> "."
  rejectIf (not pcSupportsMaxBudgetUsd && isJust optMaxBudgetUsd) $
    "--max-budget-usd is not supported when " <> runnerLabel <> " runs."
  rejectIf (not pcSupportsMaxBudgetUsd && isJust setMaxBudgetUsd) $
    "settings max_budget_usd is not supported when " <> runnerLabel <> " runs."
  rejectIf (not pcSupportsCompaction && isJust optAutoCompactLimit) $
    "--autocompact is not supported; context compaction is managed by " <> runnerLabel <> "."
  rejectIf (not pcSupportsCompaction && isJust setAutoCompactLimit) $
    "settings auto_compact_limit is not supported; context compaction is managed by " <> runnerLabel <> "."
  rejectIf (pcToolOwner /= HachOwnedTools && isJust optUsageLog) $
    "--usage-log is not supported when " <> runnerLabel <> " runs tools."
  rejectIf (pcToolOwner /= HachOwnedTools && isJust setUsageLog) $
    "settings usage_log is not supported when " <> runnerLabel <> " runs tools."
  rejectIf (not pcSupportsToolProfiles && isJust optToolProfile) $
    "--extended and --slimline are not supported when " <> runnerLabel <> " owns tools."
  rejectIf (not pcSupportsAppendSystemPrompt && isJust optAppendSystemPrompt) $
    "--append-system-prompt is not supported when " <> runnerLabel <> " owns the session prompt."
  rejectIf (not pcSupportsAddDir && not (null optAddDir)) $
    "--add-dir is not supported when " <> runnerLabel <> " runs tools."
  rejectIf (not pcSupportsAddDir && not (null setWorkingDirs)) $
    "settings working_directories is not supported when " <> runnerLabel <> " runs tools."
  rejectIf (not pcSupportsMaxTurns && isJust optMaxTurns) $
    "--max-turns is not supported when " <> runnerLabel <> " runs tools."
  rejectIf (not pcSupportsEffortLevel && isJust optEffort) $
    "--effort is not supported when " <> runnerLabel <> " runs."
  rejectIf (not pcSupportsEffortLevel && isJust setEffortLevel) $
    "settings effort_level is not supported when " <> runnerLabel <> " runs."
  when (not pcSupportsHachPermissions) $ do
    rejectIf (optPermissionMode == Just ModePlan) $
      "--permission-mode plan is not supported when " <> runnerLabel <> " runs tools."
    rejectIf (setPermissionMode == Just ModePlan) $
      "settings permission_mode=\"plan\" is not supported when " <> runnerLabel <> " runs tools."
    rejectIf (not (null setPermissionRules)) $
      "Configured permission_rules are not supported when " <> runnerLabel <> " runs tools."
    rejectIf (any (not . null) (Map.elems setHooks)) $
      "Configured hooks are not supported when " <> runnerLabel <> " runs tools."
  where
    runnerLabel = case pcToolOwner of
      ExternalAgentTools agent -> T.unpack (externalAgentRunnerLabel agent)
      HachOwnedTools -> "this provider"
    rejectIf cond msg = if cond then Left msg else Right ()

-- | Parse command line arguments into 'CliOptions'.
parseCliArgs :: [String] -> Either String CliOptions
parseCliArgs args = go args defaultCliOptions []
  where
    -- Flags that take one free-text value in either the separate or the
    -- @--flag=value@ form. Their values are validated during configuration
    -- resolution, so a local-only intent such as @--version@ still works.
    textValueFlags =
      [ ("--provider", \v o -> o { optProvider = Just v })
      , ("--base-url", \v o -> o { optBaseUrl = Just v })
      ]

    execTimeoutError =
      "--exec-timeout requires a whole number of seconds from 1 to "
        ++ show maxExecTimeoutSeconds

    setAutoCompact val rest opts promptWords =
      case parseAutoCompactLimit val of
        Just limit -> go rest opts { optAutoCompactLimit = Just limit } promptWords
        Nothing -> Left ("--autocompact requires 1 to " ++ show (maxBound :: Int) ++ " tokens (optional k or m suffix)")

    setEffort val rest opts promptWords =
      if null (dropWhile isSpace val)
        then Left "--effort requires a non-empty argument"
        else case parseSessionEffortLevel (T.pack val) of
          Right effort -> go rest opts { optEffort = Just effort } promptWords
          Left err -> Left ("--effort: " ++ err)

    -- '--version' is local-only, so a stray '--exec-timeout' does not block it.
    go [] opts _
      | Just _ <- optExecTimeout opts
      , Nothing <- optExec opts
      , not (optVersion opts) =
          Left "--exec-timeout only applies to --exec"
    go [] opts promptWords =
      let mPrompt = case promptWords of
            [] -> Nothing
            ws ->
              let raw = T.strip (T.pack (unwords ws))
              in if T.null raw then Nothing else Just raw
      in Right opts { optPrompt = mPrompt }

    go ("--" : rest) opts promptWords =
      go [] opts (promptWords ++ rest)

    -- '--help' short-circuits: whatever follows cannot turn it into an error.
    go (arg : _) opts _
      | arg `elem` ["--help", "-h"] = Right opts { optHelp = True }

    go ("--slimline" : rest) opts promptWords =
      go rest opts { optToolProfile = Just Slimline } promptWords
    go ("--extended" : rest) opts promptWords =
      go rest opts { optToolProfile = Just StandardTools } promptWords
    go ("--no-mouse" : rest) opts promptWords =
      go rest opts { optMouse = False } promptWords
    go ("--mouse" : rest) opts promptWords =
      go rest opts { optMouse = True } promptWords
    go ("--no-tui" : rest) opts promptWords =
      go rest opts { optNoTui = True } promptWords

    go ("--print" : rest) opts promptWords =
      go rest opts { optPrint = True, optNoTui = True } promptWords
    go ("-p" : rest) opts promptWords =
      go rest opts { optPrint = True, optNoTui = True } promptWords

    go ("--continue" : rest) opts promptWords =
      go rest opts { optContinue = True } promptWords
    go ("-c" : rest) opts promptWords =
      go rest opts { optContinue = True } promptWords

    go ("--resume" : rest) opts promptWords =
      go rest opts { optResume = True } promptWords
    go ("-r" : rest) opts promptWords =
      go rest opts { optResume = True } promptWords

    go ("--init" : rest) opts promptWords =
      go rest opts { optInit = True } promptWords

    go ("--dangerously-skip-permissions" : rest) opts promptWords =
      go rest opts { optDangerouslySkipPerms = True } promptWords

    go ("--version" : rest) opts promptWords =
      go rest opts { optVersion = True } promptWords
    go ("-v" : rest) opts promptWords =
      go rest opts { optVersion = True } promptWords

    go (arg : rest) opts promptWords
      | Just setter <- lookup arg textValueFlags =
          case rest of
            (val : rest')
              | null (dropWhile isSpace val) -> Left (arg ++ " requires a non-empty argument")
              | isFlagLike val -> Left (arg ++ " requires a non-flag argument")
              | otherwise -> go rest' (setter (T.strip (T.pack val)) opts) promptWords
            [] -> Left (arg ++ " requires an argument")

      | (flag, '=' : val) <- break (== '=') arg
      , Just setter <- lookup flag textValueFlags =
          if null (dropWhile isSpace val)
            then Left (flag ++ "= requires a non-empty argument")
            else go rest (setter (T.strip (T.pack val)) opts) promptWords

      | arg `elem` ["--model", "-m"] =
          case rest of
            (val : rest')
              | null (dropWhile isSpace val) -> Left (arg ++ " requires a non-empty argument")
              | isFlagLike val -> Left (arg ++ " requires a non-flag argument")
              | otherwise ->
                  go rest' opts { optModel = Just (T.strip (T.pack val)) } promptWords
            [] -> Left (arg ++ " requires an argument")

      | Just val <- stripPrefix "--model=" arg =
          if null (dropWhile isSpace val)
            then Left "--model= requires a non-empty argument"
            else go rest opts { optModel = Just (T.strip (T.pack val)) } promptWords

      | Just val <- stripPrefix "-m=" arg =
          if null (dropWhile isSpace val)
            then Left "-m= requires a non-empty argument"
            else go rest opts { optModel = Just (T.strip (T.pack val)) } promptWords

      | arg == "--output-format" =
          case rest of
            (val : rest') -> case parseOutputFormat val of
              Just fmt -> go rest' opts { optOutputFormat = fmt } promptWords
              Nothing  -> Left ("Invalid output format: " ++ val)
            [] -> Left "--output-format requires an argument"

      | Just val <- stripPrefix "--output-format=" arg =
          case parseOutputFormat val of
            Just fmt -> go rest opts { optOutputFormat = fmt } promptWords
            Nothing  -> Left ("Invalid output format: " ++ val)

      | arg == "--effort" =
          case rest of
            [] -> Left "--effort requires an argument"
            (val : rest')
              | isFlagLike val -> Left "--effort requires a non-flag argument"
              | otherwise -> setEffort val rest' opts promptWords

      | Just val <- stripPrefix "--effort=" arg =
          setEffort val rest opts promptWords

      | arg == "--session-id" =
          case rest of
            (val : rest')
              | not (null (dropWhile isSpace val)) ->
                  go rest' opts { optSessionId = Just (T.strip (T.pack val)) } promptWords
              | otherwise -> Left "--session-id requires a non-empty argument"
            [] -> Left "--session-id requires an argument"

      | Just val <- stripPrefix "--session-id=" arg =
          if null (dropWhile isSpace val)
            then Left "--session-id= requires a non-empty argument"
            else go rest opts { optSessionId = Just (T.strip (T.pack val)) } promptWords

      | arg == "--max-turns" =
          case rest of
            (val : rest') -> case parseMaxTurns val of
              Just n  -> go rest' opts { optMaxTurns = Just n } promptWords
              Nothing -> Left "--max-turns requires a positive integer"
            [] -> Left "--max-turns requires an argument"

      | Just val <- stripPrefix "--max-turns=" arg =
          case parseMaxTurns val of
            Just n  -> go rest opts { optMaxTurns = Just n } promptWords
            Nothing -> Left "--max-turns= requires a positive integer"

      | arg == "--autocompact" =
          case rest of
            (val : rest') -> setAutoCompact val rest' opts promptWords
            [] -> Left "--autocompact requires an argument"

      | Just val <- stripPrefix "--autocompact=" arg =
          setAutoCompact val rest opts promptWords

      | arg == "--usage-log" =
          case rest of
            (val : rest')
              | null (dropWhile isSpace val) -> Left "--usage-log requires a non-empty argument"
              | isFlagLike val -> Left "--usage-log requires a non-flag argument"
              | otherwise ->
                  go rest' opts { optUsageLog = Just (T.unpack (T.strip (T.pack val))) } promptWords
            [] -> Left "--usage-log requires an argument"

      | Just val <- stripPrefix "--usage-log=" arg =
          if null (dropWhile isSpace val)
            then Left "--usage-log= requires a non-empty argument"
            else go rest opts { optUsageLog = Just (T.unpack (T.strip (T.pack val))) } promptWords

      | arg == "--max-budget-usd" =
          case rest of
            (val : rest') -> case readMaybe val >>= finiteNonNegativeUsd of
              Just d  -> go rest' opts { optMaxBudgetUsd = Just d } promptWords
              Nothing -> Left "--max-budget-usd requires a positive number"
            [] -> Left "--max-budget-usd requires an argument"

      | Just val <- stripPrefix "--max-budget-usd=" arg =
          case readMaybe val >>= finiteNonNegativeUsd of
            Just d  -> go rest opts { optMaxBudgetUsd = Just d } promptWords
            Nothing -> Left "--max-budget-usd= requires a positive number"

      | arg == "--append-system-prompt" =
          case rest of
            (val : rest') -> go rest' opts { optAppendSystemPrompt = Just (T.pack val) } promptWords
            []            -> Left "--append-system-prompt requires an argument"

      | Just val <- stripPrefix "--append-system-prompt=" arg =
          go rest opts { optAppendSystemPrompt = Just (T.pack val) } promptWords

      | arg == "--add-dir" =
          case rest of
            (val : rest') -> go rest' opts { optAddDir = optAddDir opts ++ [val] } promptWords
            []            -> Left "--add-dir requires an argument"

      | Just val <- stripPrefix "--add-dir=" arg =
          go rest opts { optAddDir = optAddDir opts ++ [val] } promptWords

      | arg `elem` ["--worktree", "-w"] =
          case rest of
            (val : rest')
              | not (null (dropWhile isSpace val)) ->
                  go rest' opts { optWorktree = Just (T.strip (T.pack val)) } promptWords
              | otherwise -> Left (arg ++ " requires a non-empty argument")
            [] -> Left (arg ++ " requires an argument")

      | Just val <- stripPrefix "--worktree=" arg =
          if null (dropWhile isSpace val)
            then Left "--worktree= requires a non-empty argument"
            else go rest opts { optWorktree = Just (T.strip (T.pack val)) } promptWords

      | Just val <- stripPrefix "-w=" arg =
          if null (dropWhile isSpace val)
            then Left "-w= requires a non-empty argument"
            else go rest opts { optWorktree = Just (T.strip (T.pack val)) } promptWords

      | arg == "--exec" =
          case rest of
            (val : rest') -> go rest' opts { optExec = Just (T.pack val), optNoTui = True } promptWords
            []            -> Left "--exec requires an argument"

      | Just val <- stripPrefix "--exec=" arg =
          go rest opts { optExec = Just (T.pack val), optNoTui = True } promptWords

      | arg == "--exec-timeout" =
          case rest of
            (val : rest') -> case parseExecTimeout val of
              Just n  -> go rest' opts { optExecTimeout = Just n } promptWords
              Nothing -> Left execTimeoutError
            [] -> Left "--exec-timeout requires an argument"

      | Just val <- stripPrefix "--exec-timeout=" arg =
          case parseExecTimeout val of
            Just n  -> go rest opts { optExecTimeout = Just n } promptWords
            Nothing -> Left execTimeoutError

      | arg == "--permission-mode" =
          case rest of
            (val : rest') -> case parsePermMode val of
              Just m  -> go rest' opts { optPermissionMode = Just m } promptWords
              Nothing -> Left ("Unknown permission mode: " ++ val)
            [] -> Left "--permission-mode requires an argument"

      | Just val <- stripPrefix "--permission-mode=" arg =
          case parsePermMode val of
            Just m  -> go rest opts { optPermissionMode = Just m } promptWords
            Nothing -> Left ("Unknown permission mode: " ++ val)

      | "-" `isPrefixOf` arg && arg /= "-" =
          Left ("Unknown flag: " ++ arg)

      | otherwise =
          go rest opts (promptWords ++ [arg])
