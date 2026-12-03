{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.TUI.State
  ( updateTui
  , handleUserKey
  , handleAgentEvent
  , applyProjectInitializationResult
  , applySlashCommandResult
  , activateGoal
  , appendNotice
  , toggleToolExpanded
  , resolveTranscriptScroll
  , shouldAutoScroll
  , isTranscriptAppendingEvent
  ) where

import Hach.Inference (CostPolicy(..))
import Hach.GoalCommand (GoalCommand(..), parseGoalCommand)
import Hach.Memory (ProjectInitializationResult(..))
import Hach.Skills (inputSlashCompletion, parseSkillInvocations, skillName)
import Hach.TUI.Conversation (compactTranscriptHistory)
import Hach.TUI.Types
import Hach.TUI.UI (formatTokens, transcriptTailStart)
import Hach.Types
  ( AgentEvent(..)
  , GoalState(..)
  , Message(..)
  , GoalStatus(..)
  , SessionTokenUsage(..)
  , TokenUsage(..)
  , ToolCall(..)
  , addUsageToSession
  , contextSaturationPercent
  , goalKickoff
  , goalStateAt
  , goalStatusText
  , goalSummaryText
  , initialGoalState
  , initialSessionTokenUsage
  , permissionModeName
  , PermissionMode(..)
  )
import Control.Applicative ((<|>))
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Text.Printf (printf)

-- | Apply the result of the IO-side project initialization action.
applyProjectInitializationResult :: ProjectInitializationResult -> TuiState -> TuiState
applyProjectInitializationResult result state =
  let tell notice = appendNotice notice state
  in case result of
       ProjectInitialized ->
         tell "Initialized CLAUDE.md guidelines template."
       ProjectAlreadyPresent ->
         tell "CLAUDE.md already exists; left it unchanged."
       ProjectInitializationFailed err ->
         let notice = "Error: " <> err
         in (tell notice)
              { tsStatus = StatusError notice
              , tsFocus = FocusInput
              }

-- | Report the outcome of an IO-backed slash command in the transcript.
applySlashCommandResult :: SlashCommandResult -> TuiState -> TuiState
applySlashCommandResult result state = case result of
  DiffResult (Right diff)
    | T.null (T.strip diff) -> tell "Diff: no changes to tracked files against HEAD."
    | otherwise             -> tell ("Diff against HEAD:\n" <> T.stripEnd diff)
  DiffResult (Left err) ->
    tell ("Diff unavailable: " <> err)
  TaskListResult tasks ->
    tell ("Tasks:\n" <> T.stripEnd tasks)
  ClipboardResult (Right chars) ->
    tell ("Copied last response to clipboard (" <> T.pack (show chars) <> " characters).")
  ClipboardResult (Left err) ->
    tell ("Copy failed: " <> err)
  SkillsReloaded catalog ->
    (tell ("Skills reloaded: " <> T.pack (show (Map.size catalog)) <> " available"))
      { tsSkills = catalog }
  where
    tell notice = appendNotice notice state

-- | Text of the most recent non-empty assistant reply, if any.
lastAssistantText :: TuiState -> Maybe T.Text
lastAssistantText = transcriptLastAssistant . tsTranscript

-- | Report the theme named in settings; the TUI has one built-in colour scheme.
themeNotice :: Maybe T.Text -> T.Text
themeNotice = \case
  Just theme -> "Theme: " <> theme <> " (from settings; not applied yet, the TUI always uses its built-in colours)."
  Nothing    -> "Theme: none configured; the TUI uses its built-in colours."

-- | Report which project instructions file reached the system prompt at launch.
memoryNotice :: Maybe FilePath -> T.Text
memoryNotice = \case
  Just file -> "Project memory: " <> T.pack file <> " was loaded into the system prompt at launch."
  Nothing   -> "Project memory: no instructions were inlined at launch."

-- | Pure state reducer for the TUI.
-- Evaluates an incoming 'TuiEvent' against the current 'TuiState',
-- yielding the updated state and any side-effecting 'TuiAction's.
updateTui :: TuiEvent -> TuiState -> (TuiState, [TuiAction])
updateTui event state = case event of
  EvSubmit prompt ->
    handleSubmitPrompt prompt state

  EvUserKey key ->
    handleUserKey key state

  EvHarness agentEv ->
    (handleAgentEvent agentEv (recordBilledUsage agentEv state), [])

  EvConversation messages
    | tsCancelRequested state -> (state, [])
    | otherwise -> (state { tsConversation = messages
                          , tsTranscript = case workerGeneration (tsRunState state) of
                              Just run -> transcriptCommitToolContexts (Just run) (tsTranscript state)
                              Nothing -> tsTranscript state }, [])

  EvWorker runId workerEvent ->
    let current = tsRunState state == RunActive runId
    in case workerEvent of
      WorkerAgent agentEv ->
        let billed = recordBilledUsage agentEv state
        in (if current then applyWorkerEvent agentEv billed else billed, [])
      WorkerCheckpoint messages
        | current, not (tsRunUsesGoal state), GoalGuidanceMsg{} : _ <- reverse messages ->
            (state, [])  -- Keep the preceding answer, not the detached worker's proposed prompt.
        | current -> (state { tsConversation = messages
                            , tsTranscript = transcriptCommitToolContexts (Just runId) (tsTranscript state) }, [])
      WorkerGoalResolved goal history goalEvents
        | current && tsRunUsesGoal state ->
            let resolved = foldl (flip applyWorkerEvent) state (goalEvents ++ [EvGoalUpdated goal])
            in (resolved { tsConversation = history
                         , tsTranscript = transcriptCommitToolContexts (Just runId) (tsTranscript resolved) }, [])
      WorkerFinished messages terminal
        | current -> finishRun runId [] messages terminal state
      WorkerGoalFinished goalEvents messages terminal
        | current -> finishRun runId goalEvents messages terminal state
      _ -> (state, [])

  EvGoalTick -> (state, [])

applyWorkerEvent :: AgentEvent -> TuiState -> TuiState
applyWorkerEvent event state = case event of
  EvGoalUpdated{} | not (tsRunUsesGoal state) -> state
  EvGoalMessage{} | not (tsRunUsesGoal state) -> state
  _ -> handleAgentEvent event state

finishRun :: Int -> [AgentEvent] -> Maybe [Message] -> AgentEvent -> TuiState -> (TuiState, [TuiAction])
finishRun runId goalEvents messages terminal state =
  let reported = foldl (flip applyWorkerEvent) state goalEvents
      ended = handleAgentEvent terminal reported
      finished = ended
        { tsRunState = RunIdle runId
        , tsRunUsesGoal = False
        , tsConversation = fromMaybe (tsConversation state) messages
        , tsTranscript = case messages of
            Just _ -> transcriptCommitToolContexts (Just runId) (tsTranscript ended)
            Nothing -> tsTranscript ended
        }
  in case activeTuiGoal finished of
    Just goal | tsQueuedGoal finished -> startGoalRun (gsCondition goal) finished
    _ -> (finished { tsQueuedGoal = False }, [])

-- | Add a billed request's usage to the session the moment the TUI observes
-- it. This is the only adder of session usage and spend. It runs before the
-- cancel guard because a request is billed even when its run is interrupted
-- or its output is discarded.
recordBilledUsage :: AgentEvent -> TuiState -> TuiState
recordBilledUsage event state = case event of
  EvLLMResponse _ _ (Just u) -> addUsage u False
  EvGoalEvaluationUsage u    -> addUsage u True
  _                          -> state
  where
    addUsage u isEval = state
      { tsDisplayedSessionTokens = addUsageToSession u isEval (tsDisplayedSessionTokens state)
      , tsIncurredSpendUsd       = tsIncurredSpendUsd state + fromMaybe 0 (tuCost u)
      }

-- | Whether the agent harness is currently busy running an inference turn or tool.
isBusy :: TuiStatus -> Bool
isBusy = \case
  StatusThinking               -> True
  StatusRunningTool _          -> True
  StatusAwaitingPermission _   -> True
  _                            -> False

-- | Format a comprehensive cost and token breakdown report.
formatCostReport :: TuiState -> T.Text
formatCostReport state@TuiState{..} =
  let mLimit = tuiModelContextLimit state
      capacityPart = case mLimit of
        Just limit | limit > 0 ->
          let pct = contextSaturationPercent tsContextTokens limit
          in " — " <> formatTokens tsContextTokens <> "/" <> formatTokens limit <> " capacity (" <> T.pack (show pct) <> "%)"
        _ ->
          " — " <> formatTokens tsContextTokens <> "/? capacity"
      contextLine = case tsTokenUsage of
        Just TokenUsage{..} ->
          let cachePart = if tuCachedTokens > 0 then ", " <> formatTokens tuCachedTokens <> " cached" else ""
              costPart = case tuCost of
                Just c  -> ", $" <> T.pack (printf "%.4f" c)
                Nothing -> ""
          in "Tokens: " <> formatTokens tsContextTokens <> " in context window (" <>
             formatTokens tuPromptTokens <> " prompt" <> cachePart <> ", " <>
             formatTokens tuCompletionTokens <> " completion" <> costPart <> ")" <> capacityPart
        Nothing ->
          "Tokens: " <> formatTokens tsContextTokens <> " in context window" <> capacityPart

      stu = tsDisplayedSessionTokens
      cacheSessionPart = if stuCachedTokens stu > 0 then ", " <> formatTokens (stuCachedTokens stu) <> " cached" else ""
      evalSessionPart = if stuEvaluationTokens stu > 0 then ", " <> formatTokens (stuEvaluationTokens stu) <> " goal-eval" else ""
      sessionLine =
        "Session Cumulative: " <> formatTokens (stuTotalTokens stu) <> " tokens (" <>
        formatTokens (stuPromptTokens stu) <> " prompt" <> cacheSessionPart <> ", " <>
        formatTokens (stuCompletionTokens stu) <> " completion" <> evalSessionPart <> ")"

      costLine = case (stuTotalCost stu, tsCostPolicy) of
        (Just c, _) -> "\nReported API Cost: $" <> T.pack (printf "%.4f" c)
        (Nothing, CostReportedOnly) ->
          "\nAPI Cost: not reported by the endpoint (no estimate is made)"
  in contextLine <> "\n" <> sessionLine <> costLine

appendNotice :: T.Text -> TuiState -> TuiState
appendNotice notice state = state { tsTranscript = appendTranscript [TiNotice notice] (tsTranscript state) }

rememberPrompt :: T.Text -> TuiState -> TuiState
rememberPrompt prompt state = state
  { tsInputBuffer = ""
  , tsPromptHistory = tsPromptHistory state ++ [prompt]
  , tsPromptHistoryIndex = Nothing
  , tsPromptDraft = ""
  }

startRun :: [TranscriptItem] -> T.Text -> TuiState -> (TuiState, [TuiAction])
startRun items prompt state =
  ( state { tsRunState = RunActive (generation + 1)
          , tsRunUsesGoal = isJust (activeTuiGoal state)
          , tsQueuedGoal = False
          , tsTranscript = appendTranscript items (transcriptCancelUnresolved (tsTranscript state))
          , tsTranscriptScrollMode = FollowTail
          , tsStatus = StatusThinking
          , tsFocus = FocusTranscript
          , tsCancelRequested = False
          , tsPendingAsk = Nothing
          }
  , [ActionRunAgent prompt]
  )
  where
    generation = case tsRunState state of
      RunIdle n -> n
      RunActive n -> n

workerGeneration :: RunState -> Maybe Int
workerGeneration (RunActive n) = Just n
workerGeneration (RunIdle _) = Nothing

stopRun :: RunState -> RunState
stopRun (RunActive n) = RunIdle n
stopRun idle = idle

-- A detached worker's proposed next prompt is no longer part of the session.
retireGoalPrompt :: TuiState -> TuiState
retireGoalPrompt state | GoalGuidanceMsg{} : rest <- reverse (tsConversation state) =
  state { tsConversation = reverse rest }
retireGoalPrompt state = state

activateGoal :: Double -> T.Text -> TuiState -> (TuiState, [TuiAction])
activateGoal now condition state =
  let activated = appendNotice ("Goal set: " <> condition)
        (retireGoalPrompt state) { tsGoalState = Just (goalStateAt now (initialGoalState condition)) }
  in case tsRunState state of
    RunIdle _ -> startGoalRun condition activated
    RunActive _ -> (activated { tsRunUsesGoal = False, tsQueuedGoal = True }, [ActionDetachGoal])

startGoalRun :: T.Text -> TuiState -> (TuiState, [TuiAction])
startGoalRun condition state =
  let kickoff = goalKickoff condition
      (started, _) = startRun [TiUser kickoff] kickoff state
  in (started, [ActionKickoffGoal kickoff])

-- | Handle submitting a user task prompt.
handleSubmitPrompt :: T.Text -> TuiState -> (TuiState, [TuiAction])
handleSubmitPrompt rawPrompt state
  | T.null trimmed = (state, [])
  | trimmed == "/clear" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
          busy = isBusy (tsStatus state)
          actions = if busy then [ActionCancelAgent] else []
          newStatus = if busy then StatusIdle else tsStatus state
      in ( state { tsTranscript         = emptyTranscript
                 , tsConversation       = []
                 , tsTranscriptScroll   = 0
                 , tsTranscriptScrollMode = FollowTail
                 , tsSelectedToolIndex  = 0
                 , tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 , tsGoalState          = Nothing
                 , tsLastAchievedGoal   = Nothing
                 , tsRunState           = stopRun (tsRunState state)
                 , tsRunUsesGoal        = False
                 , tsQueuedGoal         = False
                 , tsStatus             = newStatus
                 , tsCancelRequested    = if busy then True else False
                 , tsContextTokens      = 0
                 , tsTokenUsage         = Nothing
                  , tsUsageStatus        = UsageVerified
                  , tsPendingAsk         = Nothing
                  }
         , actions
         )
  | trimmed == "/help" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
      in ( state { tsShowHelp           = True
                 , tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 }
         , []
         )
  | trimmed == "/cost reset" || trimmed == "/cost clear" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
          newTranscript = appendTranscript [DiNotice "Session token usage reset to 0."] (tsTranscript state)
      in ( state { tsTranscript         = newTranscript
                 , tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 , tsDisplayedSessionTokens = initialSessionTokenUsage
                 }
         , []
         )
  | trimmed == "/cost" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
          costNotice = formatCostReport state
          newTranscript = appendTranscript [DiNotice costNotice] (tsTranscript state)
      in ( state { tsTranscript         = newTranscript
                 , tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 }
         , []
         )
  | trimmed == "/compact" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
          hasEarlierTranscript = transcriptLength (tsTranscript state) > manualCompactItemLimit
          newTranscript = if hasEarlierTranscript
            then transcriptCommitToolContexts Nothing $ transcriptRetainLastWithNotice
                   "Prior conversation turns compacted for context efficiency." (tsTranscript state)
            else appendTranscript [DiNotice "Conversation history compacted."] (tsTranscript state)
          newConversation = if hasEarlierTranscript
            then compactTranscriptHistory (tsConversation state) (drop 1 (transcriptItems newTranscript))
            else tsConversation state
      in ( state { tsTranscript         = newTranscript
                 , tsConversation       = newConversation
                 , tsTranscriptScrollMode = FollowTail
                 , tsSelectedToolIndex  = min (tsSelectedToolIndex state) (max 0 (transcriptToolCount newTranscript - 1))
                 , tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 }
         , []
         )
  | trimmed `elem` ["/exit", "/quit"] =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
      in ( state { tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 , tsShouldQuit         = True
                 }
         , [ActionQuit]
         )
  | trimmed == "/model" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
          newTranscript = appendTranscript [DiNotice ("Current model: " <> tsModelName state)] (tsTranscript state)
      in ( state { tsTranscript         = newTranscript
                 , tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 }
         , []
         )
  | T.isPrefixOf "/model " trimmed =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
          mName = T.strip (T.drop 7 trimmed)
          (newModel, notice) = if T.null mName
            then (tsModelName state, "Usage: /model <model_name>")
            else (mName, "Model switched to: " <> mName)
          newTranscript = appendTranscript [DiNotice notice] (tsTranscript state)
      in ( state { tsTranscript         = newTranscript
                 , tsModelName          = newModel
                 , tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 }
         , []
         )
  | trimmed == "/config" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
          notice = "Configuration: model=" <> tsModelName state <> ", maxTurns=" <> T.pack (show (tsMaxTurns state))
          newTranscript = appendTranscript [DiNotice notice] (tsTranscript state)
      in ( state { tsTranscript         = newTranscript
                 , tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 }
         , []
         )
  | trimmed == "/context" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
          notice = "Context tokens: " <> formatTokens (tsContextTokens state) <> " tracked"
          newTranscript = appendTranscript [DiNotice notice] (tsTranscript state)
      in ( state { tsTranscript         = newTranscript
                 , tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 }
         , []
         )
  | trimmed == "/resume" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
          newTranscript = appendTranscript [DiNotice "/resume is not available inside the TUI. Restart with hach --continue to resume the latest session in this workspace, or hach --session-id <ID> for a specific one."] (tsTranscript state)
      in ( state { tsTranscript         = newTranscript
                 , tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 }
         , []
         )
  | trimmed == "/plan" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
          newTranscript = appendTranscript [DiNotice "Plan mode activated. Read-only actions allowed."] (tsTranscript state)
      in ( state { tsTranscript         = newTranscript
                 , tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 , tsPermissionMode    = ModePlan
                 }
         , [ActionSetPermissionMode ModePlan]
         )
  | trimmed == "/diff" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
      in ( state { tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 }
         , [ActionShowDiff]
         )
  | trimmed == "/tasks" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
      in ( state { tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 }
         , [ActionListTasks]
         )
  | trimmed == "/theme" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
          newTranscript = appendTranscript [DiNotice (themeNotice (tsTheme state))] (tsTranscript state)
      in ( state { tsTranscript         = newTranscript
                 , tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 }
         , []
         )
  | trimmed == "/status" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
          notice = "Status: " <> (if isBusy (tsStatus state) then "busy" else "idle") <> " | Model: " <> tsModelName state <> " | Turn: " <> T.pack (show (tsCurrentTurn state)) <> "/" <> T.pack (show (tsMaxTurns state))
          goalLine = maybe "" (\goal -> "\nGoal active (" <> goalSummaryText goal <> "): " <> gsCondition goal) (activeTuiGoal state)
          newTranscript = appendTranscript [DiNotice (notice <> goalLine)] (tsTranscript state)
      in ( state { tsTranscript         = newTranscript
                 , tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 }
         , []
         )
  | trimmed == "/memory" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
          newTranscript = appendTranscript [DiNotice (memoryNotice (tsProjectInstructions state))] (tsTranscript state)
      in ( state { tsTranscript         = newTranscript
                 , tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 }
         , []
         )
  | trimmed == "/init" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
          newTranscript = tsTranscript state
      in ( state { tsTranscript         = newTranscript
                 , tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 }
         , [ActionInitializeProject]
         )
  | trimmed == "/permissions" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
          notice = "Permissions policy: " <> permissionModeName (tsPermissionMode state)
          newTranscript = appendTranscript [DiNotice notice] (tsTranscript state)
      in ( state { tsTranscript         = newTranscript
                 , tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 }
         , []
         )
  | trimmed == "/fewer-permission-prompts" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
          newTranscript = appendTranscript [DiNotice "Permissions set to acceptEdits: Auto-approving file edits."] (tsTranscript state)
      in ( state { tsTranscript         = newTranscript
                 , tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 , tsPermissionMode    = ModeAcceptEdits
                 }
         , [ActionSetPermissionMode ModeAcceptEdits]
         )
  | trimmed == "/doctor" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
          newTranscript = appendTranscript [DiNotice "/doctor is not implemented: no health checks were run."] (tsTranscript state)
      in ( state { tsTranscript         = newTranscript
                 , tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 }
         , []
         )
  | trimmed == "/copy" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
          cleared = state { tsInputBuffer        = ""
                          , tsPromptHistory      = newPromptHistory
                          , tsPromptHistoryIndex = Nothing
                          , tsPromptDraft        = ""
                          }
      in case lastAssistantText state of
           Just reply -> (cleared, [ActionCopyToClipboard reply])
           Nothing ->
             ( cleared { tsTranscript = appendTranscript [DiNotice "Nothing to copy: there is no assistant response yet."] (tsTranscript state) }
             , []
             )
  | trimmed == "/reload-skills" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
      in ( state { tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 }
         , [ActionReloadSkills]
         )
  | trimmed == "/mcp" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
          newTranscript = appendTranscript [DiNotice "/mcp is not implemented: Hach does not connect to MCP servers yet."] (tsTranscript state)
      in ( state { tsTranscript         = newTranscript
                 , tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 }
         , []
         )
  | trimmed == "/plugin" =
      let newPromptHistory = tsPromptHistory state ++ [trimmed]
          newTranscript = appendTranscript [DiNotice "/plugin is not implemented: Hach has no plugin system yet."] (tsTranscript state)
      in ( state { tsTranscript         = newTranscript
                 , tsInputBuffer        = ""
                 , tsPromptHistory      = newPromptHistory
                 , tsPromptHistoryIndex = Nothing
                 , tsPromptDraft        = ""
                 }
         , []
         )
  | Just command <- parseGoalCommand trimmed =
      let submitted = rememberPrompt trimmed state
          tell notice = (appendNotice notice submitted, [])
      in case command of
        GoalStatusQuery -> tell (goalStatusText (activeTuiGoal state <|> tsLastAchievedGoal state))
        ClearGoal -> clearGoal submitted
        InvalidGoal notice -> tell notice
        SetGoal condition -> (submitted, [ActionSetGoal condition])
  | otherwise =
      let (_, invokedSkills) = parseSkillInvocations (tsSkills state) trimmed
          skillNotices = [ DiNotice ("Activated skill: " <> skillName s) | s <- invokedSkills ]
      in startRun (DiUser trimmed : skillNotices) trimmed (rememberPrompt trimmed state)
  where
    trimmed = T.strip rawPrompt

clearGoal :: TuiState -> (TuiState, [TuiAction])
clearGoal state = case activeTuiGoal state of
  Nothing -> (appendNotice "No goal set" state, [])
  Just goal ->
    let cleared = appendNotice ("Goal cleared: " <> gsCondition goal) (retireGoalPrompt state)
          { tsGoalState = Nothing, tsRunUsesGoal = False, tsQueuedGoal = False }
    in (cleared, [ActionDetachGoal | tsRunUsesGoal state])

leaveToolFollow :: TranscriptScrollMode -> TranscriptScrollMode
leaveToolFollow FollowSelectedTool = BrowseHistory
leaveToolFollow mode = mode

interruptRun :: TuiStatus -> TuiState -> TuiState
interruptRun status state = state
  { tsRunState = stopRun (tsRunState state)
  , tsRunUsesGoal = False
  , tsQueuedGoal = False
  , tsCancelRequested = True
  , tsStatus = status
  , tsFocus = FocusInput
  , tsTranscriptScrollMode = leaveToolFollow (tsTranscriptScrollMode state)
  , tsTranscript = transcriptCancelUnresolved (tsTranscript state)
  , tsPendingAsk = Nothing
  }

-- | Process user keypress events.
handleUserKey :: UserKey -> TuiState -> (TuiState, [TuiAction])
handleUserKey key state@TuiState{..} =
  -- 1. Global shortcuts (work in any focus mode)
  case key of
    KeyCtrl 'q' ->
      (state { tsShouldQuit = True }, [ActionQuit])

    KeyCtrl 'c'
      | isBusy tsStatus ->
          (interruptRun (StatusError "Turn cancelled by user.") state, [ActionCancelAgent])
      | otherwise ->
          (state { tsShouldQuit = True }, [ActionQuit])

    KeyEsc
      | isBusy tsStatus ->
          (interruptRun (StatusError "Turn cancelled by user.") state, [ActionCancelAgent])
      | tsShowHelp ->
          (state { tsShowHelp = False }, [])
      | otherwise ->
          (state, [])

    other ->
      case tsPendingAsk of
        Just prompt -> handlePermissionKey other prompt state
        Nothing
          -- The help guide is modal, like the permission prompt:
          -- only its dismiss keys act while it is open, so typing
          -- and submitting behind it cannot happen unseen. Ctrl+Q,
          -- Ctrl+C and Esc are handled above and still work.
          | tsShowHelp -> case other of
              KeyF1 -> (state { tsShowHelp = False }, [])
              KeyChar '?' -> (state { tsShowHelp = False }, [])
              _ -> (state, [])
          | otherwise -> handleUnaskedKey other state

handlePermissionKey :: UserKey -> PermissionPrompt -> TuiState -> (TuiState, [TuiAction])
handlePermissionKey key prompt state = case key of
  KeyUp       -> scroll (-1)
  KeyDown     -> scroll 1
  KeyPageUp   -> scroll (-5)
  KeyPageDown -> scroll 5
  KeyScrollUp -> scroll (-3)
  KeyScrollDown -> scroll 3
  KeyChar 'y' -> approve
  KeyChar 'Y' -> approve
  KeyEnter    -> approve
  KeyChar 'n' -> deny
  KeyChar 'N' -> deny
  _           -> (state, [])
  where
    scroll delta = (state, [ActionScrollPermission (ppId prompt) delta])
    approve =
      ( state { tsPendingAsk = Nothing, tsStatus = StatusRunningTool (ppTool prompt) }
      , [ActionRespondPermission (ppId prompt) True]
      )
    deny =
      ( state { tsPendingAsk = Nothing, tsStatus = StatusThinking }
      , [ActionRespondPermission (ppId prompt) False]
      )

handleUnaskedKey :: UserKey -> TuiState -> (TuiState, [TuiAction])
handleUnaskedKey key state@TuiState{..} = case key of
  KeyF1 ->
    (state { tsShowHelp = not tsShowHelp }, [])

  KeyChar 'q'
    | tsFocus /= FocusInput && not (isBusy tsStatus) ->
        (state { tsShouldQuit = True }, [ActionQuit])

  KeyChar '?'
    | tsFocus /= FocusInput ->
        (state { tsShowHelp = not tsShowHelp }, [])

  KeyTab ->
    case inputSlashCompletion tsSkills builtinCommands tsInputBuffer of
      Just suffix | tsFocus == FocusInput ->
        (editInputBuffer (<> suffix) state, [])
      _ -> changeFocus (nextFocus tsFocus)

  KeyBackTab -> changeFocus (prevFocus tsFocus)

  KeyScrollUp   -> scrollTranscript (-2) state
  KeyScrollDown -> scrollTranscript 2 state
  KeyPageUp     -> scrollTranscript (-5) state
  KeyPageDown   -> scrollTranscript 5 state

  _ -> case tsFocus of
    FocusInput ->
      handleInputKey key state
    FocusTranscript ->
      handleTranscriptKey key state
  where
    changeFocus focus =
      let mode
            | tsFocus == FocusTranscript && focus /= FocusTranscript = leaveToolFollow tsTranscriptScrollMode
            | otherwise = tsTranscriptScrollMode
      in (state { tsFocus = focus, tsTranscriptScrollMode = mode }, [])

scrollTranscript :: Int -> TuiState -> (TuiState, [TuiAction])
scrollTranscript delta state@TuiState{..} =
  let mode
        | delta > 0 && tsTranscriptScrollMode == FollowTail = FollowTail
        | otherwise = BrowseHistory
  in ( state { tsTranscriptScroll = max 0 (tsTranscriptScroll + delta)
             , tsTranscriptScrollMode = mode
             }
     , [ActionScrollTranscript delta]
     )

-- | Leave prompt-history browse mode so subsequent Up/Down does not
-- overwrite an in-progress edit of a recalled prompt.
abandonHistoryBrowse :: TuiState -> TuiState
abandonHistoryBrowse state = state { tsPromptHistoryIndex = Nothing }

-- | Apply a buffer edit and leave history browse mode.
editInputBuffer :: (T.Text -> T.Text) -> TuiState -> TuiState
editInputBuffer f state@TuiState{..} =
  abandonHistoryBrowse state { tsInputBuffer = f tsInputBuffer }

-- | True when a Harness event changes the transcript view — either by
-- appending a Transcript Item or by updating a Tool Card in place.
isTranscriptAppendingEvent :: AgentEvent -> Bool
isTranscriptAppendingEvent = \case
  EvLLMResponse{}          -> True
  EvDone{}                 -> True
  EvError{}                -> True
  EvToolCall{}             -> True
  EvToolResult{}           -> True
  EvPermissionDenied{}     -> True
  EvHookTriggered{}        -> True
  EvSessionSaved{}         -> True
  EvNotificationSent{}     -> True
  EvGoalMessage{}          -> True
  EvInferenceRetry{}       -> True
  _                        -> False

-- | Key handling inside the input text area.
handleInputKey :: UserKey -> TuiState -> (TuiState, [TuiAction])
handleInputKey key state@TuiState{..} = case key of
  KeyEnter ->
    handleSubmitPrompt tsInputBuffer state

  KeyUp
    | null tsPromptHistory -> (state, [])
    | otherwise ->
        let total = length tsPromptHistory
            (newIdx, draft) = case tsPromptHistoryIndex of
              Nothing  -> (total - 1, tsInputBuffer)
              Just idx -> (max 0 (idx - 1), tsPromptDraft)
            newBuffer = tsPromptHistory !! newIdx
        in ( state { tsInputBuffer        = newBuffer
                   , tsPromptHistoryIndex = Just newIdx
                   , tsPromptDraft        = draft
                   }
           , []
           )

  KeyDown -> case tsPromptHistoryIndex of
    Nothing -> (state, [])
    Just idx
      | idx + 1 < length tsPromptHistory ->
          let newIdx = idx + 1
              newBuffer = tsPromptHistory !! newIdx
          in ( state { tsInputBuffer        = newBuffer
                     , tsPromptHistoryIndex = Just newIdx
                     }
             , []
             )
      | otherwise ->
          -- Reached past the newest prompt: restore draft buffer
          ( state { tsInputBuffer        = tsPromptDraft
                  , tsPromptHistoryIndex = Nothing
                  , tsPromptDraft        = ""
                  }
          , []
          )

  KeyChar c ->
    (editInputBuffer (`T.snoc` c) state, [])

  KeyBackspace ->
    (editInputBuffer (T.dropEnd 1) state, [])

  KeyDelete ->
    (editInputBuffer (T.dropEnd 1) state, [])

  KeyCtrl 'u' ->
    (editInputBuffer (const "") state, [])

  _ ->
    (state, [])

-- | Key handling when the unified transcript panel is focused.
handleTranscriptKey :: UserKey -> TuiState -> (TuiState, [TuiAction])
handleTranscriptKey key state@TuiState{..} = case key of
    KeyUp -> selectTool (-1) (max 0 (tsSelectedToolIndex - 1))
    KeyDown -> selectTool 1 (min (totalCards - 1) (tsSelectedToolIndex + 1))

    KeyEnter -> toggleSelectedTool
    KeyChar ' ' -> toggleSelectedTool

    KeyChar 'c'
      | isBusy tsStatus ->
          -- While a turn is active, printable keys are not transcript commands.
          -- In particular, typing 'c' must not clear the in-flight transcript.
          (state, [])
      | otherwise ->
          -- Clear transcript and reset context window tokens when explicitly idle.
          (state { tsTranscript = emptyTranscript, tsConversation = [], tsTranscriptScroll = 0, tsTranscriptScrollMode = FollowTail, tsSelectedToolIndex = 0, tsContextTokens = 0, tsTokenUsage = Nothing, tsUsageStatus = UsageVerified }, [])

    _ ->
      (state, [])
  where
    totalCards = transcriptToolCount tsTranscript
    selectTool delta idx =
      let (scrolled, actions) = scrollTranscript delta state
          selected
            | totalCards > 0 = scrolled { tsSelectedToolIndex = idx, tsTranscriptScrollMode = FollowSelectedTool }
            | otherwise = scrolled
      in (selected, actions)
    toggleSelectedTool
      | totalCards > 0 = (toggleToolExpanded tsSelectedToolIndex (state { tsTranscriptScrollMode = FollowSelectedTool }), [])
      | otherwise = (state, [])

resolveTranscriptScroll :: Maybe TranscriptViewport -> Int -> TranscriptScrollMode -> TuiState -> (TuiState, Maybe TranscriptScrollEffect)
resolveTranscriptScroll mViewport delta prevMode state
  | delta == 0 = (state, Nothing)
  | tsTranscriptScrollMode state == FollowSelectedTool = (state, scrollByRows)
  | delta < 0 && prevMode == FollowTail && omittedPrefix = (browse, Just (ScrollFromEnd delta))
  | delta < 0 && prevMode == FollowTail && maybe False ((<= 0) . tvTop) mViewport = (follow, Nothing)
  | delta > 0 && prevMode == FollowTail = (follow, Nothing)
  | delta > 0 && (prevMode == BrowseHistory || not omittedPrefix) && maybe False reachesEnd mViewport = (follow, Just ScrollToEnd)
  | otherwise = (browse, scrollByRows)
  where
    browse = state { tsTranscriptScrollMode = BrowseHistory }
    follow = state { tsTranscriptScrollMode = FollowTail }
    scrollByRows = Just (ScrollByRows delta)
    omittedPrefix = transcriptTailStart (maybe 0 tvHeight mViewport) (transcriptLength (tsTranscript state)) > 0
    reachesEnd viewport = tvTop viewport + delta >= max 0 (tvContentHeight viewport - tvHeight viewport)

-- | Toggle the expanded state of a tool card.
toggleToolExpanded :: Int -> TuiState -> TuiState
toggleToolExpanded targetIdx state@TuiState{..} =
  state { tsTranscript = transcriptToggleTool targetIdx tsTranscript }

-- | Pure update of state when an 'AgentEvent' arrives from the harness.
-- When a cancel has been requested (via /clear, Esc, or Ctrl+C while busy),
-- stale in-flight events are dropped to prevent ghost output from the
-- cancelled turn polluting the cleared history.
handleAgentEvent :: AgentEvent -> TuiState -> TuiState
handleAgentEvent event state@TuiState{..}
  | tsCancelRequested = state
  | otherwise = case event of
  EvTurnStart n ->
    state { tsCurrentTurn = n, tsStatus = StatusThinking }

  EvPromptingLLM _ ->
    state { tsStatus = StatusThinking }

  EvLLMResponse mContent calls mUsage ->
    let textItems = case mContent of
          Just c | not (T.null (T.strip c)) -> [TiAssistant c]
          _                                  -> []
        cardItems = [ TiToolCard ((ToolCard (callId tc) (functionName tc) (callArgsRaw tc) Pending False)
                        { tcPendingRun = workerGeneration tsRunState })
                    | tc <- calls
                    ]
        newTranscript = appendTranscript (textItems ++ cardItems) tsTranscript
        newStatus = case tsRunState of
          RunActive _ -> tsStatus
          RunIdle _ | null calls -> StatusFinished
          _ -> tsStatus
        (newContextTokens, newUsage, newUsageStatus) = case mUsage of
          Just u  -> (tuTotalTokens u, Just u, UsageVerified)
          Nothing -> (tsContextTokens, tsTokenUsage, UsageMissing)
    in state
         { tsTranscript    = newTranscript
         , tsStatus        = newStatus
         , tsContextTokens = newContextTokens
         , tsTokenUsage    = newUsage
         , tsUsageStatus   = newUsageStatus
         }

  EvToolCall name args ->
    let (newTranscript, mIdx) = transcriptUpdateFirstPending name args tsTranscript
        newSelected
          | tsTranscriptScrollMode /= FollowSelectedTool, Just idx <- mIdx = idx
          | otherwise = tsSelectedToolIndex
    in state
      { tsTranscript        = newTranscript
      , tsStatus            = StatusRunningTool name
      , tsSelectedToolIndex = newSelected
      }

  EvToolResult _name res ->
    let newTranscript = transcriptUpdateFirstRunning res tsTranscript
    in state { tsTranscript = newTranscript, tsStatus = StatusThinking }

  EvPostToolContext context ->
    state { tsTranscript = transcriptAttachPostToolContext context tsTranscript }

  EvContextCompacted ->
    state { tsTranscript = transcriptCompactToolContexts (workerGeneration tsRunState) tsTranscript }

  EvDone ans ->
    let finalTranscript
          | transcriptLastAssistant tsTranscript == Just ans = tsTranscript
          | otherwise = appendTranscript [TiAssistant ans] tsTranscript
    in state
      { tsTranscript = finalTranscript
      , tsStatus = StatusFinished
      , tsFocus = FocusInput
      , tsTranscriptScrollMode = leaveToolFollow tsTranscriptScrollMode
      , tsPendingAsk = Nothing
      }

  EvError err ->
    state
      { tsTranscript = appendTranscript [TiNotice ("Error: " <> err)] tsTranscript
      , tsStatus     = StatusError err
      , tsFocus      = FocusInput
      , tsTranscriptScrollMode = leaveToolFollow tsTranscriptScrollMode
      , tsPendingAsk = Nothing
      }

  EvTurnComplete _ ->
    state

  EvGoalUpdated goal | Just current <- activeTuiGoal state ->
    let updated = goal { gsElapsedSeconds = max (gsElapsedSeconds current) (gsElapsedSeconds goal) }
    in case gsStatus goal of
      GoalCleared  -> state { tsGoalState = Nothing }
      GoalAchieved -> state { tsGoalState = Just updated, tsLastAchievedGoal = Just updated }
      _            -> state { tsGoalState = Just updated }
  EvGoalUpdated{} -> state
  EvInferenceRetry message -> appendNotice message state
  EvGoalMessage message -> appendNotice message state
  EvGoalCheckpoint{} -> state
  EvGoalSet{} -> state
  EvGoalEvaluated{} -> state
  EvGoalEvaluationUsage{} -> state
  EvGoalAchieved{} -> state
  EvGoalFailed{} -> state
  EvGoalCleared{} -> state
  EvGoalBlocked{} -> state

  EvPartialResponse _ -> state
  EvToolCallDelta _ -> state
  EvPermissionDenied tool reason ->
    let updatedTranscript = transcriptDenyRunning reason tsTranscript
        finalTranscript   = appendTranscript [TiNotice ("Permission denied for " <> tool <> ": " <> reason)] updatedTranscript
    in state { tsTranscript = finalTranscript, tsStatus = StatusThinking, tsPendingAsk = Nothing }

  EvPermissionAsk askId tool args reason ->
    state
      { tsPendingAsk = Just (PermissionPrompt askId tool args reason)
      , tsStatus     = StatusAwaitingPermission tool
      }
  EvPermissionModeChanged mode ->
    state { tsPermissionMode = mode }
  EvHookTriggered hook res ->
    state { tsTranscript = appendTranscript [TiNotice ("Hook triggered: " <> hook <> " -> " <> res)] tsTranscript }
  EvSessionSaved path ->
    state { tsTranscript = appendTranscript [DiNotice ("Session saved to " <> path)] tsTranscript }
  EvNotificationSent msg ->
    state { tsTranscript = appendTranscript [DiNotice ("Notification: " <> msg)] tsTranscript }

-- | Determine whether the transcript viewport should automatically scroll to the bottom.
shouldAutoScroll :: TuiState -> AgentEvent -> Bool
shouldAutoScroll state ev =
  tsTranscriptScrollMode state == FollowTail && isTranscriptAppendingEvent ev
