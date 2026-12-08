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

import Hach.Core (preToolHookFailureMessage)
import Hach.GoalCommand (GoalCommand(..), parseGoalCommand)
import Hach.Inference (CostPolicy(..), ModelInfo(..), ProviderCapabilities(..), interfaceName)
import Hach.Memory (ProjectInitializationResult(..))
import Hach.Skills (parseSkillInvocations, skillName)
import Hach.TUI.Conversation (commitInterruptedTurn, compactVisibleConversation)
import Hach.TUI.Grapheme (graphemes)
import Hach.TUI.Models
import Hach.TUI.Prompt (caretFromEnd, editAtCaret, leftCharsReversed, moveCaretTo, promptLength, promptWidth, resizePrompt, rightChars, wrapPrompt)
import Hach.TUI.Types
import Hach.TUI.UI (formatTokens)
import Hach.Types
  ( AgentEvent(..)
  , ExternalAgent(..)
  , externalAgentRunnerLabel
  , GoalState(..)
  , Message(..)
  , GoalStatus(..)
  , SessionTokenUsage(..)
  , TokenUsage(..)
  , ToolCall(..)
  , ToolExecutionOwner(..)
  , addUsageToSession
  , contextSaturationPercent
  , effortLevelName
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
import Data.Char (isAlphaNum)
import qualified Data.Foldable as Foldable
import Data.List (findIndex)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Maybe (fromMaybe, isJust, listToMaybe, maybeToList)
import qualified Data.Map.Strict as Map
import Data.Sequence ((|>))
import qualified Data.Sequence as Seq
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

  EvAsyncPreToolHookFailure sessionEpoch modelEpoch
    | sessionEpoch == tsSessionEpoch state && modelEpoch == tsModelEpoch state ->
        (appendWarning preToolHookFailureMessage state, [])
    | otherwise -> (state, [])

  EvConversation messages
    | tsCancelRequested state -> (state, [])
    | otherwise -> (state { tsConversation = messages
                          , tsRunTranscriptStart = Nothing
                          , tsTranscript = case workerGeneration (tsRunState state) of
                              Just run -> transcriptCommitToolContexts run (tsTranscript state)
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
                            , tsRunTranscriptStart = Just (transcriptLength (tsTranscript state))
                            , tsTranscript = transcriptCommitToolContexts runId (tsTranscript state) }, [])
      WorkerGoalResolved goal history goalEvents
        | current && tsRunUsesGoal state ->
            let resolved = foldl (flip applyWorkerEvent) state (goalEvents ++ [EvGoalUpdated goal])
            in (resolved { tsConversation = history
                         , tsRunTranscriptStart = Nothing
                         , tsTranscript = transcriptCommitToolContexts runId (tsTranscript resolved) }, [])
      WorkerFinished messages terminal
        | current -> finishRun runId [] messages terminal state
      WorkerGoalFinished goalEvents messages terminal
        | current -> finishRun runId goalEvents messages terminal state
      _ -> (state, [])

  EvGoalTick -> (state, [])

  EvProviderModels generation iface catalog | generation == tsCatalogGeneration state ->
    let limits = Map.fromList [(miId m, n) | m <- providerModels catalog, Just n <- [miContext m]]
        updated = state
          { tsModelCatalogs = Map.insert iface catalog (tsModelCatalogs state)
          , tsModelLimits = if iface == tsProvider state then Map.union limits (tsModelLimits state) else tsModelLimits state
          }
        picker = case tsPicker state of
          Just (PickModel query index) ->
            let selected = listToMaybe (drop index (tuiModelChoices state query))
                rows = tuiModelChoices updated query
                match (ListedModel a _) (ListedModel b _) = a == b
                match a b = a == b
                nextIndex = selected >>= \old -> findIndex (match old) rows
            in Just (PickModel query (fromMaybe 0 nextIndex))
          other -> other
    in (updated { tsPicker = picker }, [])

  EvModelDiscoveryDone generation | generation == tsCatalogGeneration state ->
    (state { tsDiscoveringModels = False }, [])
  EvProviderModels{} -> (state, [])
  EvModelDiscoveryDone{} -> (state, [])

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
        , tsRunTranscriptStart = Nothing
        , tsConversation = fromMaybe (tsConversation state) messages
        , tsTranscript = case messages of
            Just _ -> transcriptCommitToolContexts runId (tsTranscript ended)
            Nothing -> tsTranscript ended
        }
  in case activeTuiGoal finished of
    Just goal | tsQueuedGoal finished -> startGoalRun (gsCondition goal) finished { tsFocus = tsFocus state }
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

appendWarning :: T.Text -> TuiState -> TuiState
appendWarning message = appendNotice ("Warning: " <> message)

rememberPrompt :: T.Text -> TuiState -> TuiState
rememberPrompt prompt state = state
  { tsInputBuffer = wrapPrompt (promptWidth (tsInputBuffer state)) ""
  , tsPromptHistory = tsPromptHistory state |> prompt
  , tsPromptHistoryIndex = Nothing
  , tsPromptDraft = ""
  }

startRun :: [TranscriptItem] -> T.Text -> TuiState -> (TuiState, [TuiAction])
startRun items prompt state =
  let baseTranscript = transcriptCancelUnresolved (tsTranscript state)
      baseConversation = case tsRunState state of
        RunActive _ -> commitInterruptedTurn (tsRunTranscriptStart state) baseTranscript (tsConversation state)
        RunIdle _ -> tsConversation state
      runStart = transcriptLength baseTranscript
  in ( state { tsRunState = RunActive (generation + 1)
             , tsRunTranscriptStart = Just runStart
             , tsRunUsesGoal = isJust (activeTuiGoal state)
             , tsQueuedGoal = False
             , tsTranscript = appendTranscript items baseTranscript
             , tsConversation = baseConversation
             , tsTranscriptScrollMode = FollowTail
             , tsStatus = StatusThinking
             , tsCancelRequested = False
             , tsPendingAsk = Nothing
             , tsStreamingReply = Nothing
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
  | trimmed `elem` ["/clear", "/new"] =
      let busy = isBusy (tsStatus state)
          actions = if busy then [ActionCancelAgent] else []
          newStatus = if busy then StatusIdle else tsStatus state
      in ( submitted
              { tsTranscript = emptyTranscript
              , tsConversation = []
              , tsSessionEpoch = tsSessionEpoch state + 1
              , tsTranscriptScroll = 0
              , tsTranscriptScrollMode = FollowTail
              , tsSelectedToolIndex = 0
              , tsGoalState = Nothing
              , tsLastAchievedGoal = Nothing
              , tsRunState = stopRun (tsRunState state)
              , tsRunTranscriptStart = Nothing
              , tsRunUsesGoal = False
              , tsQueuedGoal = False
              , tsStatus = newStatus
              , tsCancelRequested = if busy then True else False
              , tsContextTokens = 0
              , tsTokenUsage = Nothing
              , tsUsageStatus = UsageVerified
              , tsPendingAsk = Nothing
              , tsStreamingReply = Nothing
              }
         , actions
         )
  | trimmed == "/logout" = case tsRunState state of
      RunIdle _ -> (submitted, [ActionListLogouts])
      RunActive _ -> (appendNotice "Wait for the current turn to finish before signing out." submitted, [])
  | "/logout " `T.isPrefixOf` trimmed =
      (appendNotice "Run /logout and choose a provider." submitted, [])
  | trimmed == "/help" =
      (submitted { tsShowHelp = True }, [])
  | trimmed == "/cost reset" || trimmed == "/cost clear" =
      let newTranscript = appendTranscript [DiNotice "Session token usage reset to 0."] (tsTranscript state)
      in ( submitted
              { tsTranscript = newTranscript
              , tsDisplayedSessionTokens = initialSessionTokenUsage
              }
         , []
         )
  | trimmed == "/cost" =
      let costNotice = formatCostReport state
          newTranscript = appendTranscript [DiNotice costNotice] (tsTranscript state)
      in (submitted { tsTranscript = newTranscript }, [])
  | trimmed == "/compact" =
      if pcSupportsCompaction (tsProviderCaps state)
        then
          let compacted = compactVisibleConversation submitted
              compactions =
                if tsConversation compacted /= tsConversation submitted
                  then tsManualCompactions compacted + 1
                  else tsManualCompactions compacted
          in (compacted { tsManualCompactions = compactions }, [])
        else (appendNotice ("Context compaction is managed by " <> runnerLabel <> " for this provider.") submitted, [])
  | trimmed `elem` ["/exit", "/quit"] =
      (submitted { tsShouldQuit = True }, [ActionQuit])
  | trimmed == "/model" || trimmed == "/models" =
      openModelPicker "" submitted
  | trimmed == "/model next" =
      cycleModel submitted
  | trimmed == "/model favorite" =
      if validModelId (tsModelName state)
        then (submitted, [ActionToggleFavorite (tuiModelTarget state)])
        else (appendNotice "Choose a named model before saving a favorite." submitted, [])
  | trimmed == "/model list" =
      openModelPicker "" submitted
  | Just query <- T.stripPrefix "/model list " trimmed =
      openModelPicker (T.strip query) submitted
  | Just model <- T.stripPrefix "/model " trimmed =
      case modelTarget (tsProvider state) model of
        Just target -> whenModelIdle submitted [ActionSelectModel target]
        Nothing -> (appendNotice "Usage: /model [PROVIDER] MODEL_ID" submitted, [])
  | trimmed == "/effort" =
      whenModelIdle submitted [ActionEffort Nothing]
  | Just effort <- T.stripPrefix "/effort " trimmed =
      whenModelIdle submitted [ActionEffort (Just (T.strip effort))]
  | trimmed == "/config" =
      let runnerPart = maybe "" ((", Tool runner: " <>) . externalAgentRunnerLabel) agent
          effort = maybe "default" effortLevelName (tsEffort state)
          notice = "Configuration: provider=" <> interfaceName (tsProvider state)
            <> ", model=" <> tsModelName state <> ", effort=" <> effort <> ", maxTurns=" <> renderMaxTurns (tsMaxTurns state) <> runnerPart
          newTranscript = appendTranscript [DiNotice notice] (tsTranscript state)
      in (submitted { tsTranscript = newTranscript }, [])
  | trimmed == "/context" =
      let notice = "Context tokens: " <> formatTokens (tsContextTokens state) <> " tracked"
          newTranscript = appendTranscript [DiNotice notice] (tsTranscript state)
      in (submitted { tsTranscript = newTranscript }, [])
  | trimmed == "/resume", agent == Just GrokAgent =
      (appendNotice "Grok Build session resume is unsupported." submitted, [])
  | trimmed == "/resume" =
      let newTranscript = appendTranscript [DiNotice "/resume is not available inside the TUI. Restart with hach --continue to resume the latest session in this workspace, or hach --session-id <ID> for a specific one."] (tsTranscript state)
      in (submitted { tsTranscript = newTranscript }, [])
  | trimmed == "/plan" =
      if pcSupportsHachPermissions (tsProviderCaps state)
        then
          let newTranscript = appendTranscript [DiNotice "Plan mode activated. Read-only actions allowed."] (tsTranscript state)
          in ( submitted
                  { tsTranscript = newTranscript
                  , tsPermissionMode = ModePlan
                  }
             , [ActionSetPermissionMode ModePlan]
             )
        else (appendNotice ("Plan mode is not supported when " <> runnerLabel <> " runs tools.") submitted, [])
  | trimmed == "/diff" =
      (submitted, [ActionShowDiff])
  | trimmed == "/tasks" =
      (submitted, [ActionListTasks])
  | trimmed == "/theme" =
      let newTranscript = appendTranscript [DiNotice (themeNotice (tsTheme state))] (tsTranscript state)
      in (submitted { tsTranscript = newTranscript }, [])
  | trimmed == "/status" =
      let runnerPart = maybe "" ((" | Tool runner: " <>) . externalAgentRunnerLabel) agent
          notice = "Status: " <> (if isBusy (tsStatus state) then "busy" else "idle") <> " | Model: " <> tsModelName state <> " | Turn: " <> T.pack (show (tsCurrentTurn state)) <> "/" <> renderMaxTurns (tsMaxTurns state) <> runnerPart
          goalLine = maybe "" (\goal -> "\nGoal active (" <> goalSummaryText goal <> "): " <> gsCondition goal) (activeTuiGoal state)
          newTranscript = appendTranscript [DiNotice (notice <> goalLine)] (tsTranscript state)
      in (submitted { tsTranscript = newTranscript }, [])
  | trimmed == "/memory" =
      let newTranscript = appendTranscript [DiNotice (memoryNotice (tsProjectInstructions state))] (tsTranscript state)
      in (submitted { tsTranscript = newTranscript }, [])
  | trimmed == "/init" =
      (submitted, [ActionInitializeProject])
  | trimmed == "/permissions" =
      if pcSupportsHachPermissions (tsProviderCaps state)
        then
          let notice = "Permissions policy: " <> permissionModeName (tsPermissionMode state)
              newTranscript = appendTranscript [DiNotice notice] (tsTranscript state)
          in (submitted { tsTranscript = newTranscript }, [])
        else (appendNotice ("Permission rules are managed by " <> runnerLabel <> " for this provider.") submitted, [])
  | trimmed == "/fewer-permission-prompts" =
      if pcSupportsHachPermissions (tsProviderCaps state)
        then
          let newTranscript = appendTranscript [DiNotice "Permissions set to acceptEdits: Auto-approving file edits."] (tsTranscript state)
          in ( submitted
                  { tsTranscript = newTranscript
                  , tsPermissionMode = ModeAcceptEdits
                  }
             , [ActionSetPermissionMode ModeAcceptEdits]
             )
        else (appendNotice ("Permission rules are managed by " <> runnerLabel <> " for this provider.") submitted, [])
  | trimmed == "/doctor" =
      let newTranscript = appendTranscript [DiNotice "/doctor is not implemented: no health checks were run."] (tsTranscript state)
      in (submitted { tsTranscript = newTranscript }, [])
  | trimmed == "/copy" =
      case lastAssistantText state of
           Just reply -> (submitted, [ActionCopyToClipboard reply])
           Nothing ->
             ( submitted { tsTranscript = appendTranscript [DiNotice "Nothing to copy: there is no assistant response yet."] (tsTranscript state) }
             , []
             )
  | trimmed == "/reload-skills" =
      (submitted, [ActionReloadSkills])
  | trimmed == "/mcp" =
      let newTranscript = appendTranscript [DiNotice "/mcp is not implemented: Hach does not connect to MCP servers yet."] (tsTranscript state)
      in (submitted { tsTranscript = newTranscript }, [])
  | trimmed == "/plugin" =
      let newTranscript = appendTranscript [DiNotice "/plugin is not implemented: Hach has no plugin system yet."] (tsTranscript state)
      in (submitted { tsTranscript = newTranscript }, [])
  | Just command <- parseGoalCommand trimmed =
      if not (pcSupportsGoals (tsProviderCaps state))
        then (appendNotice ("/goal is not supported when " <> runnerLabel <> " runs tools.") submitted, [])
        else
          let tell notice = (appendNotice notice submitted, [])
          in case command of
            GoalStatusQuery -> tell (goalStatusText (activeTuiGoal state <|> tsLastAchievedGoal state))
            ClearGoal -> clearGoal submitted
            InvalidGoal notice -> tell notice
            SetGoal condition -> (submitted, [ActionSetGoal condition])
  | otherwise =
      let (_, invokedSkills) = parseSkillInvocations (tsSkills state) trimmed
          skillNotices = [ DiNotice ("Activated skill: " <> skillName s) | s <- invokedSkills ]
      in startRun (DiUser trimmed : skillNotices) trimmed submitted
  where
    trimmed = T.strip rawPrompt
    submitted = rememberPrompt trimmed state
    agent = case pcToolOwner (tsProviderCaps state) of
      ExternalAgentTools owner -> Just owner
      HachOwnedTools -> Nothing
    runnerLabel = maybe "Hach" externalAgentRunnerLabel agent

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
interruptRun status state =
  let withPartial = case tsStreamingReply state of
        Just partial | not (T.null (T.strip partial)) ->
          appendTranscript [TiAssistant partial] (tsTranscript state)
        _ -> tsTranscript state
      cancelledTranscript = transcriptCancelUnresolved withPartial
      committedConversation =
        commitInterruptedTurn (tsRunTranscriptStart state) cancelledTranscript (tsConversation state)
  in state
       { tsRunState = stopRun (tsRunState state)
       , tsRunTranscriptStart = Nothing
       , tsRunUsesGoal = False
       , tsQueuedGoal = False
       , tsCancelRequested = True
       , tsStatus = status
       , tsFocus = FocusInput
       , tsTranscriptScrollMode = leaveToolFollow (tsTranscriptScrollMode state)
       , tsTranscript = cancelledTranscript
       , tsConversation = committedConversation
       , tsPendingAsk = Nothing
       , tsStreamingReply = Nothing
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
      | isJust tsPicker -> (state { tsPicker = Nothing }, [])
      | tsShowHelp && not (isJust tsPendingAsk) ->
          (state { tsShowHelp = False }, [])
      | isBusy tsStatus ->
          (interruptRun (StatusError "Turn cancelled by user.") state, [ActionCancelAgent])
      | otherwise ->
          (state, [])

    other ->
      case tsPendingAsk of
        Just prompt -> handlePermissionKey other prompt state
        Nothing
          | Just picker <- tsPicker -> handlePicker other picker state
          | tsShowHelp -> case other of
              KeyF1 -> (state { tsShowHelp = False }, [])
              KeyChar '?' -> (state { tsShowHelp = False }, [])
              _ -> (state, map ActionScrollHelp (maybeToList (overlayScrollDelta other)))
          | otherwise -> handleUnaskedKey other state

whenModelIdle :: TuiState -> [TuiAction] -> (TuiState, [TuiAction])
whenModelIdle state actions = case tsRunState state of
  RunIdle _ -> (state, actions)
  RunActive _ -> (appendNotice "Wait for the current turn to finish before switching models." state, [])

openModelPicker :: T.Text -> TuiState -> (TuiState, [TuiAction])
openModelPicker query state = case tsRunState state of
  RunIdle _ -> (state { tsPicker = Just (PickModel query 0) }, [ActionDiscoverModels])
  RunActive _ -> whenModelIdle state []

cycleModel :: TuiState -> (TuiState, [TuiAction])
cycleModel state = case tsModelFavorites state of
  [] -> (appendNotice "No favorite models. Use /model and Tab to add one." state, [])
  first : _ ->
    let next = case dropWhile (/= tuiModelTarget state) (tsModelFavorites state) of
          _ : following : _ -> following
          _ -> first
    in whenModelIdle state [ActionSelectModel next]

handlePicker :: UserKey -> SessionPicker -> TuiState -> (TuiState, [TuiAction])
handlePicker key picker state = case picker of
  PickModel query index ->
    let rows = tuiModelChoices state query
        set q i = (state { tsPicker = Just (PickModel q i) }, [])
        selected = listToMaybe (drop index rows)
    in case key of
      KeyEnter -> case selected of
        Just (ListedModel target _) -> whenModelIdle state { tsPicker = Nothing } [ActionSelectModel target]
        Just (ManualModel iface) -> set (interfaceName iface <> ":") 0
        Nothing -> (state, [])
      KeyTab | Just (ListedModel target _) <- selected -> (state, [ActionToggleFavorite target])
      KeyBackspace -> set (T.dropEnd 1 query) 0
      KeyCtrl 'u' -> set "" 0
      KeyChar c | T.length query < 220 && c /= '\n' -> set (T.snoc query c) 0
      KeyPaste text -> set (T.take 220 (query <> T.takeWhile (\c -> c /= '\n' && c /= '\t') text)) 0
      _ | Just delta <- overlayScrollDelta key -> set query (clamp (length rows) (index + delta))
        | otherwise -> (state, [])
  PickLogout providers index -> case key of
    KeyEnter | provider : _ <- drop index (NonEmpty.toList providers) ->
      (state { tsPicker = Nothing }, [ActionLogout provider])
    _ | Just delta <- overlayScrollDelta key ->
        (state { tsPicker = Just (PickLogout providers (clamp (length providers) (index + delta))) }, [])
      | otherwise -> (state, [])
  PickEffort index -> case key of
    KeyEnter | effort : _ <- drop index (tuiEffortChoices state) ->
      whenModelIdle state { tsPicker = Nothing }
        [ActionEffort (Just (maybe "default" effortLevelName effort))]
    _ | Just delta <- overlayScrollDelta key ->
        (state { tsPicker = Just (PickEffort (clamp (length (tuiEffortChoices state)) (index + delta))) }, [])
      | otherwise -> (state, [])
  where
    clamp count = max 0 . min (count - 1)

overlayScrollDelta :: UserKey -> Maybe Int
overlayScrollDelta = \case
  KeyUp         -> Just (-1)
  KeyDown       -> Just 1
  KeyPageUp     -> Just (-5)
  KeyPageDown   -> Just 5
  KeyScrollUp   -> Just (-3)
  KeyScrollDown -> Just 3
  _             -> Nothing

handlePermissionKey :: UserKey -> PermissionPrompt -> TuiState -> (TuiState, [TuiAction])
handlePermissionKey key prompt state = case key of
  _ | Just delta <- overlayScrollDelta key -> (state, [ActionScrollPermission (ppId prompt) delta])
  KeyChar 'y' -> approve
  KeyChar 'Y' -> approve
  KeyEnter    -> approve
  KeyChar 'n' -> deny
  KeyChar 'N' -> deny
  _           -> (state, [])
  where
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

  KeyCtrl 'p' -> cycleModel state

  KeyChar 'q'
    | tsFocus /= FocusInput && not (isBusy tsStatus) ->
        (state { tsShouldQuit = True }, [ActionQuit])

  KeyChar '?'
    | tsFocus /= FocusInput ->
        (state { tsShowHelp = not tsShowHelp }, [])

  KeyTab ->
    case promptCompletion state of
      Just suffix | tsFocus == FocusInput ->
        (state { tsInputBuffer = editAtCaret 0 0 (T.unpack suffix) tsInputBuffer
               , tsPromptHistoryIndex = Nothing }, [])
      _ -> changeFocus (nextFocus tsFocus)

  KeyBackTab -> changeFocus (prevFocus tsFocus)

  KeyLatest     -> (state { tsTranscriptScrollMode = FollowTail }, [])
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

-- | A boundary that needs no additional context. Restrict this shortcut
-- to printable ASCII: CR/LF can join, and non-ASCII on either side can
-- join with ASCII (e.g. Prepend on the left or Extend on the right).
asciiBoundary :: Char -> Char -> Bool
asciiBoundary l r = printableAscii l && printableAscii r
  where
    printableAscii c = c >= ' ' && c <= '~'

-- | True when a Harness event changes the transcript view — either by
-- appending a Transcript Item or by updating a Tool Card in place.
isTranscriptAppendingEvent :: AgentEvent -> Bool
isTranscriptAppendingEvent = \case
  EvLLMResponse{}          -> True
  EvPartialResponse{}      -> True
  EvDone{}                 -> True
  EvWarning{}              -> True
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
    handleSubmitPrompt (promptText tsInputBuffer) state

  KeyUp
    | Seq.null tsPromptHistory -> (state, [])
    | otherwise ->
        let total = Seq.length tsPromptHistory
            (newIdx, draft) = case tsPromptHistoryIndex of
              Nothing  -> (total - 1, tsInputBuffer)
              Just idx -> (max 0 (idx - 1), tsPromptDraft)
            newBuffer = wrapPrompt (promptWidth tsInputBuffer) (Seq.index tsPromptHistory newIdx)
        in ( state { tsInputBuffer        = newBuffer
                   , tsPromptHistoryIndex = Just newIdx
                   , tsPromptDraft        = draft
                   }
           , []
           )

  KeyDown -> case tsPromptHistoryIndex of
    Nothing -> (state, [])
    Just idx
      | idx + 1 < Seq.length tsPromptHistory ->
          let newIdx = idx + 1
              newBuffer = wrapPrompt (promptWidth tsInputBuffer) (Seq.index tsPromptHistory newIdx)
          in ( state { tsInputBuffer        = newBuffer
                     , tsPromptHistoryIndex = Just newIdx
                     }
             , []
             )
      | otherwise ->
          -- Reached past the newest prompt: restore draft buffer
          ( state { tsInputBuffer        = resizePrompt (promptWidth tsInputBuffer) tsPromptDraft
                  , tsPromptHistoryIndex = Nothing
                  , tsPromptDraft        = ""
                  }
          , []
          )

  KeyLeft -> moveCaret (offset + leftStep)
  KeyRight -> moveCaret (offset - rightStep)
  KeyWordLeft -> moveCaret (offset + wordStep leftClusters)
  KeyWordRight -> moveCaret (offset - wordStep rightClusters)
  KeyHome -> moveCaret inputLength
  KeyEnd -> moveCaret 0

  KeyChar c -> edit 0 0 [c]
  KeyPaste text | not (T.null text) -> edit 0 0 (T.unpack text)
  KeyBackspace | offset < inputLength -> backspace
  KeyWordBackspace | offset < inputLength -> edit (wordStep leftClusters) 0 []
  KeyDelete
    | offset > 0 -> edit 0 rightStep []
    -- Preserve Delete as Backspace at the end of the prompt.
    | offset < inputLength -> backspace
  KeyCtrl 'u' ->
    (state { tsInputBuffer = wrapPrompt (promptWidth tsInputBuffer) ""
           , tsPromptHistoryIndex = Nothing }, [])

  _ ->
    (state, [])
  where
    offset = caretFromEnd tsInputBuffer
    inputLength = promptLength tsInputBuffer
    before = T.pack (reverse (leftCharsReversed tsInputBuffer))
    after = T.pack (rightChars tsInputBuffer)
    -- Every edit leaves the caret on a boundary, so each side can be
    -- segmented independently. Traverse whole clusters in either direction.
    leftClusters = reverse (graphemes before)
    rightClusters = graphemes after
    wordStep clusters = sum (map T.length (separators ++ takeWhile isWord rest))
      where
        (separators, rest) = break isWord clusters
    isWord = T.any (\c -> isAlphaNum c || c == '_')
    leftStep
      | inputLength - offset <= 1 = inputLength - offset
      | r : l : _ <- leftCharsReversed tsInputBuffer
      , asciiBoundary l r = 1
      | otherwise = Foldable.foldl' (\_ cluster -> T.length cluster) 0 (graphemes before)
    rightStep
      | offset <= 1 = offset
      | l : r : _ <- rightChars tsInputBuffer
      , asciiBoundary l r = 1
      | otherwise = clusterStep rightClusters
    clusterStep [] = 0
    clusterStep (cluster : _) = T.length cluster
    moveCaret count = (state { tsInputBuffer = moveCaretTo count tsInputBuffer }, [])
    backspace = edit leftStep 0 []
    edit removeLeft removeRight inserted =
      (state { tsInputBuffer = snapped, tsPromptHistoryIndex = Nothing }, [])
      where
        edited = editAtCaret removeLeft removeRight inserted tsInputBuffer
        snapped = case (rightChars edited, leftCharsReversed edited) of
          (r : _, l : _) | not (asciiBoundary l r) ->
            let skip = overshoot (promptLength edited - caretFromEnd edited) (graphemes (promptText edited))
            in moveCaretTo (caretFromEnd edited - skip) edited
          _ -> edited
        -- The edit can join a cluster across the caret. Advance to its end.
        overshoot remaining _ | remaining <= 0 = negate remaining
        overshoot remaining (cluster : rest) = overshoot (remaining - T.length cluster) rest
        overshoot _ [] = 0

-- | Key handling when the unified transcript panel is focused.
handleTranscriptKey :: UserKey -> TuiState -> (TuiState, [TuiAction])
handleTranscriptKey key state@TuiState{..} = case key of
    KeyUp -> selectTool (-1) (max 0 (tsSelectedToolIndex - 1))
    KeyEnd -> followLatest
    KeyDown | totalCards > 0 && (tsTranscriptScrollMode == FollowTail ||
              (tsTranscriptScrollMode == FollowSelectedTool && tsSelectedToolIndex == totalCards - 1)) -> followLatest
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
          (state { tsTranscript = emptyTranscript, tsConversation = [], tsSessionEpoch = tsSessionEpoch + 1, tsGoalState = Nothing, tsLastAchievedGoal = Nothing, tsRunTranscriptStart = Nothing, tsTranscriptScroll = 0, tsTranscriptScrollMode = FollowTail, tsSelectedToolIndex = 0, tsContextTokens = 0, tsTokenUsage = Nothing, tsUsageStatus = UsageVerified, tsStreamingReply = Nothing }, [])

    _ ->
      (state, [])
  where
    followLatest = (state { tsTranscriptScrollMode = FollowTail }, [])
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
  | delta < 0 && prevMode == FollowTail && maybe False ((<= 0) . tvTop) mViewport = (follow, Nothing)
  | delta > 0 && prevMode == FollowTail = (follow, Nothing)
  | delta > 0 && maybe False reachesEnd mViewport = (follow, Just ScrollToEnd)
  | otherwise = (browse, scrollByRows)
  where
    browse = state { tsTranscriptScrollMode = BrowseHistory }
    follow = state { tsTranscriptScrollMode = FollowTail }
    scrollByRows = Just (ScrollByRows delta)
    -- Returning to live output gives the button's row back to the viewport.
    reachesEnd viewport = tvIncludesTail viewport
      && tvTop viewport + delta >= max 0 (tvContentHeight viewport - tvHeight viewport - 1)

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
         { tsTranscript     = newTranscript
         , tsStatus         = newStatus
         , tsContextTokens  = newContextTokens
         , tsTokenUsage     = newUsage
         , tsUsageStatus    = newUsageStatus
         , tsStreamingReply = Nothing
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
      , tsStreamingReply = Nothing
      }

  EvWarning message -> appendWarning message state
  EvError err ->
    state
      { tsTranscript = appendTranscript [TiNotice ("Error: " <> err)] tsTranscript
      , tsStatus     = StatusError err
      , tsFocus      = FocusInput
      , tsTranscriptScrollMode = leaveToolFollow tsTranscriptScrollMode
      , tsPendingAsk = Nothing
      , tsStreamingReply = Nothing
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

  EvPartialResponse delta
    | T.null delta -> state
    | otherwise ->
        state { tsStreamingReply = Just (fromMaybe "" tsStreamingReply <> delta) }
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
