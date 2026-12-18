{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.TUI.State
  ( updateTui
  , handleUserKey
  , hasOverlay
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
import Hach.Inference (CostPolicy(..), InferenceInterface, ProviderCapabilities(..), interfaceName)
import Hach.Logout (LogoutProvider)
import Hach.Memory (ProjectInitializationResult(..))
import Hach.Skills (parseSkillInvocations, skillName)
import Hach.TUI.Conversation
  ( commitInterruptedCriticTurn
  , commitInterruptedTurn
  , compactVisibleConversation
  , criticAdmitPrompt
  , criticAttachPostToolContext
  , criticRecordAgentDone
  , criticRecordLlmResponse
  , criticRecordPermissionDenied
  , criticRecordStreamingPartial
  , criticRecordToolResult
  , demoteUnadmittedPrompt
  )
import Hach.TUI.Grapheme (graphemes)
import Hach.TUI.Models
import Hach.TUI.Prompt (PromptBuffer, caretFromEnd, editAtCaret, leftCharsReversed, moveCaretTo, promptLength, promptWidth, resizePrompt, rightChars, wrapPrompt)
import Hach.TUI.Theme (formatThemeNotice)
import Hach.TUI.Types
import Hach.TUI.UI (formatTokens)
import Hach.Types
  ( AgentEvent(..)
  , TurnEvent(..)
  , ToolEvent(..)
  , GoalEvent(..)
  , SessionPolicyEvent(..)
  , ExternalAgent(..)
  , externalAgentRunnerLabel
  , GoalState(..)
  , Message(..)
  , GoalStatus(..)
  , SessionTokenUsage(..)
  , TokenUsage(..)
  , ToolCall(..)
  , ToolExecutionOwner(..)
  , recordSessionUsage
  , contextSaturationPercent
  , effortLevelName
  , goalKickoff
  , goalStateAt
  , goalStatusText
  , goalSummaryText
  , initialGoalState
  , initialSessionTokenUsage
  , permissionModeName
  , picoToUsdDouble
  , PermissionMode(..)
  )
import Control.Applicative ((<|>))
import Data.Char (isAlphaNum)
import Data.Fixed (Pico)
import qualified Data.Foldable as Foldable
import Data.List (findIndex)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, maybeToList)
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

formatDiffResult :: Either T.Text T.Text -> T.Text
formatDiffResult = either
  ("Diff unavailable: " <>)
  (\diff -> if T.null (T.strip diff)
    then "Diff: no changes to tracked files against HEAD."
    else "Diff against HEAD:\n" <> T.stripEnd diff)

formatClipboardResult :: Either T.Text Int -> T.Text
formatClipboardResult = either
  ("Copy failed: " <>)
  (\chars -> "Copied last response to clipboard (" <> T.pack (show chars) <> " characters).")

-- | Report the outcome of an IO-backed slash command in the transcript.
applySlashCommandResult :: SlashCommandResult -> TuiState -> TuiState
applySlashCommandResult result state = case result of
  DiffResult outcome ->
    tell (formatDiffResult outcome)
  TaskListResult tasks ->
    tell ("Tasks:\n" <> T.stripEnd tasks)
  ClipboardResult outcome ->
    tell (formatClipboardResult outcome)
  SkillsReloaded catalog ->
    (tell ("Skills reloaded: " <> T.pack (show (Map.size catalog)) <> " available"))
      { tsSkills = catalog }
  where
    tell notice = appendNotice notice state

-- | Text of the most recent non-empty assistant reply, if any.
lastAssistantText :: TuiState -> Maybe T.Text
lastAssistantText = transcriptLastAssistant . tsTranscript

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
  EvSubmit prompt -> handleSubmitPrompt prompt state
  EvUserKey key -> handleUserKey key state
  EvHarness agentEv -> (handleAgentEvent agentEv (recordBilledUsage agentEv state), [])
  EvAsyncPreToolHookFailure sessionEpoch modelEpoch ->
    (handlePreToolHookFailure sessionEpoch modelEpoch state, [])
  EvConversation messages -> (handleConversationSync messages state, [])
  EvWorker runId workerEvent -> handleWorkerEvent runId workerEvent state
  EvGoalTick -> (state, [])
  EvProviderModels generation iface catalog ->
    (handleProviderModels generation iface catalog state, [])
  EvModelDiscoveryDone generation -> (handleModelDiscoveryDone generation state, [])

handlePreToolHookFailure :: Int -> Int -> TuiState -> TuiState
handlePreToolHookFailure sessionEpoch modelEpoch state
  | sessionEpoch == tsSessionEpoch state && modelEpoch == tsModelEpoch state =
      appendWarning preToolHookFailureMessage state
  | otherwise = state

handleConversationSync :: [Message] -> TuiState -> TuiState
handleConversationSync messages state
  | tsCancelRequested state = state
  | otherwise = state
      { tsConversation = messages
      , tsCriticHistory = messages
      , tsRunTranscriptStart = Nothing
      , tsActiveCriticTurn = Nothing
      , tsTranscript = maybe (tsTranscript state) (`transcriptCommitToolContexts` tsTranscript state)
          (workerGeneration (tsRunState state))
      }

handleWorkerEvent :: Int -> WorkerEvent -> TuiState -> (TuiState, [TuiAction])
handleWorkerEvent runId workerEvent state
  | runId < tsSessionFirstRunId state = (state, [])
  | tsRunState state == RunActive runId = handleActiveWorkerEvent runId workerEvent state
  | otherwise = (handleStaleWorkerEvent workerEvent state, [])

handleStaleWorkerEvent :: WorkerEvent -> TuiState -> TuiState
handleStaleWorkerEvent = \case
  WorkerAgent agentEv -> recordBilledUsage agentEv
  WorkerCheckpoint{} -> id
  WorkerCheckpointWritten -> id
  WorkerGoalResolved{} -> id
  WorkerFinished{} -> id
  WorkerGoalFinished{} -> id

handleActiveWorkerEvent :: Int -> WorkerEvent -> TuiState -> (TuiState, [TuiAction])
handleActiveWorkerEvent runId workerEvent state = case workerEvent of
  WorkerAgent agentEv ->
    (applyWorkerEvent agentEv (recordBilledUsage agentEv state), [])
  WorkerCheckpoint messages criticMessages ->
    (applyWorkerCheckpoint runId messages criticMessages state, [])
  WorkerCheckpointWritten ->
    (state, [])
  WorkerGoalResolved goal history criticHistory goalEvents ->
    (applyWorkerGoalResolved runId goal history criticHistory goalEvents state, [])
  WorkerFinished mHistories terminal ->
    finishRun runId [] mHistories terminal state
  WorkerGoalFinished goalEvents mHistories terminal ->
    finishRun runId goalEvents mHistories terminal state

applyWorkerCheckpoint :: Int -> [Message] -> [Message] -> TuiState -> TuiState
applyWorkerCheckpoint runId messages criticMessages state
  | not (tsRunUsesGoal state), msg : _ <- reverse messages, isGoalGuidanceMessage msg = state
  | otherwise =
      let nextStart = transcriptLength (tsTranscript state)
      in (admitPrompt state)
           { tsConversation = messages
           , tsCriticHistory = criticMessages
           , tsRunTranscriptStart = Just nextStart
           , tsActiveCriticTurn = Just emptyActiveCriticTurn
           , tsTranscript = transcriptCommitToolContexts runId (tsTranscript state)
           }

applyWorkerGoalResolved :: Int -> GoalState -> [Message] -> [Message] -> [AgentEvent] -> TuiState -> TuiState
applyWorkerGoalResolved runId goal history criticHistory goalEvents state
  | not (tsRunUsesGoal state) = state
  | otherwise =
      let resolved = foldl (flip applyWorkerEvent) (admitPrompt state) (goalEvents ++ [EvGoalUpdated goal])
      in resolved
           { tsConversation = history
           , tsCriticHistory = criticHistory
           , tsRunTranscriptStart = Nothing
           , tsActiveCriticTurn = Nothing
           , tsTranscript = transcriptCommitToolContexts runId (tsTranscript resolved)
           }

handleProviderModels :: Int -> InferenceInterface -> ProviderModels -> TuiState -> TuiState
handleProviderModels generation iface catalog state
  | generation /= tsCatalogGeneration state = state
  | otherwise = updated { tsPicker = reselectPickerModel state updated (tsPicker state) }
  where
    prevCatalog = Map.lookup iface (tsModelCatalogs state)
    merged = mergeProviderCatalog prevCatalog catalog
    sameEndpoint = fmap pmEndpoint prevCatalog == Just (pmEndpoint merged)
    updated = state
      { tsModelCatalogs = Map.insert iface merged (tsModelCatalogs state)
      , tsModelLimits =
          updateProviderModelLimits (iface == tsProvider state) sameEndpoint catalog merged (tsModelLimits state)
      }

reselectPickerModel :: TuiState -> TuiState -> Maybe SessionPicker -> Maybe SessionPicker
reselectPickerModel oldState newState = \case
  Just (PickModel query index) ->
    let selected = listToMaybe (drop index (tuiModelChoices oldState query))
        rows = tuiModelChoices newState query
        nextIndex = selected >>= \old -> findIndex (sameModelChoice old) rows
    in Just (PickModel query (fromMaybe 0 nextIndex))
  other -> other

sameModelChoice :: ModelChoice -> ModelChoice -> Bool
sameModelChoice (ListedModel a _) (ListedModel b _) = a == b
sameModelChoice a b = a == b

handleModelDiscoveryDone :: Int -> TuiState -> TuiState
handleModelDiscoveryDone generation state
  | generation == tsCatalogGeneration state = state { tsDiscoveringModels = False }
  | otherwise = state

applyWorkerEvent :: AgentEvent -> TuiState -> TuiState
applyWorkerEvent event state = case event of
  EvGoalUpdated{} | not (tsRunUsesGoal state) -> state
  EvGoalMessage{} | not (tsRunUsesGoal state) -> state
  _ -> handleAgentEvent event state

finishRun :: Int -> [AgentEvent] -> Maybe ([Message], [Message]) -> AgentEvent -> TuiState -> (TuiState, [TuiAction])
finishRun runId goalEvents mHistories terminal state =
  let reported = foldl (flip applyWorkerEvent) state goalEvents
      ended0 = handleAgentEvent terminal reported
      ended = if tsPromptAdmitted ended0 then ended0 else revertBlockedPrompt ended0
      (nextConv, nextCritic) = fromMaybe (tsConversation state, tsCriticHistory state) mHistories
      finished = ended
        { tsRunState = RunIdle runId
        , tsRunUsesGoal = False
        , tsPromptAdmitted = True
        , tsRunTranscriptStart = Nothing
        , tsActiveCriticTurn = Nothing
        , tsConversation = nextConv
        , tsCriticHistory = nextCritic
        , tsTranscript = case mHistories of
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
recordBilledUsage event state =
  let (displayedUsage, spent) = recordSessionUsage event (tsDisplayedSessionTokens state)
  in state
      { tsDisplayedSessionTokens = displayedUsage
      , tsIncurredSpendUsd       = tsIncurredSpendUsd state + spent
      }

-- | Whether the agent harness is currently busy running an inference turn or tool.
isBusy :: TuiStatus -> Bool
isBusy = \case
  StatusThinking               -> True
  StatusRunningTool _          -> True
  StatusAwaitingPermission _   -> True
  _                            -> False

formatCapacityPart :: Int -> Maybe Int -> T.Text
formatCapacityPart contextTokens = \case
  Just limit | limit > 0 ->
    let pct = contextSaturationPercent contextTokens limit
    in " — " <> formatTokens contextTokens <> "/" <> formatTokens limit <> " capacity (" <> T.pack (show pct) <> "%)"
  _ ->
    " — " <> formatTokens contextTokens <> "/? capacity"

formatContextCostLine :: Int -> Maybe Int -> Maybe TokenUsage -> T.Text
formatContextCostLine contextTokens mLimit mUsage =
  let capacityPart = formatCapacityPart contextTokens mLimit
  in case mUsage of
    Just TokenUsage{..} ->
      let cachePart = if tuCachedTokens > 0 then ", " <> formatTokens tuCachedTokens <> " cached" else ""
          costPart = maybe "" (\c -> ", $" <> T.pack (printf "%.4f" (picoToUsdDouble c))) tuCost
      in "Tokens: " <> formatTokens contextTokens <> " in context window (" <>
         formatTokens tuPromptTokens <> " prompt" <> cachePart <> ", " <>
         formatTokens tuCompletionTokens <> " completion" <> costPart <> ")" <> capacityPart
    Nothing ->
      "Tokens: " <> formatTokens contextTokens <> " in context window" <> capacityPart

formatSessionCostLine :: SessionTokenUsage -> T.Text
formatSessionCostLine stu =
  let optPart n label = if n > 0 then ", " <> formatTokens n <> " " <> label else ""
      cachePart = optPart (stuCachedTokens stu) "cached"
      evalPart = optPart (stuEvaluationTokens stu) "goal-eval"
      criticPart = formatCriticCostPart stu
  in "Session Cumulative: " <> formatTokens (stuTotalTokens stu) <> " tokens (" <>
     formatTokens (stuPromptTokens stu) <> " prompt" <> cachePart <> ", " <>
     formatTokens (stuCompletionTokens stu) <> " completion" <> evalPart <> criticPart <> ")"

formatCriticCostPart :: SessionTokenUsage -> T.Text
formatCriticCostPart stu = case (stuCriticTokens stu > 0, stuCriticCost stu) of
  (True, Just c) | c > 0 ->
    ", " <> formatTokens (stuCriticTokens stu) <> " critic ($" <> T.pack (printf "%.4f" (picoToUsdDouble c)) <> ")"
  (True, _) ->
    ", " <> formatTokens (stuCriticTokens stu) <> " critic"
  (False, Just c) | c > 0 ->
    ", critic ($" <> T.pack (printf "%.4f" (picoToUsdDouble c)) <> ")"
  (False, _) -> ""

formatApiCostLine :: Maybe Pico -> CostPolicy -> T.Text
formatApiCostLine (Just c) _ = "\nReported API Cost: $" <> T.pack (printf "%.4f" (picoToUsdDouble c))
formatApiCostLine Nothing CostReportedOnly =
  "\nAPI Cost: not reported by the endpoint (no estimate is made)"

-- | Format a comprehensive cost and token breakdown report.
formatCostReport :: TuiState -> T.Text
formatCostReport state@TuiState{..} =
  formatContextCostLine tsContextTokens (tuiContextBudget state) tsTokenUsage
    <> "\n" <> formatSessionCostLine tsDisplayedSessionTokens
    <> formatApiCostLine (stuTotalCost tsDisplayedSessionTokens) tsCostPolicy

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

initialPromptAdmitted :: TuiState -> Bool
initialPromptAdmitted state = case pcToolOwner (tsProviderCaps state) of
  HachOwnedTools       -> False
  ExternalAgentTools{} -> True

settlePriorRun :: TuiState -> TuiState
settlePriorRun state = case tsRunState state of
  RunIdle _ -> state { tsTranscript = transcriptCancelUnresolved (tsTranscript state) }
  RunActive _
    | tsPromptAdmitted state -> commitActiveTurnOnInterrupt state
    | otherwise -> revertBlockedPrompt state

startRun :: [TranscriptItem] -> T.Text -> TuiState -> (TuiState, [TuiAction])
startRun items prompt state =
  let settled = settlePriorRun state
      baseTranscript = tsTranscript settled
      runStart = transcriptLength baseTranscript
  in ( settled
         { tsRunState = RunActive (generation + 1)
         , tsRunTranscriptStart = Just runStart
         , tsActiveCriticTurn = Just (startActiveCriticTurn prompt)
         , tsRunUsesGoal = isJust (activeTuiGoal settled)
         , tsQueuedGoal = False
         , tsPromptAdmitted = initialPromptAdmitted settled
         , tsTranscript = appendTranscript items baseTranscript
         , tsTranscriptScrollMode = FollowTail
         , tsStatus = StatusThinking
         , tsCancelRequested = False
         , tsPendingAsk = Nothing
         , tsStreamingReply = Nothing
         }
     , [ActionRunAgent prompt]
     )
  where
    generation = runStateGeneration (tsRunState state)

workerGeneration :: RunState -> Maybe Int
workerGeneration (RunActive n) = Just n
workerGeneration (RunIdle _) = Nothing

stopRun :: RunState -> RunState
stopRun (RunActive n) = RunIdle n
stopRun idle = idle

isGoalGuidanceMessage :: Message -> Bool
isGoalGuidanceMessage = \case
  GoalGuidanceMsg{} -> True
  SystemMsg{}       -> False
  UserMsg{}         -> False
  GoalNoticeMsg{}   -> False
  AssistantMsg{}    -> False
  ToolMsg{}         -> False
  ToolOutcomeMsg{}  -> False

dropTrailingGoalGuidance :: [Message] -> [Message]
dropTrailingGoalGuidance msgs = case reverse msgs of
  msg : rest | isGoalGuidanceMessage msg -> reverse rest
  _ -> msgs

-- A detached worker's proposed next prompt is no longer part of the session.
retireGoalPrompt :: TuiState -> TuiState
retireGoalPrompt state = state
  { tsConversation = dropTrailingGoalGuidance (tsConversation state)
  , tsCriticHistory = dropTrailingGoalGuidance (tsCriticHistory state)
  }

confirmPendingGoal :: TuiState -> TuiState
confirmPendingGoal state
  | tsRunUsesGoal state = state { tsPendingGoalPrev = Nothing }
  | otherwise = state

admitPrompt :: TuiState -> TuiState
admitPrompt state = (confirmPendingGoal state) { tsPromptAdmitted = True }

admitPromptWith :: T.Text -> TuiState -> TuiState
admitPromptWith effectivePrompt state =
  (admitPrompt state)
    { tsTranscript = transcriptAdmitUserPrompt (tsRunTranscriptStart state) effectivePrompt (tsTranscript state)
    , tsActiveCriticTurn = fmap (criticAdmitPrompt effectivePrompt) (tsActiveCriticTurn state)
    }

activateGoal :: Double -> T.Text -> TuiState -> (TuiState, [TuiAction])
activateGoal now condition state =
  let prevGoal = fromMaybe (tsGoalState state) (tsPendingGoalPrev state)
      activated = appendNotice ("Goal set: " <> condition)
        (retireGoalPrompt state)
          { tsGoalState = Just (goalStateAt now (initialGoalState condition))
          , tsPendingGoalPrev = Just prevGoal
          }
  in case tsRunState state of
    RunIdle _ -> startGoalRun condition activated
    RunActive _ -> (activated { tsRunUsesGoal = False, tsQueuedGoal = True }, [ActionDetachGoal])

startGoalRun :: T.Text -> TuiState -> (TuiState, [TuiAction])
startGoalRun condition state =
  let kickoff = goalKickoff condition
      (started, _) = startRun [TiUser kickoff] kickoff state
  in (started, [ActionKickoffGoal kickoff])

type SlashHandler = TuiState -> (TuiState, [TuiAction])

providerExternalAgent :: TuiState -> Maybe ExternalAgent
providerExternalAgent state = case pcToolOwner (tsProviderCaps state) of
  ExternalAgentTools owner -> Just owner
  HachOwnedTools -> Nothing

providerRunnerLabel :: TuiState -> T.Text
providerRunnerLabel = maybe "Hach" externalAgentRunnerLabel . providerExternalAgent

cmdNotice :: T.Text -> SlashHandler
cmdNotice notice state = (appendNotice notice state, [])

cmdAction :: TuiAction -> SlashHandler
cmdAction action state = (state, [action])

exactSlashCommands :: Map.Map T.Text SlashHandler
exactSlashCommands = Map.fromList
  [ ("/clear", cmdClearSession)
  , ("/new", cmdClearSession)
  , ("/logout", cmdLogout)
  , ("/help", \s -> (s { tsShowHelp = True }, []))
  , ("/cost reset", cmdCostReset)
  , ("/cost clear", cmdCostReset)
  , ("/cost", \s -> (appendNotice (formatCostReport s) s, []))
  , ("/compact", cmdCompact)
  , ("/exit", cmdQuit)
  , ("/quit", cmdQuit)
  , ("/model", openModelPicker "")
  , ("/models", openModelPicker "")
  , ("/model list", openModelPicker "")
  , ("/model next", cycleModel)
  , ("/model favorite", cmdModelFavorite)
  , ("/effort", \s -> whenModelIdle s [ActionEffort Nothing])
  , ("/config", cmdConfig)
  , ("/context", cmdContext)
  , ("/resume", cmdResume)
  , ("/plan", cmdPlan)
  , ("/diff", cmdAction ActionShowDiff)
  , ("/tasks", cmdAction ActionListTasks)
  , ("/theme", \s -> (appendNotice (formatThemeNotice (tsTheme s) (tsActiveTheme s) (tsThemeSource s)) s, []))
  , ("/status", cmdStatus)
  , ("/memory", \s -> (appendNotice (memoryNotice (tsProjectInstructions s)) s, []))
  , ("/init", cmdAction ActionInitializeProject)
  , ("/permissions", cmdPermissions)
  , ("/fewer-permission-prompts", cmdAcceptEdits)
  , ("/doctor", cmdNotice "/doctor is not implemented: no health checks were run.")
  , ("/copy", cmdCopy)
  , ("/reload-skills", cmdAction ActionReloadSkills)
  , ("/mcp", cmdNotice "/mcp is not implemented: Hach does not connect to MCP servers yet.")
  , ("/plugin", cmdNotice "/plugin is not implemented: Hach has no plugin system yet.")
  ]

prefixSlashCommands :: [(T.Text, T.Text -> SlashHandler)]
prefixSlashCommands =
  [ ("/logout ", const (cmdNotice "Run /logout and choose a provider."))
  , ("/model list ", openModelPicker . T.strip)
  , ("/model ", cmdSelectModel)
  , ("/effort ", \effort s -> whenModelIdle s [ActionEffort (Just (T.strip effort))])
  , ("/theme ", cmdSetTheme . T.strip)
  ]

lookupPrefixCommand :: T.Text -> Maybe SlashHandler
lookupPrefixCommand trimmed =
  listToMaybe [handler arg | (prefix, handler) <- prefixSlashCommands, Just arg <- [T.stripPrefix prefix trimmed]]

-- | Handle submitting a user task prompt.
handleSubmitPrompt :: T.Text -> TuiState -> (TuiState, [TuiAction])
handleSubmitPrompt rawPrompt state
  | T.null trimmed = (state, [])
  | Just handler <- Map.lookup trimmed exactSlashCommands = handler submitted
  | Just handler <- lookupPrefixCommand trimmed = handler submitted
  | Just command <- parseGoalCommand trimmed = handleGoalCommand command submitted
  | otherwise = submitUserPrompt trimmed submitted
  where
    trimmed = T.strip rawPrompt
    submitted = rememberPrompt trimmed state

resetConversationSession :: TuiState -> TuiState
resetConversationSession state = state
  { tsTranscript = emptyTranscript
  , tsConversation = []
  , tsCriticHistory = []
  , tsSessionEpoch = tsSessionEpoch state + 1
  , tsSessionFirstRunId = runStateGeneration (tsRunState state) + 1
  , tsTranscriptScroll = 0
  , tsTranscriptScrollMode = FollowTail
  , tsSelectedToolIndex = 0
  , tsGoalState = Nothing
  , tsPendingGoalPrev = Nothing
  , tsLastAchievedGoal = Nothing
  , tsRunTranscriptStart = Nothing
  , tsActiveCriticTurn = Nothing
  , tsPromptAdmitted = True
  , tsContextTokens = 0
  , tsTokenUsage = Nothing
  , tsUsageStatus = UsageVerified
  , tsStreamingReply = Nothing
  }

cmdClearSession :: SlashHandler
cmdClearSession state =
  let busy = isBusy (tsStatus state)
      cleared = (resetConversationSession state)
        { tsRunState = stopRun (tsRunState state)
        , tsRunUsesGoal = False
        , tsQueuedGoal = False
        , tsStatus = if busy then StatusIdle else tsStatus state
        , tsCancelRequested = busy
        , tsPendingAsk = Nothing
        }
  in (cleared, [ActionCancelAgent | busy])

cmdLogout :: SlashHandler
cmdLogout state = case tsRunState state of
  RunIdle _ -> (state, [ActionListLogouts])
  RunActive _ -> (appendNotice "Wait for the current turn to finish before signing out." state, [])

cmdCostReset :: SlashHandler
cmdCostReset state =
  ( appendNotice "Session token usage reset to 0."
      state { tsDisplayedSessionTokens = initialSessionTokenUsage }
  , []
  )

cmdCompact :: SlashHandler
cmdCompact state
  | not (pcSupportsCompaction (tsProviderCaps state)) =
      cmdNotice ("Context compaction is managed by " <> providerRunnerLabel state <> " for this provider.") state
  | not (tsPromptAdmitted state) =
      cmdNotice "Wait for the pending prompt check to finish before compacting." state
  | otherwise =
      let compacted = compactVisibleConversation state
          compactions
            | tsConversation compacted /= tsConversation state = tsManualCompactions compacted + 1
            | otherwise = tsManualCompactions compacted
      in (compacted { tsManualCompactions = compactions }, [])

cmdQuit :: SlashHandler
cmdQuit state = (state { tsShouldQuit = True }, [ActionQuit])

cmdModelFavorite :: SlashHandler
cmdModelFavorite state
  | validModelId (tsModelName state) = (state, [ActionToggleFavorite (tuiModelTarget state)])
  | otherwise = cmdNotice "Choose a named model before saving a favorite." state

cmdSelectModel :: T.Text -> SlashHandler
cmdSelectModel model state = case modelTarget (tsProvider state) model of
  Just target -> whenModelIdle state [ActionSelectModel target]
  Nothing -> cmdNotice "Usage: /model [PROVIDER] MODEL_ID" state

cmdConfig :: SlashHandler
cmdConfig state =
  let runnerPart = maybe "" ((", Tool runner: " <>) . externalAgentRunnerLabel) (providerExternalAgent state)
      effort = maybe "default" effortLevelName (tsEffort state)
      notice = "Configuration: provider=" <> interfaceName (tsProvider state)
        <> ", model=" <> tsModelName state
        <> ", effort=" <> effort
        <> ", maxTurns=" <> renderMaxTurns (tsMaxTurns state)
        <> runnerPart
  in cmdNotice notice state

cmdContext :: SlashHandler
cmdContext state =
  cmdNotice ("Context tokens: " <> formatTokens (tsContextTokens state) <> " tracked") state

cmdResume :: SlashHandler
cmdResume state
  | providerExternalAgent state == Just GrokAgent =
      cmdNotice "Grok Build session resume is unsupported." state
  | otherwise =
      cmdNotice "/resume is not available inside the TUI. Restart with hach --continue to resume the latest session in this workspace, or hach --session-id <ID> for a specific one." state

cmdPlan :: SlashHandler
cmdPlan state
  | pcSupportsHachPermissions (tsProviderCaps state) =
      ( appendNotice "Plan mode activated. Read-only actions allowed."
          state { tsPermissionMode = ModePlan }
      , [ActionSetPermissionMode ModePlan]
      )
  | otherwise =
      cmdNotice ("Plan mode is not supported when " <> providerRunnerLabel state <> " runs tools.") state

cmdStatus :: SlashHandler
cmdStatus state =
  let runnerPart = maybe "" ((" | Tool runner: " <>) . externalAgentRunnerLabel) (providerExternalAgent state)
      busyLabel = if isBusy (tsStatus state) then "busy" else "idle"
      notice = "Status: " <> busyLabel
        <> " | Model: " <> tsModelName state
        <> " | Turn: " <> T.pack (show (tsCurrentTurn state)) <> "/" <> renderMaxTurns (tsMaxTurns state)
        <> runnerPart
      goalLine = maybe "" (\goal -> "\nGoal active (" <> goalSummaryText goal <> "): " <> gsCondition goal) (activeTuiGoal state)
  in cmdNotice (notice <> goalLine) state

cmdPermissions :: SlashHandler
cmdPermissions state
  | pcSupportsHachPermissions (tsProviderCaps state) =
      cmdNotice ("Permissions policy: " <> permissionModeName (tsPermissionMode state)) state
  | otherwise =
      cmdNotice ("Permission rules are managed by " <> providerRunnerLabel state <> " for this provider.") state

cmdAcceptEdits :: SlashHandler
cmdAcceptEdits state
  | pcSupportsHachPermissions (tsProviderCaps state) =
      ( appendNotice "Permissions set to acceptEdits: Auto-approving file edits."
          state { tsPermissionMode = ModeAcceptEdits }
      , [ActionSetPermissionMode ModeAcceptEdits]
      )
  | otherwise =
      cmdNotice ("Permission rules are managed by " <> providerRunnerLabel state <> " for this provider.") state

cmdCopy :: SlashHandler
cmdCopy state = case lastAssistantText state of
  Just reply -> (state, [ActionCopyToClipboard reply])
  Nothing -> cmdNotice "Nothing to copy: there is no assistant response yet." state

cmdSetTheme :: T.Text -> SlashHandler
cmdSetTheme arg state = case T.toLower (T.strip arg) of
  "dark" ->
    let next = state { tsActiveTheme = DarkTheme, tsThemeSource = ThemeFromSession }
    in cmdNotice (formatThemeNotice (tsTheme next) DarkTheme ThemeFromSession) next
  "light" ->
    let next = state { tsActiveTheme = LightTheme, tsThemeSource = ThemeFromSession }
    in cmdNotice (formatThemeNotice (tsTheme next) LightTheme ThemeFromSession) next
  "auto" ->
    let (polarity, source) = maybe (DarkTheme, ThemeDefault) (fmap ThemeFromDetection) (tsDetectedTheme state)
        next = state { tsActiveTheme = polarity, tsThemeSource = source }
    in cmdNotice (formatThemeNotice (tsTheme next) polarity source) next
  _ ->
    cmdNotice "Usage: /theme dark | light | auto" state

handleGoalCommand :: GoalCommand -> SlashHandler
handleGoalCommand command state
  | not (pcSupportsGoals (tsProviderCaps state)) =
      cmdNotice ("/goal is not supported when " <> providerRunnerLabel state <> " runs tools.") state
  | otherwise = case command of
      GoalStatusQuery -> cmdNotice (goalStatusText (activeTuiGoal state <|> tsLastAchievedGoal state)) state
      ClearGoal -> clearGoal state
      InvalidGoal notice -> cmdNotice notice state
      SetGoal condition -> (state, [ActionSetGoal condition])

clearUnconfirmedGoal :: TuiState -> TuiState
clearUnconfirmedGoal state =
  let (restoredGoal, nextPending) = restoreUnconfirmedGoal state
  in state
       { tsGoalState = restoredGoal
       , tsPendingGoalPrev = nextPending
       , tsQueuedGoal = False
       }

submitUserPrompt :: T.Text -> SlashHandler
submitUserPrompt trimmed state =
  let (_, invokedSkills) = parseSkillInvocations (tsSkills state) trimmed
      skillNotices = [DiNotice ("Activated skill: " <> skillName s) | s <- invokedSkills]
  in startRun (DiUser trimmed : skillNotices) trimmed (clearUnconfirmedGoal state)

clearGoal :: TuiState -> (TuiState, [TuiAction])
clearGoal state = case activeTuiGoal state of
  Nothing -> (appendNotice "No goal set" state, [])
  Just goal ->
    let cleared = appendNotice ("Goal cleared: " <> gsCondition goal) (retireGoalPrompt state)
          { tsGoalState = Nothing, tsPendingGoalPrev = Nothing, tsRunUsesGoal = False, tsQueuedGoal = False }
    in (cleared, [ActionDetachGoal | tsRunUsesGoal state])

leaveToolFollow :: TranscriptScrollMode -> TranscriptScrollMode
leaveToolFollow FollowSelectedTool = BrowseHistory
leaveToolFollow mode = mode

restoreUnconfirmedGoal :: TuiState -> (Maybe GoalState, Maybe (Maybe GoalState))
restoreUnconfirmedGoal state = case tsPendingGoalPrev state of
  Just priorGoal | tsRunUsesGoal state || tsQueuedGoal state -> (priorGoal, Nothing)
  Nothing | tsQueuedGoal state -> (Nothing, Nothing)
  other -> (tsGoalState state, other)

commitActiveTurnOnInterrupt :: TuiState -> TuiState
commitActiveTurnOnInterrupt state =
  let partialItems = case tsStreamingReply state of
        Just partial | not (T.null (T.strip partial)) -> [TiAssistant partial]
        _ -> []
      cancelledTranscript = transcriptCancelUnresolved (appendTranscript partialItems (tsTranscript state))
      committedConversation =
        commitInterruptedTurn (tsRunTranscriptStart state) cancelledTranscript (tsConversation state)
      activeCritic = criticRecordStreamingPartial (tsStreamingReply state) <$> tsActiveCriticTurn state
      committedCritic =
        commitInterruptedCriticTurn activeCritic (tsCriticHistory state)
  in state
       { tsTranscript = cancelledTranscript
       , tsConversation = committedConversation
       , tsCriticHistory = committedCritic
       }

interruptRun :: TuiStatus -> TuiState -> TuiState
interruptRun status state =
  let base = if tsPromptAdmitted state
               then commitActiveTurnOnInterrupt state
               else revertBlockedPrompt state
      (restoredGoal, nextPending) = restoreUnconfirmedGoal base
  in base
       { tsRunState = stopRun (tsRunState base)
       , tsRunTranscriptStart = Nothing
       , tsActiveCriticTurn = Nothing
       , tsGoalState = restoredGoal
       , tsPendingGoalPrev = nextPending
       , tsRunUsesGoal = False
       , tsQueuedGoal = False
       , tsPromptAdmitted = True
       , tsCancelRequested = True
       , tsStatus = status
       , tsFocus = FocusInput
       , tsTranscriptScrollMode = leaveToolFollow (tsTranscriptScrollMode base)
       , tsPendingAsk = Nothing
       , tsStreamingReply = Nothing
       }

-- | Process user keypress events.
handleUserKey :: UserKey -> TuiState -> (TuiState, [TuiAction])
handleUserKey key state =
  fromMaybe (handleOverlayOrFocusKey key state) (handleGlobalKey key state)

handleGlobalKey :: UserKey -> TuiState -> Maybe (TuiState, [TuiAction])
handleGlobalKey key state@TuiState{..} = case key of
  KeyCtrl 'q' -> Just (state { tsShouldQuit = True }, [ActionQuit])
  KeyCtrl 'c'
    | isBusy tsStatus ->
        Just (interruptRun (StatusError "Turn cancelled by user.") state, [ActionCancelAgent])
    | otherwise -> Just (state { tsShouldQuit = True }, [ActionQuit])
  KeyEsc -> Just (handleEscKey state)
  _ -> Nothing

handleEscKey :: TuiState -> (TuiState, [TuiAction])
handleEscKey state@TuiState{..}
  | isJust tsGoalTrustPrompt = declineGoalTrust state
  | isJust tsPicker = (state { tsPicker = Nothing }, [])
  | tsShowHelp && isNothing tsPendingAsk = (state { tsShowHelp = False }, [])
  | isBusy tsStatus = (interruptRun (StatusError "Turn cancelled by user.") state, [ActionCancelAgent])
  | otherwise = (state, [])

handleOverlayOrFocusKey :: UserKey -> TuiState -> (TuiState, [TuiAction])
handleOverlayOrFocusKey key state =
  fromMaybe handleUnaskedKey (overlayHandler state) key state

hasOverlay :: TuiState -> Bool
hasOverlay = isJust . overlayHandler

overlayHandler :: TuiState -> Maybe (UserKey -> TuiState -> (TuiState, [TuiAction]))
overlayHandler TuiState{..}
  | Just prompt <- tsPendingAsk = Just (`handlePermissionKey` prompt)
  | Just prompt <- tsGoalTrustPrompt = Just (`handleGoalTrustKey` prompt)
  | Just picker <- tsPicker = Just (`handlePicker` picker)
  | tsShowHelp = Just handleHelpKey
  | otherwise = Nothing

handleGoalTrustKey :: UserKey -> GoalTrustPrompt -> TuiState -> (TuiState, [TuiAction])
handleGoalTrustKey key prompt state = case key of
  KeyChar c | c `elem` ['y', 'Y'] -> (state, [ActionApproveGoalTrust prompt])
            | c `elem` ['n', 'N'] -> declineGoalTrust state
  _ -> (state, [])

declineGoalTrust :: TuiState -> (TuiState, [TuiAction])
declineGoalTrust state = (appendNotice "Workspace trust declined." state { tsGoalTrustPrompt = Nothing }, [])

handleHelpKey :: UserKey -> TuiState -> (TuiState, [TuiAction])
handleHelpKey key state = case key of
  KeyF1 -> (state { tsShowHelp = False }, [])
  KeyChar '?' -> (state { tsShowHelp = False }, [])
  _ -> (state, map ActionScrollHelp (maybeToList (overlayScrollDelta key)))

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

clampPickerIndex :: Int -> Int -> Int
clampPickerIndex count = max 0 . min (count - 1)

setModelPicker :: T.Text -> Int -> TuiState -> (TuiState, [TuiAction])
setModelPicker query index state = (state { tsPicker = Just (PickModel query index) }, [])

isInlineQueryChar :: Char -> Bool
isInlineQueryChar c = c /= '\n' && c /= '\t'

handlePicker :: UserKey -> SessionPicker -> TuiState -> (TuiState, [TuiAction])
handlePicker key picker state = case picker of
  PickModel query index -> handleModelPickerKey key query index state
  PickLogout providers index -> handleLogoutPickerKey key providers index state
  PickEffort index -> handleEffortPickerKey key index state

handleModelPickerKey :: UserKey -> T.Text -> Int -> TuiState -> (TuiState, [TuiAction])
handleModelPickerKey key query index state
  | Just delta <- overlayScrollDelta key =
      setModelPicker query (clampPickerIndex (length rows) (index + delta)) state
  | otherwise = case key of
      KeyEnter -> selectModelChoice selected state
      KeyTab -> toggleSelectedFavorite selected state
      _ -> editModelPickerQuery key query state
  where
    rows = tuiModelChoices state query
    selected = listToMaybe (drop index rows)

selectModelChoice :: Maybe ModelChoice -> TuiState -> (TuiState, [TuiAction])
selectModelChoice choice state = case choice of
  Just (ListedModel target _) -> whenModelIdle state { tsPicker = Nothing } [ActionSelectModel target]
  Just (ManualModel iface) -> setModelPicker (interfaceName iface <> ":") 0 state
  Nothing -> (state, [])

toggleSelectedFavorite :: Maybe ModelChoice -> TuiState -> (TuiState, [TuiAction])
toggleSelectedFavorite (Just (ListedModel target _)) state = (state, [ActionToggleFavorite target])
toggleSelectedFavorite _ state = (state, [])

editModelPickerQuery :: UserKey -> T.Text -> TuiState -> (TuiState, [TuiAction])
editModelPickerQuery key query state = case key of
  KeyBackspace -> setModelPicker (T.dropEnd 1 query) 0 state
  KeyCtrl 'u' -> setModelPicker "" 0 state
  KeyChar c | T.length query < 220 && c /= '\n' -> setModelPicker (T.snoc query c) 0 state
  KeyPaste text -> setModelPicker (T.take 220 (query <> T.takeWhile isInlineQueryChar text)) 0 state
  _ -> (state, [])

handleLogoutPickerKey :: UserKey -> NonEmpty.NonEmpty LogoutProvider -> Int -> TuiState -> (TuiState, [TuiAction])
handleLogoutPickerKey key providers index state = case key of
  KeyEnter | provider : _ <- drop index (NonEmpty.toList providers) ->
    (state { tsPicker = Nothing }, [ActionLogout provider])
  _ | Just delta <- overlayScrollDelta key ->
      (state { tsPicker = Just (PickLogout providers (clampPickerIndex (length providers) (index + delta))) }, [])
    | otherwise -> (state, [])

handleEffortPickerKey :: UserKey -> Int -> TuiState -> (TuiState, [TuiAction])
handleEffortPickerKey key index state = case key of
  KeyEnter | effort : _ <- drop index choices ->
    whenModelIdle state { tsPicker = Nothing }
      [ActionEffort (Just (maybe "default" effortLevelName effort))]
  _ | Just delta <- overlayScrollDelta key ->
      (state { tsPicker = Just (PickEffort (clampPickerIndex (length choices) (index + delta))) }, [])
    | otherwise -> (state, [])
  where
    choices = tuiEffortChoices state

overlayScrollDelta :: UserKey -> Maybe Int
overlayScrollDelta = \case
  KeyUp         -> Just (-1)
  KeyDown       -> Just 1
  KeyPageUp     -> Just (-5)
  KeyPageDown   -> Just 5
  KeyScrollUp   -> Just (-3)
  KeyScrollDown -> Just 3
  _             -> Nothing

permissionDecisionKey :: UserKey -> Maybe Bool
permissionDecisionKey key = lookup key
  [ (KeyChar 'y', True)
  , (KeyChar 'Y', True)
  , (KeyEnter, True)
  , (KeyChar 'n', False)
  , (KeyChar 'N', False)
  ]

handlePermissionKey :: UserKey -> PermissionPrompt -> TuiState -> (TuiState, [TuiAction])
handlePermissionKey key prompt state = case overlayScrollDelta key of
  Just delta -> (state, [ActionScrollPermission (ppId prompt) delta])
  Nothing -> maybe (state, []) respond (permissionDecisionKey key)
  where
    respond approved =
      let nextStatus = if approved then StatusRunningTool (ppTool prompt) else StatusThinking
      in ( state { tsPendingAsk = Nothing, tsStatus = nextStatus }
         , [ActionRespondPermission (ppId prompt) approved]
         )

unaskedKeyBindings :: [(UserKey, TuiState -> (TuiState, [TuiAction]))]
unaskedKeyBindings =
  [ (KeyF1, \s -> (s { tsShowHelp = not (tsShowHelp s) }, []))
  , (KeyCtrl 'p', cycleModel)
  , (KeyTab, handleTabKey)
  , (KeyBackTab, \s -> changeFocus (prevFocus (tsFocus s)) s)
  , (KeyLatest, \s -> (s { tsTranscriptScrollMode = FollowTail }, []))
  , (KeyScrollUp, scrollTranscript (-2))
  , (KeyScrollDown, scrollTranscript 2)
  , (KeyPageUp, scrollTranscript (-5))
  , (KeyPageDown, scrollTranscript 5)
  ]

changeFocus :: FocusArea -> TuiState -> (TuiState, [TuiAction])
changeFocus focus state@TuiState{..} =
  let mode
        | tsFocus == FocusTranscript && focus /= FocusTranscript = leaveToolFollow tsTranscriptScrollMode
        | otherwise = tsTranscriptScrollMode
  in (state { tsFocus = focus, tsTranscriptScrollMode = mode }, [])

handleTabKey :: TuiState -> (TuiState, [TuiAction])
handleTabKey state@TuiState{..} = case promptCompletion state of
  Just suffix | tsFocus == FocusInput ->
    ( state
        { tsInputBuffer = editAtCaret 0 0 (T.unpack suffix) tsInputBuffer
        , tsPromptHistoryIndex = Nothing
        }
    , []
    )
  _ -> changeFocus (nextFocus tsFocus) state

handleUnfocusedShortcut :: UserKey -> TuiState -> Maybe (TuiState, [TuiAction])
handleUnfocusedShortcut key state@TuiState{..}
  | tsFocus == FocusInput = Nothing
  | key == KeyChar 'q' && not (isBusy tsStatus) = Just (state { tsShouldQuit = True }, [ActionQuit])
  | key == KeyChar '?' = Just (state { tsShowHelp = not tsShowHelp }, [])
  | otherwise = Nothing

handleUnaskedKey :: UserKey -> TuiState -> (TuiState, [TuiAction])
handleUnaskedKey key state
  | Just handler <- lookup key unaskedKeyBindings = handler state
  | Just result <- handleUnfocusedShortcut key state = result
  | otherwise = case tsFocus state of
      FocusInput -> handleInputKey key state
      FocusTranscript -> handleTranscriptKey key state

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

isTurnTranscriptEvent :: TurnEvent -> Bool
isTurnTranscriptEvent = \case
  TurnStart{}       -> False
  PromptingLLM{}    -> False
  InferenceRetry{}  -> True
  LLMResponse{}       -> True
  PrimaryErrorUsage{} -> False
  PartialResponse{}   -> True
  ContextCompacted  -> False
  TurnComplete{}    -> False
  TurnDone{}        -> True

isToolTranscriptEvent :: ToolEvent -> Bool
isToolTranscriptEvent = \case
  ToolCallDelta{}   -> False
  ToolCallStarted{} -> True
  ToolCallResult{}  -> True
  PostToolContext{} -> False
  CriticUsageEv{}   -> False

isGoalTranscriptEvent :: GoalEvent -> Bool
isGoalTranscriptEvent = \case
  GoalSetEv{}             -> False
  GoalEvaluatedEv{}       -> False
  GoalEvaluationUsageEv{} -> False
  GoalAchievedEv{}        -> False
  GoalFailedEv{}          -> False
  GoalClearedEv{}         -> False
  GoalBlockedEv{}         -> False
  GoalCheckpointEv{}      -> False
  GoalUpdatedEv{}         -> False
  GoalMessageEv{}         -> True

isSessionPolicyTranscriptEvent :: SessionPolicyEvent -> Bool
isSessionPolicyTranscriptEvent = \case
  PolicyWarning{}           -> True
  PolicyError{}             -> True
  PermissionDeniedEv{}      -> True
  PermissionAskEv{}         -> False
  PermissionModeChangedEv{} -> False
  HookTriggeredEv{}         -> True
  PromptAdmittedEv{}        -> False
  PromptDeniedEv            -> True
  SessionSavedEv{}          -> True
  NotificationSentEv{}      -> True

-- | True when a Harness event changes the transcript view — either by
-- appending a Transcript Item or by updating a Tool Card in place.
isTranscriptAppendingEvent :: AgentEvent -> Bool
isTranscriptAppendingEvent = \case
  TurnEv e          -> isTurnTranscriptEvent e
  ToolEv e          -> isToolTranscriptEvent e
  GoalEv e          -> isGoalTranscriptEvent e
  SessionPolicyEv e -> isSessionPolicyTranscriptEvent e

inputKeyBindings :: [(UserKey, TuiState -> (TuiState, [TuiAction]))]
inputKeyBindings =
  [ (KeyEnter, \s -> handleSubmitPrompt (promptText (tsInputBuffer s)) s)
  , (KeyUp, recallPreviousPrompt)
  , (KeyDown, recallNextPrompt)
  , (KeyLeft, \s -> moveInputCaret (caretFromEnd (tsInputBuffer s) + leftGraphemeStep (tsInputBuffer s)) s)
  , (KeyRight, \s -> moveInputCaret (caretFromEnd (tsInputBuffer s) - rightGraphemeStep (tsInputBuffer s)) s)
  , (KeyWordLeft, \s -> moveInputCaret (caretFromEnd (tsInputBuffer s) + leftWordStep (tsInputBuffer s)) s)
  , (KeyWordRight, \s -> moveInputCaret (caretFromEnd (tsInputBuffer s) - rightWordStep (tsInputBuffer s)) s)
  , (KeyHome, \s -> moveInputCaret (promptLength (tsInputBuffer s)) s)
  , (KeyEnd, moveInputCaret 0)
  , (KeyBackspace, handleInputBackspace)
  , (KeyWordBackspace, handleInputWordBackspace)
  , (KeyDelete, handleInputDelete)
  , (KeyCtrl 'u', handleInputClear)
  ]

-- | Key handling inside the input text area.
handleInputKey :: UserKey -> TuiState -> (TuiState, [TuiAction])
handleInputKey (KeyChar c) state = editInputBuffer 0 0 [c] state
handleInputKey (KeyPaste text) state
  | not (T.null text) = editInputBuffer 0 0 (T.unpack text) state
handleInputKey key state
  | Just handler <- lookup key inputKeyBindings = handler state
  | otherwise = (state, [])

recallPreviousPrompt :: TuiState -> (TuiState, [TuiAction])
recallPreviousPrompt state@TuiState{..}
  | Seq.null tsPromptHistory = (state, [])
  | otherwise =
      let total = Seq.length tsPromptHistory
          (newIdx, draft) = case tsPromptHistoryIndex of
            Nothing  -> (total - 1, tsInputBuffer)
            Just idx -> (max 0 (idx - 1), tsPromptDraft)
          newBuffer = wrapPrompt (promptWidth tsInputBuffer) (Seq.index tsPromptHistory newIdx)
      in ( state
             { tsInputBuffer        = newBuffer
             , tsPromptHistoryIndex = Just newIdx
             , tsPromptDraft        = draft
             }
         , []
         )

recallNextPrompt :: TuiState -> (TuiState, [TuiAction])
recallNextPrompt state@TuiState{..} = case tsPromptHistoryIndex of
  Nothing -> (state, [])
  Just idx
    | idx + 1 < Seq.length tsPromptHistory ->
        let newIdx = idx + 1
            newBuffer = wrapPrompt (promptWidth tsInputBuffer) (Seq.index tsPromptHistory newIdx)
        in ( state
               { tsInputBuffer        = newBuffer
               , tsPromptHistoryIndex = Just newIdx
               }
           , []
           )
    | otherwise ->
        ( state
            { tsInputBuffer        = resizePrompt (promptWidth tsInputBuffer) tsPromptDraft
            , tsPromptHistoryIndex = Nothing
            , tsPromptDraft        = ""
            }
        , []
        )

isWordCluster :: T.Text -> Bool
isWordCluster = T.any (\c -> isAlphaNum c || c == '_')

wordClusterStep :: [T.Text] -> Int
wordClusterStep clusters = sum (map T.length (separators ++ takeWhile isWordCluster rest))
  where
    (separators, rest) = break isWordCluster clusters

-- Every edit leaves the caret on a boundary, so each side can be
-- segmented independently. Traverse whole clusters in either direction.
leftWordStep :: PromptBuffer -> Int
leftWordStep buf = wordClusterStep (reverse (graphemes (T.pack (reverse (leftCharsReversed buf)))))

rightWordStep :: PromptBuffer -> Int
rightWordStep buf = wordClusterStep (graphemes (T.pack (rightChars buf)))

leftGraphemeStep :: PromptBuffer -> Int
leftGraphemeStep buf
  | leftLen <= 1 = leftLen
  | r : l : _ <- leftCharsReversed buf, asciiBoundary l r = 1
  | otherwise = Foldable.foldl' (\_ cluster -> T.length cluster) 0 (graphemes before)
  where
    leftLen = promptLength buf - caretFromEnd buf
    before = T.pack (reverse (leftCharsReversed buf))

rightGraphemeStep :: PromptBuffer -> Int
rightGraphemeStep buf
  | offset <= 1 = offset
  | l : r : _ <- rightChars buf, asciiBoundary l r = 1
  | otherwise = case graphemes (T.pack (rightChars buf)) of
      [] -> 0
      cluster : _ -> T.length cluster
  where
    offset = caretFromEnd buf

moveInputCaret :: Int -> TuiState -> (TuiState, [TuiAction])
moveInputCaret count state =
  (state { tsInputBuffer = moveCaretTo count (tsInputBuffer state) }, [])

editInputBuffer :: Int -> Int -> String -> TuiState -> (TuiState, [TuiAction])
editInputBuffer removeLeft removeRight inserted state =
  let edited = editAtCaret removeLeft removeRight inserted (tsInputBuffer state)
  in (state { tsInputBuffer = snapCaretBoundary edited, tsPromptHistoryIndex = Nothing }, [])

snapCaretBoundary :: PromptBuffer -> PromptBuffer
snapCaretBoundary edited = case (rightChars edited, leftCharsReversed edited) of
  (r : _, l : _) | not (asciiBoundary l r) ->
    let skip = graphemeOvershoot (promptLength edited - caretFromEnd edited) (graphemes (promptText edited))
    in moveCaretTo (caretFromEnd edited - skip) edited
  _ -> edited

-- The edit can join a cluster across the caret. Advance to its end.
graphemeOvershoot :: Int -> [T.Text] -> Int
graphemeOvershoot remaining _ | remaining <= 0 = negate remaining
graphemeOvershoot remaining (cluster : rest) = graphemeOvershoot (remaining - T.length cluster) rest
graphemeOvershoot _ [] = 0

handleInputBackspace :: TuiState -> (TuiState, [TuiAction])
handleInputBackspace state
  | caretFromEnd buf < promptLength buf = editInputBuffer (leftGraphemeStep buf) 0 [] state
  | otherwise = (state, [])
  where
    buf = tsInputBuffer state

handleInputWordBackspace :: TuiState -> (TuiState, [TuiAction])
handleInputWordBackspace state
  | caretFromEnd buf < promptLength buf = editInputBuffer (leftWordStep buf) 0 [] state
  | otherwise = (state, [])
  where
    buf = tsInputBuffer state

handleInputDelete :: TuiState -> (TuiState, [TuiAction])
handleInputDelete state
  | caretFromEnd buf > 0 = editInputBuffer 0 (rightGraphemeStep buf) [] state
  -- Preserve Delete as Backspace at the end of the prompt.
  | caretFromEnd buf < promptLength buf = editInputBuffer (leftGraphemeStep buf) 0 [] state
  | otherwise = (state, [])
  where
    buf = tsInputBuffer state

handleInputClear :: TuiState -> (TuiState, [TuiAction])
handleInputClear state =
  ( state
      { tsInputBuffer = wrapPrompt (promptWidth (tsInputBuffer state)) ""
      , tsPromptHistoryIndex = Nothing
      }
  , []
  )

transcriptKeyBindings :: [(UserKey, TuiState -> (TuiState, [TuiAction]))]
transcriptKeyBindings =
  [ (KeyUp, selectPrevTool)
  , (KeyDown, selectNextTool)
  , (KeyEnd, followLatestTranscript)
  , (KeyEnter, toggleSelectedTranscriptTool)
  , (KeyChar ' ', toggleSelectedTranscriptTool)
  , (KeyChar 'c', clearIdleTranscript)
  ]

-- | Key handling when the unified transcript panel is focused.
handleTranscriptKey :: UserKey -> TuiState -> (TuiState, [TuiAction])
handleTranscriptKey key state
  | Just handler <- lookup key transcriptKeyBindings = handler state
  | otherwise = (state, [])

followLatestTranscript :: TuiState -> (TuiState, [TuiAction])
followLatestTranscript state = (state { tsTranscriptScrollMode = FollowTail }, [])

selectTranscriptTool :: Int -> Int -> TuiState -> (TuiState, [TuiAction])
selectTranscriptTool delta idx state =
  let (scrolled, actions) = scrollTranscript delta state
      selected
        | transcriptToolCount (tsTranscript state) > 0 =
            scrolled { tsSelectedToolIndex = idx, tsTranscriptScrollMode = FollowSelectedTool }
        | otherwise = scrolled
  in (selected, actions)

selectPrevTool :: TuiState -> (TuiState, [TuiAction])
selectPrevTool state =
  selectTranscriptTool (-1) (max 0 (tsSelectedToolIndex state - 1)) state

selectNextTool :: TuiState -> (TuiState, [TuiAction])
selectNextTool state@TuiState{..}
  | atEndOfTools = followLatestTranscript state
  | otherwise = selectTranscriptTool 1 (min (totalCards - 1) (tsSelectedToolIndex + 1)) state
  where
    totalCards = transcriptToolCount tsTranscript
    atEndOfTools = totalCards > 0
      && (tsTranscriptScrollMode == FollowTail
            || (tsTranscriptScrollMode == FollowSelectedTool && tsSelectedToolIndex == totalCards - 1))

toggleSelectedTranscriptTool :: TuiState -> (TuiState, [TuiAction])
toggleSelectedTranscriptTool state@TuiState{..}
  | transcriptToolCount tsTranscript > 0 =
      (toggleToolExpanded tsSelectedToolIndex (state { tsTranscriptScrollMode = FollowSelectedTool }), [])
  | otherwise = (state, [])

clearIdleTranscript :: TuiState -> (TuiState, [TuiAction])
clearIdleTranscript state
  | isBusy (tsStatus state) = (state, [])
  | otherwise = (resetConversationSession state, [])

isAlreadyAtViewportTop :: Maybe TranscriptViewport -> Bool
isAlreadyAtViewportTop (Just vp) = tvTop vp <= 0
isAlreadyAtViewportTop Nothing = False

-- Returning to live output gives the button's row back to the viewport.
scrollReachesTail :: Int -> Maybe TranscriptViewport -> Bool
scrollReachesTail delta (Just vp) =
  tvIncludesTail vp && tvTop vp + delta >= max 0 (tvContentHeight vp - tvHeight vp - 1)
scrollReachesTail _ Nothing = False

resolveTranscriptScroll :: Maybe TranscriptViewport -> Int -> TranscriptScrollMode -> TuiState -> (TuiState, Maybe TranscriptScrollEffect)
resolveTranscriptScroll mViewport delta prevMode state
  | delta == 0 = (state, Nothing)
  | tsTranscriptScrollMode state == FollowSelectedTool = (state, Just (ScrollByRows delta))
  | delta < 0 = resolveUpwardScroll mViewport delta prevMode state
  | otherwise = resolveDownwardScroll mViewport delta prevMode state

resolveUpwardScroll :: Maybe TranscriptViewport -> Int -> TranscriptScrollMode -> TuiState -> (TuiState, Maybe TranscriptScrollEffect)
resolveUpwardScroll mViewport delta prevMode state
  | prevMode == FollowTail && isAlreadyAtViewportTop mViewport =
      (state { tsTranscriptScrollMode = FollowTail }, Nothing)
  | otherwise =
      (state { tsTranscriptScrollMode = BrowseHistory }, Just (ScrollByRows delta))

resolveDownwardScroll :: Maybe TranscriptViewport -> Int -> TranscriptScrollMode -> TuiState -> (TuiState, Maybe TranscriptScrollEffect)
resolveDownwardScroll mViewport delta prevMode state
  | prevMode == FollowTail =
      (state { tsTranscriptScrollMode = FollowTail }, Nothing)
  | scrollReachesTail delta mViewport =
      (state { tsTranscriptScrollMode = FollowTail }, Just ScrollToEnd)
  | otherwise =
      (state { tsTranscriptScrollMode = BrowseHistory }, Just (ScrollByRows delta))

-- | Toggle the expanded state of a tool card.
toggleToolExpanded :: Int -> TuiState -> TuiState
toggleToolExpanded targetIdx state@TuiState{..} =
  state { tsTranscript = transcriptToggleTool targetIdx tsTranscript }

-- | Pure update of state when an 'AgentEvent' arrives from the harness.
-- When a cancel has been requested (via /clear, Esc, or Ctrl+C while busy),
-- stale in-flight events are dropped to prevent ghost output from the
-- cancelled turn polluting the cleared history.
handleAgentEvent :: AgentEvent -> TuiState -> TuiState
handleAgentEvent event state
  | tsCancelRequested state = state
  | otherwise = case event of
      TurnEv e          -> handleTurnEvent e state
      ToolEv e          -> handleToolEvent e state
      GoalEv e          -> handleGoalEvent e state
      SessionPolicyEv e -> handleSessionPolicyEvent e state

handleTurnEvent :: TurnEvent -> TuiState -> TuiState
handleTurnEvent event state = case event of
  TurnStart n -> (admitPrompt state) { tsCurrentTurn = n, tsStatus = StatusThinking }
  PromptingLLM _ -> (admitPrompt state) { tsStatus = StatusThinking }
  InferenceRetry message -> appendNotice message state
  LLMResponse mContent calls mUsage -> applyLlmResponse mContent calls mUsage (admitPrompt state)
  PrimaryErrorUsage{} -> state
  PartialResponse delta -> applyPartialResponse delta (admitPrompt state)
  ContextCompacted ->
    state { tsTranscript = transcriptCompactToolContexts (workerGeneration (tsRunState state)) (tsTranscript state) }
  TurnComplete _ -> state
  TurnDone ans -> applyAgentDone ans (admitPrompt state)

mkPendingToolCard :: Maybe Int -> ToolCall -> TranscriptItem
mkPendingToolCard runGen tc =
  TiToolCard ((ToolCard (callId tc) (functionName tc) (callArgsRaw tc) Pending False) { tcPendingRun = runGen })

applyLlmResponse :: Maybe T.Text -> [ToolCall] -> Maybe TokenUsage -> TuiState -> TuiState
applyLlmResponse mContent calls mUsage state@TuiState{..} =
  let textItems = [TiAssistant c | Just c <- [mContent], not (T.null (T.strip c))]
      cardItems = map (mkPendingToolCard (workerGeneration tsRunState)) calls
      newStatus = case tsRunState of
        RunIdle _ | null calls -> StatusFinished
        _ -> tsStatus
      (newContextTokens, newUsage, newUsageStatus) = case mUsage of
        Just u  -> (tuTotalTokens u, Just u, UsageVerified)
        Nothing -> (tsContextTokens, tsTokenUsage, UsageMissing)
  in state
       { tsTranscript       = appendTranscript (textItems ++ cardItems) tsTranscript
       , tsActiveCriticTurn = fmap (criticRecordLlmResponse mContent calls) tsActiveCriticTurn
       , tsStatus           = newStatus
       , tsContextTokens    = newContextTokens
       , tsTokenUsage       = newUsage
       , tsUsageStatus      = newUsageStatus
       , tsStreamingReply   = Nothing
       }

applyPartialResponse :: T.Text -> TuiState -> TuiState
applyPartialResponse delta state
  | T.null delta = state
  | otherwise = state { tsStreamingReply = Just (fromMaybe "" (tsStreamingReply state) <> delta) }

applyAgentDone :: T.Text -> TuiState -> TuiState
applyAgentDone ans state@TuiState{..} =
  let appendDone tr
        | transcriptLastAssistant tr == Just ans = tr
        | otherwise = appendTranscript [TiAssistant ans] tr
  in state
       { tsTranscript = appendDone tsTranscript
       , tsActiveCriticTurn = fmap (criticRecordAgentDone ans) tsActiveCriticTurn
       , tsStatus = StatusFinished
       , tsFocus = FocusInput
       , tsTranscriptScrollMode = leaveToolFollow tsTranscriptScrollMode
       , tsPendingAsk = Nothing
       , tsStreamingReply = Nothing
       }

handleToolEvent :: ToolEvent -> TuiState -> TuiState
handleToolEvent event state@TuiState{..} = case event of
  ToolCallDelta _ -> state
  ToolCallStarted name args -> applyToolCallStarted name args state
  ToolCallResult name res ->
    state
      { tsTranscript = transcriptUpdateFirstRunning res tsTranscript
      , tsActiveCriticTurn = fmap (criticRecordToolResult name res) tsActiveCriticTurn
      , tsStatus = StatusThinking
      }
  PostToolContext context ->
    state
      { tsTranscript = transcriptAttachPostToolContext context tsTranscript
      , tsActiveCriticTurn = fmap (criticAttachPostToolContext context) tsActiveCriticTurn
      }
  CriticUsageEv{} -> state

applyToolCallStarted :: T.Text -> T.Text -> TuiState -> TuiState
applyToolCallStarted name args state@TuiState{..} =
  let (newTranscript, mIdx) = transcriptUpdateFirstPending name args tsTranscript
      newSelected
        | tsTranscriptScrollMode /= FollowSelectedTool, Just idx <- mIdx = idx
        | otherwise = tsSelectedToolIndex
  in state
       { tsTranscript        = newTranscript
       , tsStatus            = StatusRunningTool name
       , tsSelectedToolIndex = newSelected
       }

handleGoalEvent :: GoalEvent -> TuiState -> TuiState
handleGoalEvent event state = case event of
  GoalSetEv _ -> state
  GoalEvaluatedEv _ _ -> state
  GoalEvaluationUsageEv _ _ -> state
  GoalAchievedEv _ -> state
  GoalFailedEv _ _ -> state
  GoalClearedEv _ -> state
  GoalBlockedEv _ -> state
  GoalCheckpointEv _ _ _ _ -> state
  GoalUpdatedEv goal -> applyGoalUpdated goal state
  GoalMessageEv message -> appendNotice message state

applyGoalUpdated :: GoalState -> TuiState -> TuiState
applyGoalUpdated goal state = case activeTuiGoal state of
  Nothing -> state
  Just current ->
    let confirmed = admitPrompt state
        updated = goal { gsElapsedSeconds = max (gsElapsedSeconds current) (gsElapsedSeconds goal) }
    in case gsStatus goal of
         GoalCleared  -> confirmed { tsGoalState = Nothing }
         GoalAchieved -> confirmed { tsGoalState = Just updated, tsLastAchievedGoal = Just updated }
         GoalActive   -> confirmed { tsGoalState = Just updated }
         GoalFailed   -> confirmed { tsGoalState = Just updated }

revertBlockedPrompt :: TuiState -> TuiState
revertBlockedPrompt state =
  let base = state
        { tsTranscript = demoteUnadmittedPrompt (tsRunTranscriptStart state) (tsTranscript state)
        , tsActiveCriticTurn = Nothing
        , tsRunTranscriptStart = Nothing
        , tsPromptAdmitted = False
        }
  in case tsPendingGoalPrev state of
       Just priorGoal | tsRunUsesGoal state -> base
         { tsGoalState = priorGoal
         , tsPendingGoalPrev = Nothing
         , tsRunUsesGoal = False
         , tsQueuedGoal = False
         }
       _ -> base

handleSessionPolicyEvent :: SessionPolicyEvent -> TuiState -> TuiState
handleSessionPolicyEvent event state = case event of
  PolicyWarning message -> appendWarning message state
  PolicyError err -> applyAgentError err state
  PermissionDeniedEv tool reason -> applyPermissionDenied tool reason state
  PermissionAskEv askId tool args reason ->
    state
      { tsPendingAsk = Just (PermissionPrompt askId tool args reason)
      , tsStatus = StatusAwaitingPermission tool
      }
  PermissionModeChangedEv mode -> state { tsPermissionMode = mode }
  HookTriggeredEv hook res -> appendNotice ("Hook triggered: " <> hook <> " -> " <> res) state
  PromptAdmittedEv prompt -> admitPromptWith prompt state
  PromptDeniedEv -> revertBlockedPrompt state
  SessionSavedEv path -> appendNotice ("Session saved to " <> path) state
  NotificationSentEv msg -> appendNotice ("Notification: " <> msg) state

applyPermissionDenied :: T.Text -> T.Text -> TuiState -> TuiState
applyPermissionDenied tool reason state@TuiState{..} =
  let updatedTranscript = transcriptDenyRunning reason tsTranscript
      finalTranscript = appendTranscript [TiNotice ("Permission denied for " <> tool <> ": " <> reason)] updatedTranscript
  in state
       { tsTranscript = finalTranscript
       , tsActiveCriticTurn = fmap (criticRecordPermissionDenied tool reason) tsActiveCriticTurn
       , tsStatus = StatusThinking
       , tsPendingAsk = Nothing
       }

applyAgentError :: T.Text -> TuiState -> TuiState
applyAgentError err state@TuiState{..} =
  state
    { tsTranscript = appendTranscript [TiNotice ("Error: " <> err)] tsTranscript
    , tsStatus = StatusError err
    , tsFocus = FocusInput
    , tsTranscriptScrollMode = leaveToolFollow tsTranscriptScrollMode
    , tsPendingAsk = Nothing
    , tsStreamingReply = Nothing
    }

-- | Determine whether the transcript viewport should automatically scroll to the bottom.
shouldAutoScroll :: TuiState -> AgentEvent -> Bool
shouldAutoScroll state ev =
  tsTranscriptScrollMode state == FollowTail && isTranscriptAppendingEvent ev
