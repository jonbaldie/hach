{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

module Hach.TUI.Types
  ( -- * Status and Focus
    TuiStatus(..)
  , FocusArea(..)
  , pattern FocusHistory
  , nextFocus
  , prevFocus

    -- * Screen Elements
  , ToolLifecycle(..)
  , ToolCard(ToolCardData, ToolCard, tcId, tcName, tcArgs, tcLifecycle, tcExpanded, tcContext, tcPendingRun)
  , toolCardModelOutput
  , PermissionPrompt(..)
  , GoalTrustPrompt(..)
  , TranscriptItem(TiUserData, TiUser, TiAssistant, TiSystem, TiNotice, TiToolCard)
  , userItemModelText
  , isNoticeItem
  , Transcript(..)
  , emptyTranscript
  , transcriptNull
  , transcriptLength
  , transcriptToolCount
  , transcriptToolItemIndex
  , transcriptItems
  , transcriptFromList
  , transcriptLast
  , transcriptLastAssistant
  , appendTranscript
  , transcriptAdmitUserPrompt
  , transcriptSlice
  , selectManualTranscript
  , transcriptToggleTool
  , transcriptUpdateFirstPending
  , transcriptUpdateFirstRunning
  , transcriptAttachPostToolContext
  , transcriptCompactToolContexts
  , transcriptCommitToolContexts
  , transcriptDenyRunning
  , transcriptCancelUnresolved
  , pattern DiUser
  , pattern DiAssistant
  , pattern DiSystem
  , pattern DiNotice
  , pattern DiToolCard
  , DialogueItem
  , ToolItem

    -- * State
  , TuiState(..)
  , ActiveCriticAssistant(..)
  , ActiveCriticTurn(..)
  , emptyActiveCriticTurn
  , startActiveCriticTurn
  , ThemePolarity(..)
  , ThemeSource(..)
  , ThemeDetectionSource(..)
  , ThemeResolution(..)
  , applyThemeResolution
  , RunState(..)
  , runStateGeneration
  , TranscriptScrollMode(..)
  , TranscriptViewport(..)
  , TranscriptWindow(..)
  , TranscriptWindowOrigin(..)
  , TranscriptScrollEffect(..)
  , activeTuiGoal
  , persistedTuiGoal
  , initialTuiState
  , promptCompletion
  , promptBuffer
  , promptText
  , tsInputCaretFromEnd
  , tsHistory
  , tsTools
  , tsHistoryScroll
  , tuiModelContextLimit
  , tuiContextBudget
  , UsageStatus(..)
  , tuiModelTarget
  , tuiModelChoices
  , tuiEffortChoices

    -- * Events and Actions
  , UserKey(..)
  , TuiEvent(..)
  , WorkerEvent(..)
  , SlashCommandResult(..)
  , WorkspaceAction(..)
  , AgentAction(..)
  , ModelEffortAction(..)
  , SessionAction(..)
  , ViewportAction(..)
  , TuiAction
      ( WorkspaceAct
      , AgentAct
      , ModelEffortAct
      , SessionAct
      , ViewportAct
      , ActionInitializeProject
      , ActionShowDiff
      , ActionListTasks
      , ActionCopyToClipboard
      , ActionReloadSkills
      , ActionRunAgent
      , ActionSetGoal
      , ActionApproveGoalTrust
      , ActionKickoffGoal
      , ActionDetachGoal
      , ActionCancelAgent
      , ActionQuit
      , ActionScrollTranscript
      , ActionScrollPermission
      , ActionScrollHelp
      , ActionSetPermissionMode
      , ActionRespondPermission
      , ActionDiscoverModels
      , ActionSelectModel
      , ActionToggleFavorite
      , ActionEffort
      , ActionListLogouts
      , ActionLogout
      )
  , pattern ActionScrollHistory

    -- * Built-in slash commands
  , renderMaxTurns
  , builtinCommands
  ) where

import Hach.Compaction (toolResultExcerpt)
import Hach.Inference (CostPolicy(..), InferenceInterface(InterfaceOpenRouter), ModelInfo(..), ProviderCapabilities(..), providerCapabilities)
import Hach.Logout (LogoutProvider)
import Hach.Skills (SkillCatalog, inputSlashCompletion)
import Hach.TUI.Models
import Hach.TUI.Prompt (PromptBuffer, promptBuffer, promptText, caretFromEnd, leftCharsReversed)
import Hach.TUI.Theme (ThemeDetectionSource(..), ThemePolarity(..), ThemeResolution(..), ThemeSource(..))
import Hach.GoalTrust (GoalWorkspace)
import Hach.Types (AgentEvent, EffortLevel, GoalState(..), GoalStatus(..), Message(..), PermissionMode (..), SessionTokenUsage, TokenUsage, ToolCall, ToolResult, initialSessionTokenUsage, modelContextLimit, toolResultToText)
import Control.Applicative ((<|>))
import Data.Foldable (toList)
import Data.List (find, nub)
import Data.Maybe (fromMaybe)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Sequence (Seq, ViewL(..), ViewR(..), (|>))
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as T

-- | Status of token usage reporting for the latest turn.
data UsageStatus
  = UsageVerified
  | UsageMissing
  deriving (Show, Eq)

-- | Operational status of the agent in the TUI.
data TuiStatus
  = StatusIdle
  | StatusThinking
  | StatusRunningTool !Text
  | StatusAwaitingPermission !Text
  | StatusFinished
  | StatusError !Text
  deriving (Show, Eq)

-- | Focusable panels in the interface: prompt input and transcript.
data FocusArea
  = FocusInput
  | FocusTranscript
  deriving (Show, Eq, Enum, Bounded)

pattern FocusHistory :: FocusArea
pattern FocusHistory = FocusTranscript

{-# COMPLETE FocusInput, FocusTranscript #-}
{-# COMPLETE FocusInput, FocusHistory #-}

-- | Cycle to the next focusable panel.
nextFocus :: FocusArea -> FocusArea
nextFocus FocusInput      = FocusTranscript
nextFocus FocusTranscript = FocusInput

-- | Cycle to the previous focusable panel.
prevFocus :: FocusArea -> FocusArea
prevFocus FocusInput      = FocusTranscript
prevFocus FocusTranscript = FocusInput

-- | Tool execution lifecycle state in the transcript.
data ToolLifecycle
  = Pending
  | Running
  | Finished !ToolResult
  | Denied !Text
  | Cancelled
  deriving (Show, Eq)

-- | Pending interactive permission ask shown in the TUI.
data PermissionPrompt = PermissionPrompt
  { ppId     :: !Int
  , ppTool   :: !Text
  , ppArgs   :: !Text
  , ppReason :: !Text
  } deriving (Show, Eq)

data GoalTrustPrompt = GoalTrustPrompt
  { gtpWorkspace :: !GoalWorkspace
  , gtpCondition :: !Text
  } deriving (Show, Eq)

-- | Tool card record carried in the transcript.
data ToolCard = ToolCardData
  { tcId        :: !Text
  , tcName      :: !Text
  , tcArgs      :: !Text
  , tcLifecycle :: !ToolLifecycle
  , tcExpanded  :: !Bool
  , tcContext   :: !(Maybe Text)  -- ^ Model payload when it differs from the display copy.
  , tcPendingRun :: !(Maybe Int)  -- ^ A worker must commit this occurrence before a later run can compact it.
  } deriving (Show, Eq)

pattern ToolCard :: Text -> Text -> Text -> ToolLifecycle -> Bool -> ToolCard
pattern ToolCard cid name args lifecycle expanded <- ToolCardData cid name args lifecycle expanded _ _
  where ToolCard cid name args lifecycle expanded = ToolCardData cid name args lifecycle expanded Nothing Nothing

{-# COMPLETE ToolCard #-}

-- | The model payload for a tool that has resolved.
toolCardModelOutput :: ToolCard -> Maybe Text
toolCardModelOutput ToolCardData{..} = tcContext <|> case tcLifecycle of
  Finished result -> Just (toolResultToText result)
  Denied reason -> Just reason
  _ -> Nothing

-- | Screen element representing a single chronological entry in the transcript.
data TranscriptItem
  = TiUserData !Text !(Maybe Text)
  | TiAssistant !Text
  | TiSystem !Text
  | TiNotice !Text
  | TiToolCard !ToolCard
  deriving (Show, Eq)

pattern TiUser :: Text -> TranscriptItem
pattern TiUser u <- TiUserData u _
  where TiUser u = TiUserData u Nothing

{-# COMPLETE TiUser, TiAssistant, TiSystem, TiNotice, TiToolCard #-}

userItemModelText :: TranscriptItem -> Maybe Text
userItemModelText (TiUserData visible mAdmitted) = Just (fromMaybe visible mAdmitted)
userItemModelText _ = Nothing

isNoticeItem :: TranscriptItem -> Bool
isNoticeItem TiNotice{}    = True
isNoticeItem TiUserData{}  = False
isNoticeItem TiAssistant{} = False
isNoticeItem TiSystem{}    = False
isNoticeItem TiToolCard{}  = False

type DialogueItem = TranscriptItem
type ToolItem = ToolCard

pattern DiUser :: Text -> TranscriptItem
pattern DiUser u = TiUser u

pattern DiAssistant :: Text -> TranscriptItem
pattern DiAssistant a = TiAssistant a

pattern DiSystem :: Text -> TranscriptItem
pattern DiSystem s = TiSystem s

pattern DiNotice :: Text -> TranscriptItem
pattern DiNotice n = TiNotice n

pattern DiToolCard :: ToolCard -> TranscriptItem
pattern DiToolCard tc = TiToolCard tc

{-# COMPLETE DiUser, DiAssistant, DiSystem, DiNotice, DiToolCard #-}

-- | Append-efficient, indexed transcript storing chronological items along
-- with tool-card positions and active unresolved tool queues so appends are
-- O(1) amortized and lifecycle updates are O(log N) without scanning history.
data Transcript = Transcript
  { trItems         :: !(Seq TranscriptItem)
  , trToolPositions :: !(Seq Int)
  , trPendingTools  :: !(Seq (Maybe (Int, Int)))  -- ^ Item and card indices, or a hidden occurrence.
  , trRunningTools  :: !(Seq (Maybe Int))         -- ^ Item index, or a hidden occurrence.
  , trLastFinished  :: !(Maybe Int)  -- ^ Transcript position awaiting optional post-tool context.
  , trVersion       :: !Int
  } deriving (Show)

instance Eq Transcript where
  a == b = trItems a == trItems b

-- | An empty transcript.
emptyTranscript :: Transcript
emptyTranscript = Transcript Seq.empty Seq.empty Seq.empty Seq.empty Nothing 0

-- | O(1) check whether the transcript has no items.
transcriptNull :: Transcript -> Bool
transcriptNull = Seq.null . trItems

-- | O(1) total number of items in the transcript.
transcriptLength :: Transcript -> Int
transcriptLength = Seq.length . trItems

-- | O(1) total number of tool cards in the transcript.
transcriptToolCount :: Transcript -> Int
transcriptToolCount = Seq.length . trToolPositions

-- | O(log N) lookup of the transcript-item index for the k-th tool card.
transcriptToolItemIndex :: Int -> Transcript -> Maybe Int
transcriptToolItemIndex cardIdx Transcript{..}
  | cardIdx >= 0 && cardIdx < Seq.length trToolPositions =
      Just (Seq.index trToolPositions cardIdx)
  | otherwise = Nothing

-- | Materialize the transcript items as a chronological list.
transcriptItems :: Transcript -> [TranscriptItem]
transcriptItems = toList . trItems

-- | Build an indexed transcript from a chronological list of items.
transcriptFromList :: [TranscriptItem] -> Transcript
transcriptFromList items = appendTranscript items emptyTranscript

-- | O(1) access to the last item in the transcript, if non-empty.
transcriptLast :: Transcript -> Maybe TranscriptItem
transcriptLast Transcript{..} = case Seq.viewr trItems of
  _ :> x -> Just x
  EmptyR -> Nothing

-- | Walk backward from the end of the transcript to find the latest non-blank
-- assistant response without reversing the entire transcript.
transcriptLastAssistant :: Transcript -> Maybe Text
transcriptLastAssistant Transcript{..} = go (Seq.viewr trItems)
  where
    go EmptyR = Nothing
    go (rest :> item) = case item of
      TiAssistant t | not (T.null (T.strip t)) -> Just t
      _                                        -> go (Seq.viewr rest)

-- | Append chronological items in O(k) time, indexing any tool cards.
appendTranscript :: [TranscriptItem] -> Transcript -> Transcript
appendTranscript [] tr = tr
appendTranscript items tr0 =
  let step tr item =
        let itemIdx = Seq.length (trItems tr)
            items'  = trItems tr |> item
        in case item of
          TiToolCard tc ->
            let cardIdx = Seq.length (trToolPositions tr)
                pos'    = trToolPositions tr |> itemIdx
                (pend', run') = case tcLifecycle tc of
                  Pending -> (trPendingTools tr |> Just (itemIdx, cardIdx), trRunningTools tr)
                  Running -> (trPendingTools tr, trRunningTools tr |> Just itemIdx)
                  _       -> (trPendingTools tr, trRunningTools tr)
            in tr
                 { trItems         = items'
                 , trToolPositions = pos'
                 , trPendingTools  = pend'
                 , trRunningTools  = run'
                 }
          _ -> tr { trItems = items' }
      updated = foldl' step tr0 items
  in updated { trVersion = trVersion tr0 + 1 }

transcriptAdmitUserPrompt :: Maybe Int -> Text -> Transcript -> Transcript
transcriptAdmitUserPrompt Nothing _ tr = tr
transcriptAdmitUserPrompt (Just minIdx) effectivePrompt tr@Transcript{..}
  | T.null effectivePrompt = tr
  | otherwise = go (Seq.length trItems - 1)
  where
    go idx
      | idx < minIdx = tr
      | otherwise = case Seq.lookup idx trItems of
          Nothing -> tr
          Just (TiNotice _) -> go (idx - 1)
          Just (TiUserData visible _) ->
            let mAdmitted = if effectivePrompt == visible then Nothing else Just effectivePrompt
            in tr
                 { trItems = Seq.update idx (TiUserData visible mAdmitted) trItems
                 , trVersion = trVersion + 1
                 }
          Just _ -> tr

-- | O(log N + (end - start)) slice of @(itemIndex, item)@ for @[start .. end)@.
transcriptSlice :: Int -> Int -> Transcript -> [(Int, TranscriptItem)]
transcriptSlice start end Transcript{..}
  | start >= end || start >= Seq.length trItems = []
  | otherwise =
      let s = max 0 start
          e = min (Seq.length trItems) end
          slice = Seq.take (e - s) (Seq.drop s trItems)
      in zip [s ..] (toList slice)

-- | Manual compaction counts all chronological display items, including notices.
manualCompactItemLimit :: Int
manualCompactItemLimit = 4

-- | Select once, including notices in the count. Nothing means the model
-- history is unchanged. Hidden tools keep their slots in the execution queues.
selectManualTranscript :: Transcript -> (Transcript, Maybe [TranscriptItem])
selectManualTranscript tr | transcriptLength tr <= manualCompactItemLimit =
  (appendTranscript [TiNotice "Conversation history compacted."] tr, Nothing)
selectManualTranscript tr@Transcript{..} =
  let dropped = transcriptLength tr - manualCompactItemLimit
      selected = map commit (toList (Seq.drop dropped trItems))
      commit (TiToolCard card) = TiToolCard card { tcPendingRun = Nothing }
      commit item = item
      notice = TiNotice "Prior conversation turns compacted for context efficiency."
      kept = transcriptFromList (notice : selected)
      droppedTools = transcriptToolCount tr - transcriptToolCount kept
      rebaseItem itemIdx =
        if itemIdx < dropped then Nothing else Just (itemIdx - dropped + 1)
      rebasePending (itemIdx, cardIdx) = do
        newItemIdx <- rebaseItem itemIdx
        pure (newItemIdx, cardIdx - droppedTools)
  in (kept
       { trPendingTools = fmap (>>= rebasePending) trPendingTools
       , trRunningTools = fmap (>>= rebaseItem) trRunningTools
       , trLastFinished = trLastFinished >>= rebaseItem
       , trVersion = trVersion + 1
       }, Just selected)

-- | Update a tool card at a known transcript-item index in O(log N).
adjustToolCardAt :: Int -> (ToolCard -> ToolCard) -> Seq TranscriptItem -> Seq TranscriptItem
adjustToolCardAt itemIdx f = Seq.adjust' update itemIdx
  where
    update (TiToolCard tc) = TiToolCard (f tc)
    update other           = other

-- | O(log N) toggle of the @tcExpanded@ flag for the k-th tool card.
transcriptToggleTool :: Int -> Transcript -> Transcript
transcriptToggleTool cardIdx tr@Transcript{..} =
  case transcriptToolItemIndex cardIdx tr of
    Nothing -> tr
    Just itemIdx ->
      tr { trItems   = adjustToolCardAt itemIdx (\tc -> tc { tcExpanded = not (tcExpanded tc) }) trItems
         , trVersion = trVersion + 1
         }

-- | O(log N) transition of the first 'Pending' tool card to 'Running'.
transcriptUpdateFirstPending :: Text -> Text -> Transcript -> (Transcript, Maybe Int)
transcriptUpdateFirstPending name args original = go (trPendingTools tr)
  where
    tr = original { trLastFinished = Nothing }
    go q = case Seq.viewl q of
      EmptyL -> (tr { trPendingTools = Seq.empty }, Nothing)
      Nothing :< rest -> (start rest Nothing, Nothing)
      Just (itemIdx, cardIdx) :< rest
        | Just (TiToolCard tc) <- Seq.lookup itemIdx (trItems tr), tcLifecycle tc == Pending ->
            let items' = adjustToolCardAt itemIdx
                  (\c -> c { tcName = name, tcArgs = args, tcLifecycle = Running })
                  (trItems tr)
                tr' = (start rest (Just itemIdx)) { trItems = items', trVersion = trVersion tr + 1 }
            in (tr', Just cardIdx)
        | otherwise -> go rest
    start rest slot = tr
      { trPendingTools = rest
      , trRunningTools = trRunningTools tr |> slot
      }

-- | O(log N) transition of the first 'Running' tool card to 'Finished'.
transcriptUpdateFirstRunning :: ToolResult -> Transcript -> Transcript
transcriptUpdateFirstRunning res original = go (trRunningTools tr)
  where
    tr = original { trLastFinished = Nothing }
    go q = case Seq.viewl q of
      EmptyL -> tr { trRunningTools = Seq.empty }
      Nothing :< rest -> tr { trRunningTools = rest }
      Just itemIdx :< rest
        | Just (TiToolCard tc) <- Seq.lookup itemIdx (trItems tr), tcLifecycle tc == Running ->
            let items' = adjustToolCardAt itemIdx
                  (\c -> c { tcLifecycle = Finished res })
                  (trItems tr)
            in tr
                 { trItems        = items'
                 , trRunningTools = rest
                 , trLastFinished = Just itemIdx
                 , trVersion      = trVersion tr + 1
                 }
        | otherwise -> go rest

-- | Record the payload of the just-finished occurrence.
transcriptAttachPostToolContext :: Text -> Transcript -> Transcript
transcriptAttachPostToolContext context tr@Transcript{..} = case trLastFinished of
  Nothing -> tr
  Just itemIdx -> tr
    { trItems = adjustToolCardAt itemIdx (\card -> card { tcContext = Just context }) trItems
    , trLastFinished = Nothing
    }

-- | Only cards in the current manual compaction window can be retained later.
transcriptCompactToolContexts :: Maybe Int -> Transcript -> Transcript
transcriptCompactToolContexts run = updateManualCards $ \card ->
  if (tcPendingRun card == Nothing || tcPendingRun card == run)
     then case toolCardModelOutput card >>= toolResultExcerpt of
       Just excerpt -> card { tcContext = Just excerpt }
       Nothing -> card
     else card

transcriptCommitToolContexts :: Int -> Transcript -> Transcript
transcriptCommitToolContexts run = updateManualCards $ \card ->
  if tcPendingRun card == Just run then card { tcPendingRun = Nothing } else card

updateManualCards :: (ToolCard -> ToolCard) -> Transcript -> Transcript
updateManualCards update tr@Transcript{..} =
  let end = transcriptLength tr
      apply items (idx, TiToolCard _) = adjustToolCardAt idx update items
      apply items _ = items
  in tr { trItems = foldl' apply trItems (transcriptSlice (end - manualCompactItemLimit) end tr) }

-- | A running tool can be denied under a different name from its card
-- when the permission check uses the canonical name of an alias.
transcriptDenyRunning :: Text -> Transcript -> Transcript
transcriptDenyRunning reason tr@Transcript{..} = case Seq.viewl trRunningTools of
  EmptyL -> tr
  Nothing :< rest -> tr { trRunningTools = rest }
  Just itemIdx :< rest -> tr
    { trItems = adjustToolCardAt itemIdx (\c -> c { tcLifecycle = Denied reason }) trItems
    , trRunningTools = rest
    , trVersion = trVersion + 1
    }

-- | Mark every unresolved ('Pending' or 'Running') tool card as 'Cancelled'
-- in O(U log N) time where U is the number of unresolved cards.
transcriptCancelUnresolved :: Transcript -> Transcript
transcriptCancelUnresolved tr@Transcript{..}
  | Seq.null trPendingTools && Seq.null trRunningTools = tr { trLastFinished = Nothing }
  | otherwise =
      let cancelAt items Nothing = items
          cancelAt items (Just itemIdx) = case Seq.lookup itemIdx items of
            Just (TiToolCard tc) | tcLifecycle tc `elem` [Pending, Running] ->
              adjustToolCardAt itemIdx (\c -> c { tcLifecycle = Cancelled }) items
            _ -> items
          items1 = foldl' (\items slot -> cancelAt items (fst <$> slot)) trItems trPendingTools
          items2 = foldl' cancelAt items1 trRunningTools
      in tr
           { trItems        = items2
           , trPendingTools = Seq.empty
           , trRunningTools = Seq.empty
           , trLastFinished = Nothing
           , trVersion      = trVersion + 1
           }

data RunState = RunIdle !Int | RunActive !Int
  deriving (Show, Eq)

runStateGeneration :: RunState -> Int
runStateGeneration (RunIdle n)   = n
runStateGeneration (RunActive n) = n

data ActiveCriticAssistant = ActiveCriticAssistant
  { acaContent      :: !(Maybe Text)
  , acaAllCalls     :: ![ToolCall]
  , acaPendingCalls :: ![ToolCall]
  , acaResultsRev   :: ![Message]
  } deriving (Show, Eq)

data ActiveCriticTurn = ActiveCriticTurn
  { actCompletedRev :: ![Message]
  , actCurrent      :: !(Maybe ActiveCriticAssistant)
  } deriving (Show, Eq)

emptyActiveCriticTurn :: ActiveCriticTurn
emptyActiveCriticTurn = ActiveCriticTurn [] Nothing

startActiveCriticTurn :: Text -> ActiveCriticTurn
startActiveCriticTurn prompt = ActiveCriticTurn [UserMsg prompt] Nothing

data TranscriptScrollMode = FollowTail | BrowseHistory | FollowSelectedTool
  deriving (Show, Eq)

data TranscriptViewport = TranscriptViewport
  { tvTop           :: !Int
  , tvHeight        :: !Int
  , tvContentHeight :: !Int
  , tvIncludesTail  :: !Bool
  } deriving (Show, Eq)

data TranscriptWindow = TranscriptWindow
  { twStart :: !Int
  , twCapacity :: !Int
  } deriving (Show, Eq)

-- | A row offset relative to the first item of the previous rendered window.
data TranscriptWindowOrigin = TranscriptWindowOrigin !Int !Int
  deriving (Show, Eq)

data TranscriptScrollEffect = ScrollByRows !Int | ScrollToEnd
  deriving (Show, Eq)

-- | Full screen state for the TUI.
data TuiState = TuiState
  { tsModelName          :: !Text
  , tsModelEpoch         :: !Int
  , tsCurrentTurn        :: !Int
  , tsMaxTurns           :: !(Maybe Int)
  , tsStatus             :: !TuiStatus
  , tsFocus              :: !FocusArea
  , tsInputBuffer        :: !PromptBuffer
  , tsTranscript         :: !Transcript
  , tsConversation       :: ![Message]
    -- ^ Canonical Core history for model calls and session persistence.
  , tsCriticHistory      :: ![Message]
    -- ^ Uncompacted Core history preserved across compaction for Critic review, reset on session clear (/clear, /new, or unfocused c).
  , tsSessionEpoch       :: !Int
    -- ^ Incremented on @/clear@ (or unfocused @c@) so the TUI runtime rotates
    -- to a fresh session id instead of overwriting the previous saved session.
  , tsSessionFirstRunId  :: !Int
    -- ^ Lowest worker generation belonging to the current session; queued
    -- billing events from earlier cleared sessions are ignored.
  , tsManualCompactions  :: !Int
    -- ^ Incremented when @/compact@ rewrites @tsConversation@ so telemetry can record it.
  , tsIncurredSpendUsd   :: !Double
    -- ^ Reported cost of every billed request observed in this TUI, including
    -- requests of interrupted runs. Saved as the session's spend; @/cost reset@
    -- does not clear it.
  , tsTranscriptScroll   :: !Int
  , tsMouseReporting :: !Bool
  , tsTranscriptScrollMode :: !TranscriptScrollMode
  , tsHistoryWindow :: !TranscriptWindow
  , tsHistoryWindowOrigin :: !(Maybe TranscriptWindowOrigin)
  , tsSelectedToolIndex  :: !Int
  , tsShowHelp           :: !Bool
  , tsShouldQuit         :: !Bool
  , tsCancelRequested    :: !Bool
  , tsPromptHistory      :: !(Seq Text)
  , tsPromptHistoryIndex :: !(Maybe Int)
  , tsPromptDraft        :: !PromptBuffer
  , tsContextTokens      :: !Int
  , tsTokenUsage         :: !(Maybe TokenUsage)
  , tsDisplayedSessionTokens :: !SessionTokenUsage
    -- ^ Session usage shown by @/cost@. @/cost reset@ clears it.
  , tsUsageStatus        :: !UsageStatus
  , tsSkills             :: !SkillCatalog
  , tsGoalState          :: !(Maybe GoalState)
  , tsPendingGoalPrev    :: !(Maybe (Maybe GoalState))
  , tsLastAchievedGoal   :: !(Maybe GoalState)
  , tsRunState           :: !RunState
  , tsRunTranscriptStart :: !(Maybe Int)
    -- ^ Transcript index where the active run began, so interrupting before
    -- the worker commits can preserve the cancelled turn in 'tsConversation'.
  , tsActiveCriticTurn   :: !(Maybe ActiveCriticTurn)
  , tsRunUsesGoal        :: !Bool
  , tsQueuedGoal         :: !Bool
  , tsPromptAdmitted     :: !Bool
  , tsPermissionMode     :: !PermissionMode
  , tsPendingAsk         :: !(Maybe PermissionPrompt)
  , tsGoalTrustPrompt    :: !(Maybe GoalTrustPrompt)
  , tsTheme              :: !(Maybe Text)
  , tsActiveTheme        :: !ThemePolarity
  , tsThemeSource        :: !ThemeSource
  , tsDetectedTheme      :: !(Maybe (ThemePolarity, ThemeDetectionSource))
  , tsProjectInstructions :: !(Maybe FilePath)
    -- ^ Instructions file loaded into the system prompt at launch.
  , tsCostPolicy         :: !CostPolicy
    -- ^ How @/cost@ treats cost the endpoint did not report. Non-secret; set
    -- from the connection at launch, not guessed from the model name.
  , tsAutoCompactLimit   :: !(Maybe Int)
  , tsModelLimits        :: !(Map Text Int)
  , tsProvider           :: !InferenceInterface
  , tsEffort             :: !(Maybe EffortLevel)
  , tsEffortChoices      :: ![EffortLevel]
  , tsModelCatalogs      :: !(Map InferenceInterface ProviderModels)
  , tsModelFavorites     :: ![ModelTarget]
  , tsPicker        :: !(Maybe SessionPicker)
  , tsCatalogGeneration :: !Int
  , tsDiscoveringModels  :: !Bool
  , tsProviderCaps       :: !ProviderCapabilities
  , tsStreamingReply     :: !(Maybe Text)
    -- ^ Model metadata context limits.
  } deriving (Show, Eq)

activeGoalOnly :: GoalState -> Maybe GoalState
activeGoalOnly goal
  | gsStatus goal == GoalActive = Just goal
  | otherwise                   = Nothing

activeTuiGoal :: TuiState -> Maybe GoalState
activeTuiGoal state = tsGoalState state >>= activeGoalOnly

persistedTuiGoal :: TuiState -> Maybe Text
persistedTuiGoal state = case tsPendingGoalPrev state of
  Just mPrior -> gsCondition <$> (mPrior >>= activeGoalOnly)
  Nothing     -> gsCondition <$> activeTuiGoal state

tuiModelTarget :: TuiState -> ModelTarget
tuiModelTarget state = ModelTarget (tsProvider state) (tsModelName state)

tuiModelChoices :: TuiState -> Text -> [ModelChoice]
tuiModelChoices state = modelChoices (tuiModelTarget state) (tsModelFavorites state) (tsModelCatalogs state)

tuiEffortChoices :: TuiState -> [Maybe EffortLevel]
tuiEffortChoices state = Nothing : map Just (nub (tsEffortChoices state ++ advertised))
  where
    advertised = fromMaybe [] $ do
      catalog <- Map.lookup (tsProvider state) (tsModelCatalogs state)
      find ((== tsModelName state) . miId) (providerModels catalog) >>= miEfforts

-- | Resolve the active model's context limit in the TUI, if known.
tuiModelContextLimit :: TuiState -> Maybe Int
tuiModelContextLimit state =
  modelContextLimit (tsModelLimits state) (tsModelName state)

tuiContextBudget :: TuiState -> Maybe Int
tuiContextBudget state = tsAutoCompactLimit state <|> tuiModelContextLimit state

-- | Project tool cards from the transcript for the Tool Activity pane.
tsTools :: TuiState -> [ToolCard]
tsTools state = [tc | TiToolCard tc <- transcriptItems (tsTranscript state)]

-- | Compatibility accessor for reading the transcript.
tsHistory :: TuiState -> [TranscriptItem]
tsHistory = transcriptItems . tsTranscript

-- | Compatibility accessor for transcript scroll.
tsHistoryScroll :: TuiState -> Int
tsHistoryScroll = tsTranscriptScroll

-- | Initialize a clean TUI state.
initialTuiState :: Text -> Maybe Int -> TuiState
initialTuiState model maxTurns = TuiState
  { tsModelName          = model
  , tsModelEpoch         = 0
  , tsCurrentTurn        = 0
  , tsMaxTurns           = maxTurns
  , tsStatus             = StatusIdle
  , tsFocus              = FocusInput
  , tsInputBuffer        = ""
  , tsTranscript         = emptyTranscript
  , tsConversation       = []
  , tsCriticHistory      = []
  , tsSessionEpoch       = 0
  , tsSessionFirstRunId  = 1
  , tsManualCompactions  = 0
  , tsIncurredSpendUsd   = 0
  , tsTranscriptScroll   = 0
  , tsMouseReporting = False
  , tsTranscriptScrollMode = FollowTail
  , tsHistoryWindow = TranscriptWindow 0 0
  , tsHistoryWindowOrigin = Nothing
  , tsSelectedToolIndex  = 0
  , tsShowHelp           = False
  , tsShouldQuit         = False
  , tsCancelRequested    = False
  , tsPromptHistory      = Seq.empty
  , tsPromptHistoryIndex = Nothing
  , tsPromptDraft        = ""
  , tsContextTokens      = 0
  , tsTokenUsage         = Nothing
  , tsDisplayedSessionTokens = initialSessionTokenUsage
  , tsUsageStatus        = UsageVerified
  , tsSkills             = Map.empty
  , tsGoalState          = Nothing
  , tsPendingGoalPrev    = Nothing
  , tsLastAchievedGoal   = Nothing
  , tsRunState           = RunIdle 0
  , tsRunTranscriptStart = Nothing
  , tsActiveCriticTurn   = Nothing
  , tsRunUsesGoal        = False
  , tsQueuedGoal         = False
  , tsPromptAdmitted     = True
  , tsPermissionMode     = ModeDefault
  , tsPendingAsk         = Nothing
  , tsGoalTrustPrompt    = Nothing
  , tsTheme              = Nothing
  , tsActiveTheme        = DarkTheme
  , tsThemeSource        = ThemeDefault
  , tsDetectedTheme      = Nothing
  , tsProjectInstructions = Nothing
  , tsCostPolicy         = CostReportedOnly
  , tsAutoCompactLimit   = Nothing
  , tsModelLimits        = Map.empty
  , tsProvider           = InterfaceOpenRouter
  , tsEffort             = Nothing
  , tsEffortChoices      = []
  , tsModelCatalogs      = Map.empty
  , tsModelFavorites     = []
  , tsPicker        = Nothing
  , tsCatalogGeneration = 0
  , tsDiscoveringModels  = False
  , tsProviderCaps       = providerCapabilities InterfaceOpenRouter
  , tsStreamingReply     = Nothing
  }

applyThemeResolution :: ThemeResolution -> TuiState -> TuiState
applyThemeResolution ThemeResolution{..} state = state
  { tsActiveTheme = trPolarity
  , tsThemeSource = trSource
  , tsDetectedTheme = trDetected
  }

tsInputCaretFromEnd :: TuiState -> Int
tsInputCaretFromEnd = caretFromEnd . tsInputBuffer

promptCompletion :: TuiState -> Maybe Text
promptCompletion TuiState{..}
  | caretFromEnd tsInputBuffer == 0 =
      inputSlashCompletion tsSkills builtinCommands $
        T.pack (reverse (take limit (leftCharsReversed tsInputBuffer)))
  | otherwise = Nothing
  where
    -- Keep one more character than the longest candidate. A truncated
    -- token can only start at the cut if it is too long to complete.
    limit = 1 + maximum (map T.length builtinCommands ++ map ((+ 1) . T.length) (Map.keys tsSkills))

-- | Simplified user keystroke events abstracted from Vty.
data UserKey
  = KeyChar !Char
  | KeyPaste !Text
  | KeyEnter
  | KeyBackspace
  | KeyWordBackspace
  | KeyDelete
  | KeyTab
  | KeyBackTab
  | KeyEsc
  | KeyUp
  | KeyDown
  | KeyLeft
  | KeyWordLeft
  | KeyWordRight
  | KeyRight
  | KeyHome
  | KeyEnd
  | KeyPageUp
  | KeyPageDown
  | KeyScrollUp
  | KeyLatest
  | KeyScrollDown
  | KeyF1
  | KeyCtrl !Char
  deriving (Show, Eq)

-- | Events processed by the pure TUI reducer.
data TuiEvent
  = EvUserKey !UserKey
  | EvHarness !AgentEvent
  | EvConversation ![Message]
  | EvWorker !Int !WorkerEvent
  | EvAsyncPreToolHookFailure !Int !Int  -- ^ Session and model epochs, independent of the active turn.
  | EvGoalTick
  | EvProviderModels !Int !InferenceInterface !ProviderModels
  | EvModelDiscoveryDone !Int
  | EvSubmit !Text
  deriving (Show, Eq)

data WorkerEvent
  = WorkerAgent !AgentEvent
  | WorkerCheckpoint ![Message] ![Message]
  | WorkerCheckpointWritten
  | WorkerGoalResolved !GoalState ![Message] ![Message] ![AgentEvent]
  | WorkerFinished !(Maybe ([Message], [Message])) !AgentEvent
  | WorkerGoalFinished ![AgentEvent] !(Maybe ([Message], [Message])) !AgentEvent
  deriving (Show, Eq)

-- | Outcome of an IO-backed slash command, reported back into the transcript.
data SlashCommandResult
  = DiffResult !(Either Text Text)
    -- ^ @git diff HEAD@ output, or the reason it could not be read.
  | TaskListResult !Text
    -- ^ The task list exactly as the @task_list@ tool reports it.
  | ClipboardResult !(Either Text Int)
    -- ^ Characters copied to the clipboard, or why the copy failed.
  | SkillsReloaded !SkillCatalog
    -- ^ The skill catalog just read from the current workspace.
  deriving (Show, Eq)

data WorkspaceAction
  = WsInitializeProject
  | WsShowDiff
  | WsListTasks
  | WsCopyToClipboard !Text
  | WsReloadSkills
  deriving (Show, Eq)

data AgentAction
  = AgRunAgent !Text
  | AgSetGoal !Text
  | AgApproveGoalTrust !GoalTrustPrompt
  | AgKickoffGoal !Text
  | AgDetachGoal
  | AgCancelAgent
  deriving (Show, Eq)

data ModelEffortAction
  = MeDiscoverModels
  | MeSelectModel !ModelTarget
  | MeToggleFavorite !ModelTarget
  | MeEffort !(Maybe Text)
  deriving (Show, Eq)

data SessionAction
  = SessQuit
  | SessSetPermissionMode !PermissionMode
  | SessRespondPermission !Int !Bool
  | SessListLogouts
  | SessLogout !LogoutProvider
  deriving (Show, Eq)

data ViewportAction
  = VpScrollTranscript !Int
  | VpScrollPermission !Int !Int
  | VpScrollHelp !Int
  deriving (Show, Eq)

-- | Actions requested by the reducer for the external environment to perform.
data TuiAction
  = WorkspaceAct !WorkspaceAction
  | AgentAct !AgentAction
  | ModelEffortAct !ModelEffortAction
  | SessionAct !SessionAction
  | ViewportAct !ViewportAction
  deriving Eq

showAct1 :: Show a => String -> a -> Int -> ShowS
showAct1 name a p = showParen (p > 10) (showString name . showChar ' ' . showsPrec 11 a)

showAct2 :: (Show a, Show b) => String -> a -> b -> Int -> ShowS
showAct2 name a b p =
  showParen (p > 10) (showString name . showChar ' ' . showsPrec 11 a . showChar ' ' . showsPrec 11 b)

showsPrecWorkspaceAction :: Int -> WorkspaceAction -> ShowS
showsPrecWorkspaceAction p = \case
  WsInitializeProject    -> showString "ActionInitializeProject"
  WsShowDiff             -> showString "ActionShowDiff"
  WsListTasks            -> showString "ActionListTasks"
  WsCopyToClipboard text -> showAct1 "ActionCopyToClipboard" text p
  WsReloadSkills         -> showString "ActionReloadSkills"

showsPrecAgentAction :: Int -> AgentAction -> ShowS
showsPrecAgentAction p = \case
  AgRunAgent prompt  -> showAct1 "ActionRunAgent" prompt p
  AgSetGoal cond     -> showAct1 "ActionSetGoal" cond p
  AgApproveGoalTrust prompt -> showAct1 "ActionApproveGoalTrust" prompt p
  AgKickoffGoal text -> showAct1 "ActionKickoffGoal" text p
  AgDetachGoal       -> showString "ActionDetachGoal"
  AgCancelAgent      -> showString "ActionCancelAgent"

showsPrecModelEffortAction :: Int -> ModelEffortAction -> ShowS
showsPrecModelEffortAction p = \case
  MeDiscoverModels      -> showString "ActionDiscoverModels"
  MeSelectModel target  -> showAct1 "ActionSelectModel" target p
  MeToggleFavorite tgt  -> showAct1 "ActionToggleFavorite" tgt p
  MeEffort requested    -> showAct1 "ActionEffort" requested p

showsPrecSessionAction :: Int -> SessionAction -> ShowS
showsPrecSessionAction p = \case
  SessQuit                       -> showString "ActionQuit"
  SessSetPermissionMode mode     -> showAct1 "ActionSetPermissionMode" mode p
  SessRespondPermission aid ok   -> showAct2 "ActionRespondPermission" aid ok p
  SessListLogouts                -> showString "ActionListLogouts"
  SessLogout provider            -> showAct1 "ActionLogout" provider p

showsPrecViewportAction :: Int -> ViewportAction -> ShowS
showsPrecViewportAction p = \case
  VpScrollTranscript delta     -> showAct1 "ActionScrollTranscript" delta p
  VpScrollPermission aid delta -> showAct2 "ActionScrollPermission" aid delta p
  VpScrollHelp delta           -> showAct1 "ActionScrollHelp" delta p

instance Show TuiAction where
  showsPrec p = \case
    WorkspaceAct action   -> showsPrecWorkspaceAction p action
    AgentAct action       -> showsPrecAgentAction p action
    ModelEffortAct action -> showsPrecModelEffortAction p action
    SessionAct action     -> showsPrecSessionAction p action
    ViewportAct action    -> showsPrecViewportAction p action

pattern ActionInitializeProject :: TuiAction
pattern ActionInitializeProject = WorkspaceAct WsInitializeProject

pattern ActionShowDiff :: TuiAction
pattern ActionShowDiff = WorkspaceAct WsShowDiff

pattern ActionListTasks :: TuiAction
pattern ActionListTasks = WorkspaceAct WsListTasks

pattern ActionCopyToClipboard :: Text -> TuiAction
pattern ActionCopyToClipboard text = WorkspaceAct (WsCopyToClipboard text)

pattern ActionReloadSkills :: TuiAction
pattern ActionReloadSkills = WorkspaceAct WsReloadSkills

pattern ActionRunAgent :: Text -> TuiAction
pattern ActionRunAgent prompt = AgentAct (AgRunAgent prompt)

pattern ActionSetGoal :: Text -> TuiAction
pattern ActionSetGoal condition = AgentAct (AgSetGoal condition)

pattern ActionApproveGoalTrust :: GoalTrustPrompt -> TuiAction
pattern ActionApproveGoalTrust prompt = AgentAct (AgApproveGoalTrust prompt)

pattern ActionKickoffGoal :: Text -> TuiAction
pattern ActionKickoffGoal prompt = AgentAct (AgKickoffGoal prompt)

pattern ActionDetachGoal :: TuiAction
pattern ActionDetachGoal = AgentAct AgDetachGoal

pattern ActionCancelAgent :: TuiAction
pattern ActionCancelAgent = AgentAct AgCancelAgent

pattern ActionQuit :: TuiAction
pattern ActionQuit = SessionAct SessQuit

pattern ActionScrollTranscript :: Int -> TuiAction
pattern ActionScrollTranscript delta = ViewportAct (VpScrollTranscript delta)

pattern ActionScrollPermission :: Int -> Int -> TuiAction
pattern ActionScrollPermission askId delta = ViewportAct (VpScrollPermission askId delta)

pattern ActionScrollHelp :: Int -> TuiAction
pattern ActionScrollHelp delta = ViewportAct (VpScrollHelp delta)

pattern ActionSetPermissionMode :: PermissionMode -> TuiAction
pattern ActionSetPermissionMode mode = SessionAct (SessSetPermissionMode mode)

pattern ActionRespondPermission :: Int -> Bool -> TuiAction
pattern ActionRespondPermission askId approved = SessionAct (SessRespondPermission askId approved)

pattern ActionDiscoverModels :: TuiAction
pattern ActionDiscoverModels = ModelEffortAct MeDiscoverModels

pattern ActionSelectModel :: ModelTarget -> TuiAction
pattern ActionSelectModel target = ModelEffortAct (MeSelectModel target)

pattern ActionToggleFavorite :: ModelTarget -> TuiAction
pattern ActionToggleFavorite target = ModelEffortAct (MeToggleFavorite target)

pattern ActionEffort :: Maybe Text -> TuiAction
pattern ActionEffort requested = ModelEffortAct (MeEffort requested)

pattern ActionListLogouts :: TuiAction
pattern ActionListLogouts = SessionAct SessListLogouts

pattern ActionLogout :: LogoutProvider -> TuiAction
pattern ActionLogout provider = SessionAct (SessLogout provider)

renderMaxTurns :: Maybe Int -> Text
renderMaxTurns = maybe "∞" (T.pack . show)

-- | Canonical list of built-in slash commands recognised by the TUI.
builtinCommands :: [Text]
builtinCommands =
  [ "/clear"
  , "/new"
  , "/logout"
  , "/help"
  , "/cost"
  , "/compact"
  , "/goal"
  , "/exit"
  , "/quit"
  , "/model"
  , "/effort"
  , "/config"
  , "/context"
  , "/resume"
  , "/plan"
  , "/diff"
  , "/tasks"
  , "/theme"
  , "/status"
  , "/memory"
  , "/init"
  , "/permissions"
  , "/fewer-permission-prompts"
  , "/doctor"
  , "/copy"
  , "/reload-skills"
  , "/mcp"
  , "/plugin"
  ]

pattern ActionScrollHistory :: Int -> TuiAction
pattern ActionScrollHistory delta = ActionScrollTranscript delta

{-# COMPLETE ActionInitializeProject, ActionShowDiff, ActionListTasks, ActionCopyToClipboard, ActionReloadSkills, ActionRunAgent, ActionSetGoal, ActionApproveGoalTrust, ActionKickoffGoal, ActionDetachGoal, ActionCancelAgent, ActionQuit, ActionScrollTranscript, ActionScrollPermission, ActionScrollHelp, ActionSetPermissionMode, ActionRespondPermission, ActionDiscoverModels, ActionSelectModel, ActionToggleFavorite, ActionEffort, ActionListLogouts, ActionLogout #-}
{-# COMPLETE ActionInitializeProject, ActionShowDiff, ActionListTasks, ActionCopyToClipboard, ActionReloadSkills, ActionRunAgent, ActionSetGoal, ActionApproveGoalTrust, ActionKickoffGoal, ActionDetachGoal, ActionCancelAgent, ActionQuit, ActionScrollHistory, ActionScrollPermission, ActionScrollHelp, ActionSetPermissionMode, ActionRespondPermission, ActionDiscoverModels, ActionSelectModel, ActionToggleFavorite, ActionEffort, ActionListLogouts, ActionLogout #-}
