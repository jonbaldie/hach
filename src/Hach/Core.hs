{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

module Hach.Core
  ( -- * The Agent Instruction Functor & Free Monad
    AgentF
      ( CoreEff
      , PolicySessionEff
      , AgentMcpTaskEff
      , WorkspaceMemoryEff
      , PromptLLM
      , ExecuteTool
      , LogEvent
      , EvaluateGoal
      , ConsultCritic
      , GoalStillAttached
      , MonotonicTime
      , CheckPermission
      , RunHook
      , SaveSession
      , LoadSession
      , SpawnAgent
      , SendMessageToAgent
      , ListRunningAgents
      , CallMcpTool
      , ListMcpTools
      , RunBackground
      , GetTaskOutput
      , StopTask
      , SendNotification
      , GitStatus
      , CreateWorktree
      , EnterWorktree
      , ExitWorktree
      , LoadMemory
      , ResolveImport
      )
  , CoreF(..)
  , PolicySessionF(..)
  , AgentMcpTaskF(..)
  , WorkspaceMemoryF(..)
  , AgentProgram(..)
  , AgentAlgebra(..)
  , foldAgentProgram

    -- * Smart Constructors
  , promptLLM
  , executeTool
  , logEvent
  , evaluateGoal
  , consultCritic
  , checkPermission
  , runHook
  , sessionStartHook
  , saveSession
  , loadSession
  , spawnAgent
  , sendMessageToAgent
  , listRunningAgents
  , callMcpTool
  , listMcpTools
  , runBackground
  , getTaskOutput
  , stopTask
  , sendNotification
  , gitStatus
  , createWorktree
  , enterWorktree
  , exitWorktree
  , loadMemory
  , resolveImport

    -- * Pure Agent Harness Loop
  , agentLoop
  , agentLoopWithHistory
  , agentStep
  , preToolHookFailureMessage
  , unproductiveRepeatLimit

    -- * Goal-Directed Loop
  , goalLoop
  , goalLoopFrom
  , goalLoopFromWithHistory
  , goalBlockCap
  , defaultBlockCap

    -- * Run Outcome
  , RunOutcome(..)
  , StopReason(..)
  , RunFailure(..)
  , runOutcome
  , ToolCallOutcome(..)
  , outcomesBlockedByHeadlessAsks
  , headlessAskBlockedMessageForOutcomes
  ) where

import Hach.Compaction (compactMessages)
import Hach.Critic (formatCriticToolOutput)
import Hach.Types
import Hach.Tools
  ( resolveTool
  , resolveToolIdentity
  , resolvedToolAuthority
  , resolvedToolCanonicalName
  , resolvedToolTarget
  )
import Control.Monad (mfilter, when)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import Data.Aeson.Types (Pair)
import qualified Data.ByteString.Lazy as BSL
import Data.Fixed (Pico)
import Data.Foldable (traverse_)
import Data.List (dropWhileEnd)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Environment (lookupEnv)
import Text.Printf (printf)
import Text.Read (readMaybe)

data CoreF next
  = CorePromptLLM ![Message] ![ToolDef] (Either (Text, Maybe TokenUsage) AssistantResponse -> next)
  | CoreExecuteTool !ToolCall (ToolResult -> next)
  | CoreLogEvent !AgentEvent next
  | CoreEvaluateGoal !Text ![Message] (GoalEvaluation -> next)
  | CoreConsultCritic !(Maybe Text) ![Message] (CriticResult -> next)
  | CoreGoalStillAttached (Bool -> next)
  | CoreMonotonicTime (Double -> next)
  deriving Functor

data PolicySessionF next
  = PolicyCheckPermission !Text !Text (Maybe PermissionDenial -> next)
  | PolicyRunHook !HookEvent !Text (HookResult -> next)
  | PolicySaveSession !SessionInfo (Text -> next)
  | PolicyLoadSession !SessionId (Maybe SessionInfo -> next)
  | PolicySendNotification !Text !Text (() -> next)
  deriving Functor

data AgentMcpTaskF next
  = AgentSpawn !Text !Text (AgentId -> next)
  | AgentSendMessage !AgentId !Text (Text -> next)
  | AgentListRunning ([AgentInfo] -> next)
  | McpCallTool !Text !Text !Text (ToolResult -> next)
  | McpListTools ([ToolDef] -> next)
  | TaskRunBackground !Text (TaskId -> next)
  | TaskGetOutput !TaskId (TaskInfo -> next)
  | TaskStop !TaskId (Bool -> next)
  deriving Functor

data WorkspaceMemoryF next
  = WorkspaceGitStatus (GitStatusInfo -> next)
  | WorkspaceCreateWorktree !Text (FilePath -> next)
  | WorkspaceEnterWorktree !FilePath (() -> next)
  | WorkspaceExitWorktree (() -> next)
  | MemoryLoad !FilePath (Text -> next)
  | MemoryResolveImport !FilePath (Text -> next)
  deriving Functor

-- | The core signature of interaction steps for an autonomous agent.
--
-- The interactions of an agent with its
-- environment (the LLM oracle, external tool runtime, and telemetry channels)
-- are modeled as a signature functor, separating the pure orchestration
-- strategy from operational interpreters.
data AgentF next
  = CoreEff (CoreF next)
  | PolicySessionEff (PolicySessionF next)
  | AgentMcpTaskEff (AgentMcpTaskF next)
  | WorkspaceMemoryEff (WorkspaceMemoryF next)
  deriving Functor

pattern PromptLLM :: [Message] -> [ToolDef] -> (Either (Text, Maybe TokenUsage) AssistantResponse -> next) -> AgentF next
pattern PromptLLM msgs tools k = CoreEff (CorePromptLLM msgs tools k)

pattern ExecuteTool :: ToolCall -> (ToolResult -> next) -> AgentF next
pattern ExecuteTool call k = CoreEff (CoreExecuteTool call k)

pattern LogEvent :: AgentEvent -> next -> AgentF next
pattern LogEvent ev next = CoreEff (CoreLogEvent ev next)

pattern EvaluateGoal :: Text -> [Message] -> (GoalEvaluation -> next) -> AgentF next
pattern EvaluateGoal cond msgs k = CoreEff (CoreEvaluateGoal cond msgs k)

pattern ConsultCritic :: Maybe Text -> [Message] -> (CriticResult -> next) -> AgentF next
pattern ConsultCritic mFocus msgs k = CoreEff (CoreConsultCritic mFocus msgs k)

pattern GoalStillAttached :: (Bool -> next) -> AgentF next
pattern GoalStillAttached k = CoreEff (CoreGoalStillAttached k)

pattern MonotonicTime :: (Double -> next) -> AgentF next
pattern MonotonicTime k = CoreEff (CoreMonotonicTime k)

pattern CheckPermission :: Text -> Text -> (Maybe PermissionDenial -> next) -> AgentF next
pattern CheckPermission tool args k = PolicySessionEff (PolicyCheckPermission tool args k)

pattern RunHook :: HookEvent -> Text -> (HookResult -> next) -> AgentF next
pattern RunHook ev payload k = PolicySessionEff (PolicyRunHook ev payload k)

pattern SaveSession :: SessionInfo -> (Text -> next) -> AgentF next
pattern SaveSession sinfo k = PolicySessionEff (PolicySaveSession sinfo k)

pattern LoadSession :: SessionId -> (Maybe SessionInfo -> next) -> AgentF next
pattern LoadSession sid k = PolicySessionEff (PolicyLoadSession sid k)

pattern SpawnAgent :: Text -> Text -> (AgentId -> next) -> AgentF next
pattern SpawnAgent role desc k = AgentMcpTaskEff (AgentSpawn role desc k)

pattern SendMessageToAgent :: AgentId -> Text -> (Text -> next) -> AgentF next
pattern SendMessageToAgent aid msg k = AgentMcpTaskEff (AgentSendMessage aid msg k)

pattern ListRunningAgents :: ([AgentInfo] -> next) -> AgentF next
pattern ListRunningAgents k = AgentMcpTaskEff (AgentListRunning k)

pattern CallMcpTool :: Text -> Text -> Text -> (ToolResult -> next) -> AgentF next
pattern CallMcpTool srv tool args k = AgentMcpTaskEff (McpCallTool srv tool args k)

pattern ListMcpTools :: ([ToolDef] -> next) -> AgentF next
pattern ListMcpTools k = AgentMcpTaskEff (McpListTools k)

pattern RunBackground :: Text -> (TaskId -> next) -> AgentF next
pattern RunBackground cmd k = AgentMcpTaskEff (TaskRunBackground cmd k)

pattern GetTaskOutput :: TaskId -> (TaskInfo -> next) -> AgentF next
pattern GetTaskOutput tid k = AgentMcpTaskEff (TaskGetOutput tid k)

pattern StopTask :: TaskId -> (Bool -> next) -> AgentF next
pattern StopTask tid k = AgentMcpTaskEff (TaskStop tid k)

pattern SendNotification :: Text -> Text -> (() -> next) -> AgentF next
pattern SendNotification title body k = PolicySessionEff (PolicySendNotification title body k)

pattern GitStatus :: (GitStatusInfo -> next) -> AgentF next
pattern GitStatus k = WorkspaceMemoryEff (WorkspaceGitStatus k)

pattern CreateWorktree :: Text -> (FilePath -> next) -> AgentF next
pattern CreateWorktree name k = WorkspaceMemoryEff (WorkspaceCreateWorktree name k)

pattern EnterWorktree :: FilePath -> (() -> next) -> AgentF next
pattern EnterWorktree path k = WorkspaceMemoryEff (WorkspaceEnterWorktree path k)

pattern ExitWorktree :: (() -> next) -> AgentF next
pattern ExitWorktree k = WorkspaceMemoryEff (WorkspaceExitWorktree k)

pattern LoadMemory :: FilePath -> (Text -> next) -> AgentF next
pattern LoadMemory path k = WorkspaceMemoryEff (MemoryLoad path k)

pattern ResolveImport :: FilePath -> (Text -> next) -> AgentF next
pattern ResolveImport path k = WorkspaceMemoryEff (MemoryResolveImport path k)

{-# COMPLETE
  PromptLLM, ExecuteTool, LogEvent, EvaluateGoal, ConsultCritic, GoalStillAttached, MonotonicTime,
  CheckPermission, RunHook, SaveSession, LoadSession, SendNotification,
  SpawnAgent, SendMessageToAgent, ListRunningAgents, CallMcpTool, ListMcpTools,
  RunBackground, GetTaskOutput, StopTask,
  GitStatus, CreateWorktree, EnterWorktree, ExitWorktree, LoadMemory, ResolveImport
  #-}

-- | The free monad over 'AgentF', describing an interactive agent script.
data AgentProgram a
  = Pure a
  | Free (AgentF (AgentProgram a))
  deriving Functor

instance Applicative AgentProgram where
  pure = Pure
  Pure f <*> Pure x = Pure (f x)
  Pure f <*> Free m = Free (fmap f <$> m)
  Free mf <*> mx    = Free (fmap (<*> mx) mf)

instance Monad AgentProgram where
  Pure x >>= f = f x
  Free m >>= f = Free (fmap (>>= f) m)

-- | Request an inference turn from the model given the dialogue context.
promptLLM :: [Message] -> [ToolDef] -> AgentProgram (Either (Text, Maybe TokenUsage) AssistantResponse)
promptLLM msgs tools = Free (PromptLLM msgs tools Pure)

-- | Invoke a specific tool in the execution environment.
executeTool :: ToolCall -> AgentProgram ToolResult
executeTool call = Free (ExecuteTool call Pure)

-- | Record a harness event (telemetry, step tracking, debugging).
logEvent :: AgentEvent -> AgentProgram ()
logEvent ev = Free (LogEvent ev (Pure ()))

preToolHookFailureMessage :: Text
preToolHookFailureMessage = "pre_tool_use hook failed."

-- | Request a goal evaluation: send the condition and transcript to the
-- evaluator LLM and receive a verdict plus reason.
evaluateGoal :: Text -> [Message] -> AgentProgram GoalEvaluation
evaluateGoal condition transcript = Free (EvaluateGoal condition transcript Pure)

consultCritic :: Maybe Text -> [Message] -> AgentProgram CriticResult
consultCritic mFocus transcript = Free (ConsultCritic mFocus transcript Pure)

-- | 'Nothing' allows the tool; a refusal retains structured permission facts.
checkPermission :: Text -> Text -> AgentProgram (Maybe PermissionDenial)
checkPermission tool args = Free (CheckPermission tool args Pure)

runHook :: HookEvent -> Text -> AgentProgram HookResult
runHook ev payload = Free (RunHook ev payload Pure)

-- | Announce a session to @session_start@ hooks, saying whether it is new or
-- resumed from a stored transcript.
sessionStartHook :: SessionId -> Bool -> AgentProgram HookResult
sessionStartHook sid resumed =
  runHook HookSessionStart $ lifecyclePayload HookSessionStart
    [ "session_id" .= sid
    , "source"     .= (if resumed then "resume" else "startup" :: Text)
    ]

-- | The JSON document a lifecycle hook receives on stdin (or as an HTTP body).
-- Unlike the tool-use events it names no tool, so the interpreter passes it
-- through whole.
lifecyclePayload :: HookEvent -> [Pair] -> Text
lifecyclePayload ev fields =
  TE.decodeUtf8 (BSL.toStrict (Aeson.encode (Aeson.object (("hook_event_name" .= ev) : fields))))

-- | Bracket one run on a submitted prompt with its lifecycle hooks.
--
-- @user_prompt_submit@ sees the prompt first: a deny keeps it from the model,
-- and any additional context rides along with it. @stop@ hears how the run
-- ended, whether it succeeded or not.
withPromptHooksDual
  :: (Text -> a)            -- ^ Outcome for a prompt the hooks rejected
  -> (a -> AgentResult)
  -> [Message]
  -> [Message]
  -> ([Message] -> [Message] -> AgentProgram a)
  -> AgentProgram a
withPromptHooksDual rejected resultOf compacted uncompacted run = do
  submitted <- runHook HookUserPromptSubmit $
    lifecyclePayload HookUserPromptSubmit ["prompt" .= submittedPrompt compacted]
  case hrDecision submitted of
    Just (PermDeny reason) -> do
      let err = "Prompt blocked by user_prompt_submit hook: " <> T.strip reason
      logEvent EvPromptDenied
      logEvent (EvHookTriggered "UserPromptSubmit" "Blocked prompt")
      logEvent (EvError err)
      pure (rejected err)
    _ -> do
      let applyCtx h = maybe h (withPromptContext h) (hrAdditionalContext submitted)
          compacted' = applyCtx compacted
          uncompacted' = applyCtx uncompacted
      logEvent (EvPromptAdmitted (submittedPrompt compacted'))
      outcome <- run compacted' uncompacted'
      _ <- runHook HookStop (lifecyclePayload HookStop (stopFields (resultOf outcome)))
      pure outcome
  where
    stopFields = \case
      AgentCompleted answer     -> ["result" .= ("completed" :: Text), "message" .= answer]
      AgentFailed err           -> ["result" .= ("failed" :: Text), "message" .= err]
      AgentMaxTurnsReached n    -> ["result" .= ("max_turns" :: Text), "turns" .= n]
      AgentBudgetExceeded sp bu -> ["result" .= ("budget_exceeded" :: Text), "spent_usd" .= sp, "budget_usd" .= bu]

-- | The prompt just submitted: the newest user message in the history.
submittedPrompt :: [Message] -> Text
submittedPrompt history = case [ p | UserMsg p <- reverse history ] of
  (p : _) -> p
  []      -> ""

-- | Attach hook-supplied context to the newest user message.
withPromptContext :: [Message] -> Text -> [Message]
withPromptContext history extra = case break isUser (reverse history) of
  (after, UserMsg p : before) ->
    reverse before ++ [UserMsg (p <> "\n[Additional Context]: " <> extra)] ++ reverse after
  _ -> history
  where
    isUser (UserMsg _) = True
    isUser _           = False

saveSession :: SessionInfo -> AgentProgram Text
saveSession sinfo = Free (SaveSession sinfo Pure)

loadSession :: SessionId -> AgentProgram (Maybe SessionInfo)
loadSession sid = Free (LoadSession sid Pure)

spawnAgent :: Text -> Text -> AgentProgram AgentId
spawnAgent role desc = Free (SpawnAgent role desc Pure)

sendMessageToAgent :: AgentId -> Text -> AgentProgram Text
sendMessageToAgent aid msg = Free (SendMessageToAgent aid msg Pure)

listRunningAgents :: AgentProgram [AgentInfo]
listRunningAgents = Free (ListRunningAgents Pure)

callMcpTool :: Text -> Text -> Text -> AgentProgram ToolResult
callMcpTool srv tool args = Free (CallMcpTool srv tool args Pure)

listMcpTools :: AgentProgram [ToolDef]
listMcpTools = Free (ListMcpTools Pure)

runBackground :: Text -> AgentProgram TaskId
runBackground cmd = Free (RunBackground cmd Pure)

getTaskOutput :: TaskId -> AgentProgram TaskInfo
getTaskOutput tid = Free (GetTaskOutput tid Pure)

stopTask :: TaskId -> AgentProgram Bool
stopTask tid = Free (StopTask tid Pure)

sendNotification :: Text -> Text -> AgentProgram ()
sendNotification title body = Free (SendNotification title body Pure)

gitStatus :: AgentProgram GitStatusInfo
gitStatus = Free (GitStatus Pure)

createWorktree :: Text -> AgentProgram FilePath
createWorktree name = Free (CreateWorktree name Pure)

enterWorktree :: FilePath -> AgentProgram ()
enterWorktree path = Free (EnterWorktree path Pure)

exitWorktree :: AgentProgram ()
exitWorktree = Free (ExitWorktree Pure)

loadMemory :: FilePath -> AgentProgram Text
loadMemory path = Free (LoadMemory path Pure)

resolveImport :: FilePath -> AgentProgram Text
resolveImport path = Free (ResolveImport path Pure)

-- | An algebra for interpreting an 'AgentProgram' in a target monad @m@.
data AgentAlgebra m = AgentAlgebra
  { interpPrompt           :: [Message] -> [ToolDef] -> m (Either (Text, Maybe TokenUsage) AssistantResponse)
  , interpTool             :: ToolCall -> m ToolResult
  , interpLog              :: AgentEvent -> m ()
  , interpEvaluate         :: Text -> [Message] -> m GoalEvaluation
  , interpConsultCritic    :: Maybe Text -> [Message] -> m CriticResult
  , interpGoalAttached     :: m Bool
  , interpMonotonicTime    :: m Double
  , interpCheckPermission  :: Text -> Text -> m (Maybe PermissionDenial)
  , interpRunHook          :: HookEvent -> Text -> m HookResult
  , interpSaveSession      :: SessionInfo -> m Text
  , interpLoadSession      :: SessionId -> m (Maybe SessionInfo)
  , interpSpawnAgent       :: Text -> Text -> m AgentId
  , interpSendMessage      :: AgentId -> Text -> m Text
  , interpListAgents       :: m [AgentInfo]
  , interpCallMcpTool      :: Text -> Text -> Text -> m ToolResult
  , interpListMcpTools     :: m [ToolDef]
  , interpRunBackground    :: Text -> m TaskId
  , interpGetTaskOutput    :: TaskId -> m TaskInfo
  , interpStopTask         :: TaskId -> m Bool
  , interpSendNotification :: Text -> Text -> m ()
  , interpGitStatus        :: m GitStatusInfo
  , interpCreateWorktree   :: Text -> m FilePath
  , interpEnterWorktree    :: FilePath -> m ()
  , interpExitWorktree     :: m ()
  , interpLoadMemory       :: FilePath -> m Text
  , interpResolveImport    :: FilePath -> m Text
  }

-- | Catamorphism: fold an 'AgentProgram' with an 'AgentAlgebra'.
foldAgentProgram :: Monad m => AgentAlgebra m -> AgentProgram a -> m a
foldAgentProgram alg = \case
  Pure a -> pure a
  Free step -> interpretStep alg step >>= foldAgentProgram alg

interpretStep :: Functor m => AgentAlgebra m -> AgentF next -> m next
interpretStep alg = \case
  CoreEff step -> stepCoreF alg step
  PolicySessionEff step -> stepPolicySessionF alg step
  AgentMcpTaskEff step -> stepAgentMcpTaskF alg step
  WorkspaceMemoryEff step -> stepWorkspaceMemoryF alg step

stepCoreF :: Functor m => AgentAlgebra m -> CoreF next -> m next
stepCoreF alg = \case
  CorePromptLLM msgs tools k -> k <$> interpPrompt alg msgs tools
  CoreExecuteTool call k -> k <$> interpTool alg call
  CoreLogEvent ev next -> next <$ interpLog alg ev
  CoreEvaluateGoal cond msgs k -> k <$> interpEvaluate alg cond msgs
  CoreConsultCritic mFocus msgs k -> k <$> interpConsultCritic alg mFocus msgs
  CoreGoalStillAttached k -> k <$> interpGoalAttached alg
  CoreMonotonicTime k -> k <$> interpMonotonicTime alg

stepPolicySessionF :: Functor m => AgentAlgebra m -> PolicySessionF next -> m next
stepPolicySessionF alg = \case
  PolicyCheckPermission tool args k -> k <$> interpCheckPermission alg tool args
  PolicyRunHook ev payload k -> k <$> interpRunHook alg ev payload
  PolicySaveSession sinfo k -> k <$> interpSaveSession alg sinfo
  PolicyLoadSession sid k -> k <$> interpLoadSession alg sid
  PolicySendNotification title body k -> k () <$ interpSendNotification alg title body

stepAgentMcpTaskF :: Functor m => AgentAlgebra m -> AgentMcpTaskF next -> m next
stepAgentMcpTaskF alg = \case
  AgentSpawn role desc k -> k <$> interpSpawnAgent alg role desc
  AgentSendMessage aid msg k -> k <$> interpSendMessage alg aid msg
  AgentListRunning k -> k <$> interpListAgents alg
  McpCallTool srv tool args k -> k <$> interpCallMcpTool alg srv tool args
  McpListTools k -> k <$> interpListMcpTools alg
  TaskRunBackground cmd k -> k <$> interpRunBackground alg cmd
  TaskGetOutput tid k -> k <$> interpGetTaskOutput alg tid
  TaskStop tid k -> k <$> interpStopTask alg tid

stepWorkspaceMemoryF :: Functor m => AgentAlgebra m -> WorkspaceMemoryF next -> m next
stepWorkspaceMemoryF alg = \case
  WorkspaceGitStatus k -> k <$> interpGitStatus alg
  WorkspaceCreateWorktree name k -> k <$> interpCreateWorktree alg name
  WorkspaceEnterWorktree path k -> k () <$ interpEnterWorktree alg path
  WorkspaceExitWorktree k -> k () <$ interpExitWorktree alg
  MemoryLoad path k -> k <$> interpLoadMemory alg path
  MemoryResolveImport path k -> k <$> interpResolveImport alg path

-- | Execute a single turn of the agent harness.
-- Returns either 'Left (finalResult, updatedHistory, spent)' if the interaction
-- has terminated (either with an answer, an error, max turns, or budget),
-- or 'Right (updatedHistory, spent)' if another turn should be taken.
agentStep
  :: AgentConfig
  -> [ToolDef]
  -> Int
  -> Pico
  -> [Message]
  -> AgentProgram (Either (AgentResult, [Message], Pico) ([Message], Pico))
agentStep cfg tools turn spent hist =
  fst <$> agentStepWithOutcomes cfg tools turn spent [] hist Nothing Nothing

-- | Execution facts are local to this run, parallel to the model-visible
-- Transcript. Legacy sessions contain no facts and cannot invent denials.
data ToolCallOutcome
  = ToolExecuted !ToolAuthority
  | ToolPermissionDenied !PermissionDenial
  | ToolHookBlocked
  | ToolInvalid
  deriving (Show, Eq)

type StepResult = Either (AgentResult, [Message], Pico) ([Message], Pico)

data StepEvidence = StepEvidence
  { seAssistant :: !(Maybe Message)
  , seToolResults :: ![Message]
  }

emptyStepEvidence :: StepEvidence
emptyStepEvidence = StepEvidence Nothing []

stepEvidenceMessages :: StepEvidence -> [Message]
stepEvidenceMessages ev = maybe id (:) (seAssistant ev) (seToolResults ev)

data StepObservation
  = NoPrompt
  | DetachedFollowup
  | PromptFailed
  | PromptSucceeded !(Maybe TokenUsage) ![ToolCallOutcome] !StepEvidence

stepOutcomes :: StepObservation -> [ToolCallOutcome]
stepOutcomes = \case
  PromptSucceeded _ outcomes _ -> outcomes
  NoPrompt                     -> []
  DetachedFollowup             -> []
  PromptFailed                 -> []

-- Fresh tool results override their compacted copies for one model request.
agentStepWithOutcomes
  :: AgentConfig -> [ToolDef] -> Int -> Pico -> [ToolCallOutcome] -> [Message]
  -> Maybe [Message] -> Maybe [Message]
  -> AgentProgram (StepResult, StepObservation)
agentStepWithOutcomes = agentStepWhen id

data TurnContext = TurnContext
  { tcConfig      :: !AgentConfig
  , tcTools       :: ![ToolDef]
  , tcTurn        :: !Int
  , tcSpent       :: !Pico
  , tcOutcomes    :: ![ToolCallOutcome]
  , tcHistory     :: ![Message]
  , tcUncompacted :: !(Maybe [Message])
  }

tcCriticHistory :: TurnContext -> [Message]
tcCriticHistory ctx = maybe (tcHistory ctx) reverse (tcUncompacted ctx)

data ToolDispatch
  = StandardToolDispatch
  | CriticToolDispatch !(Maybe Text)

data ResolvedCallMeta = ResolvedCallMeta
  { rcmCanonicalName :: !Text
  , rcmAuthority     :: !ToolAuthority
  , rcmDispatch      :: !ToolDispatch
  }

-- The automatic follow-up claims ownership immediately before dispatch, after
-- the last event that can block on a TUI checkpoint or notification.
agentStepWhen
  :: (AgentProgram (StepResult, StepObservation) -> AgentProgram (StepResult, StepObservation))
  -> AgentConfig -> [ToolDef] -> Int -> Pico -> [ToolCallOutcome] -> [Message]
  -> Maybe [Message] -> Maybe [Message]
  -> AgentProgram (StepResult, StepObservation)
agentStepWhen permit cfg tools turn spent outcomes currentHistory revUncompacted freshGoalTools
  | Just limit <- nextTurnLimit cfg turn spent = do
      result <- stopForLimit limit
      pure (Left (result, currentHistory, spent), NoPrompt)
  | otherwise = do
      let ctx = TurnContext cfg tools turn spent outcomes currentHistory revUncompacted
          modelHistory = stepModelHistory currentHistory freshGoalTools
      logEvent (EvTurnStart turn)
      logEvent (EvPromptingLLM (length modelHistory))
      permit (promptLLM modelHistory tools >>= handlePromptResponse ctx)

stepModelHistory :: [Message] -> Maybe [Message] -> [Message]
stepModelHistory currentHistory (Just results@(_:_)) =
  dropWhileEnd isToolResultMessage currentHistory ++ results
stepModelHistory currentHistory _ = currentHistory

isToolResultMessage :: Message -> Bool
isToolResultMessage ToolMsg{} = True
isToolResultMessage ToolOutcomeMsg{} = True
isToolResultMessage _ = False

observePromptSuccess :: Bool -> Maybe TokenUsage -> [ToolCallOutcome] -> Message -> [Message] -> StepObservation
observePromptSuccess keepEvidence usage newOutcomes asstMsg toolMsgs =
  PromptSucceeded usage newOutcomes $
    if keepEvidence
      then StepEvidence (Just asstMsg) toolMsgs
      else emptyStepEvidence

handlePromptResponse :: TurnContext -> Either (Text, Maybe TokenUsage) AssistantResponse -> AgentProgram (StepResult, StepObservation)
handlePromptResponse ctx (Left (err, mUsage)) = do
  let spent' = tcSpent ctx + usageCostPico mUsage
  traverse_ (logEvent . EvPrimaryErrorUsage) mUsage
  logEvent (EvError err)
  pure (Left (AgentFailed err, tcHistory ctx, spent'), PromptFailed)
handlePromptResponse ctx (Right resp) = do
  let usage = respUsage resp
      spent' = tcSpent ctx + usageCostPico usage
  logEvent (EvLLMResponse (respContent resp) (respToolCalls resp) usage)
  case respToolCalls resp of
    [] -> finishAnswerTurn ctx resp spent'
    calls -> executeToolTurn ctx resp calls spent'

finishAnswerTurn :: TurnContext -> AssistantResponse -> Pico -> AgentProgram (StepResult, StepObservation)
finishAnswerTurn ctx resp spent' = do
  let usage = respUsage resp
      content = fromMaybe "" (respContent resp)
      asstMsg = AssistantMsg (respContent resp) []
      result
        | outcomesBlockedByHeadlessAsks (tcOutcomes ctx) =
            AgentFailed (headlessAskBlockedMessageForOutcomes (tcOutcomes ctx))
        | otherwise = AgentCompleted content
  finalHistory <- compactHistory (tcConfig ctx) usage (tcHistory ctx ++ [asstMsg])
  logFinalAnswerResult result
  pure (Left (result, finalHistory, spent'), observePromptSuccess (isJust (tcUncompacted ctx)) usage [] asstMsg [])

logFinalAnswerResult :: AgentResult -> AgentProgram ()
logFinalAnswerResult (AgentCompleted answer) = logEvent (EvDone answer)
logFinalAnswerResult (AgentFailed err) = logEvent (EvError err)
logFinalAnswerResult _ = pure ()

data ToolExecResult = ToolExecResult !Message !ToolCallOutcome !Pico

executeToolTurn :: TurnContext -> AssistantResponse -> [ToolCall] -> Pico -> AgentProgram (StepResult, StepObservation)
executeToolTurn ctx resp calls spent' = do
  let usage = respUsage resp
      asstMsg = AssistantMsg (respContent resp) calls
  (toolMsgs, newOutcomes, spent'') <-
    runToolCalls (tcConfig ctx) (tcTools ctx) (tcCriticHistory ctx) (respContent resp) spent' calls
  let additions = asstMsg : toolMsgs
      observation = observePromptSuccess (isJust (tcUncompacted ctx)) usage newOutcomes asstMsg toolMsgs
  updatedHistory <- compactHistory (tcConfig ctx) usage (tcHistory ctx ++ additions)
  logEvent (EvTurnComplete (tcTurn ctx))
  case unproductiveRepeatedToolCall updatedHistory of
    Just err -> do
      logEvent (EvError err)
      pure (Left (AgentFailed err, updatedHistory, spent''), observation)
    Nothing ->
      pure (Right (updatedHistory, spent''), observation)

runToolCalls
  :: AgentConfig
  -> [ToolDef]
  -> [Message]
  -> Maybe Text
  -> Pico
  -> [ToolCall]
  -> AgentProgram ([Message], [ToolCallOutcome], Pico)
runToolCalls cfg tools history content = go [] []
  where
    go revCompleted revOutcomes currentSpent [] =
      pure (map snd (reverse revCompleted), reverse revOutcomes, currentSpent)
    go revCompleted revOutcomes currentSpent (call : rest) = do
      let (earlierCalls, earlierResults) = unzip (reverse revCompleted)
          siblings = earlierCalls ++ rest
          assistant = [AssistantMsg content siblings | isJust content || not (null siblings)]
          transcript = history ++ assistant ++ earlierResults
      ToolExecResult msg outcome callSpent <- executeSingleToolCall cfg tools transcript currentSpent call
      go ((call, msg) : revCompleted) (outcome : revOutcomes) (currentSpent + callSpent) rest

executeSingleToolCall :: AgentConfig -> [ToolDef] -> [Message] -> Pico -> ToolCall -> AgentProgram ToolExecResult
executeSingleToolCall cfg tools transcript currentSpent call = do
  logEvent (EvToolCall (functionName call) (callArgsRaw call))
  if not (isOfferedTool tools (functionName call))
    then recordInvalidTool call ("Unknown tool function: " <> functionName call)
    else case resolveCallMeta call of
      Left err -> recordInvalidTool call err
      Right _ -> runPreHookAndExecute cfg transcript currentSpent call

isOfferedTool :: [ToolDef] -> Text -> Bool
isOfferedTool tools name =
  name `elem` offered || maybe False ((`elem` offered) . fst) (resolveToolIdentity name)
  where
    offered = map toolName tools

resolveCallMeta :: ToolCall -> Either Text ResolvedCallMeta
resolveCallMeta call = case resolveTool call of
  Just (Right tool) ->
    let canonical = resolvedToolCanonicalName tool
        dispatch
          | canonical == "critic" = CriticToolDispatch (resolvedToolTarget tool)
          | otherwise = StandardToolDispatch
    in Right (ResolvedCallMeta canonical (resolvedToolAuthority tool) dispatch)
  Just (Left err) -> Left err
  Nothing -> Left ("Unknown tool function: " <> functionName call)

recordInvalidTool :: ToolCall -> Text -> AgentProgram ToolExecResult
recordInvalidTool call err = do
  let res = ToolError err
  logEvent (EvToolResult (functionName call) res)
  pure (ToolExecResult (ToolOutcomeMsg ToolOutcomeError (callId call) (functionName call) (toolResultToText res)) ToolInvalid 0)

runPreHookAndExecute :: AgentConfig -> [Message] -> Pico -> ToolCall -> AgentProgram ToolExecResult
runPreHookAndExecute cfg transcript currentSpent call = do
  preHook <- runHook HookPreToolUse (functionName call <> " " <> callArgsRaw call)
  when (isJust (hrError preHook)) $
    logEvent (EvWarning preToolHookFailureMessage)
  if isPreToolDenied preHook
    then denyByPreToolHook call
    else authorizeAndExecuteTool cfg transcript currentSpent (applyHookModifiedInput call preHook)

isPreToolDenied :: HookResult -> Bool
isPreToolDenied hook = case hrDecision hook of
  Just (PermDeny _) -> True
  _ -> False

denyByPreToolHook :: ToolCall -> AgentProgram ToolExecResult
denyByPreToolHook call = do
  logEvent (EvHookTriggered "PreToolUse" "Blocked tool execution")
  logEvent (EvPermissionDenied (functionName call) "Blocked by PreToolUse hook")
  pure (ToolExecResult (ToolOutcomeMsg ToolOutcomeDenied (callId call) (functionName call) "Execution blocked by PreToolUse hook.") ToolHookBlocked 0)

applyHookModifiedInput :: ToolCall -> HookResult -> ToolCall
applyHookModifiedInput call preHook = case hrModifiedInput preHook of
  Just newVal -> call { callArgsRaw = TE.decodeUtf8 (BSL.toStrict (Aeson.encode newVal)) }
  Nothing -> call

authorizeAndExecuteTool :: AgentConfig -> [Message] -> Pico -> ToolCall -> AgentProgram ToolExecResult
authorizeAndExecuteTool cfg transcript currentSpent call = case resolveCallMeta call of
  Left err -> recordInvalidTool call err
  Right meta -> do
    -- Registry aliases are authorized under their canonical name.
    let permissionTool = rcmCanonicalName meta
    mDenied <- checkPermission permissionTool (callArgsRaw call)
    case mDenied of
      Just denial -> do
        let reason = permissionDenialReason denial
        logEvent (EvPermissionDenied permissionTool reason)
        pure (ToolExecResult (ToolOutcomeMsg ToolOutcomeDenied (callId call) (functionName call) reason) (ToolPermissionDenied denial) 0)
      Nothing -> runAuthorizedTool cfg transcript currentSpent call meta

runAuthorizedTool :: AgentConfig -> [Message] -> Pico -> ToolCall -> ResolvedCallMeta -> AgentProgram ToolExecResult
runAuthorizedTool cfg transcript currentSpent call meta = do
  (res, callSpent) <- dispatchAuthorizedTool cfg transcript currentSpent call meta
  logEvent (EvToolResult (functionName call) res)
  let output = toolResultToText res
  postHook <- runHook HookPostToolUse (functionName call <> " " <> output)
  finalOutput <- applyPostToolContext output (hrAdditionalContext postHook)
  pure (ToolExecResult (toolResultMessage res (callId call) (functionName call) finalOutput) (ToolExecuted (rcmAuthority meta)) callSpent)

dispatchAuthorizedTool :: AgentConfig -> [Message] -> Pico -> ToolCall -> ResolvedCallMeta -> AgentProgram (ToolResult, Pico)
dispatchAuthorizedTool cfg transcript currentSpent call meta = case rcmDispatch meta of
  CriticToolDispatch mFocus -> runCriticTool cfg currentSpent mFocus transcript
  StandardToolDispatch      -> (, 0) <$> executeTool call

runCriticTool :: AgentConfig -> Pico -> Maybe Text -> [Message] -> AgentProgram (ToolResult, Pico)
runCriticTool cfg currentSpent mFocus transcript = case budgetExceeded cfg currentSpent of
  Just (spent, budget) ->
    pure (ToolError (criticBudgetExceededMessage spent budget), 0)
  Nothing ->
    consultAndAccount mFocus transcript

consultAndAccount :: Maybe Text -> [Message] -> AgentProgram (ToolResult, Pico)
consultAndAccount mFocus transcript = do
  result <- consultCritic mFocus transcript
  logCriticUsage result
  pure (criticResultToTool result, usageCostPico (criticResultUsage result))

criticBudgetExceededMessage :: Pico -> Pico -> Text
criticBudgetExceededMessage spent budget =
  "Budget exceeded before Critic consultation ($"
    <> T.pack (printf "%.4f" (picoToUsdDouble spent))
    <> " spent of $"
    <> T.pack (printf "%.4f" (picoToUsdDouble budget))
    <> " budget)."

logCriticUsage :: CriticResult -> AgentProgram ()
logCriticUsage = \case
  CriticFeedback _ prov model (Just u) ->
    logEvent (EvCriticUsage prov model u)
  CriticRequestFailed _ prov model (Just u) ->
    logEvent (EvCriticUsage prov model u)
  CriticFeedback _ _ _ Nothing -> pure ()
  CriticRequestFailed _ _ _ Nothing -> pure ()
  CriticUnavailable _ -> pure ()

criticResultUsage :: CriticResult -> Maybe TokenUsage
criticResultUsage = \case
  CriticFeedback _ _ _ u      -> u
  CriticRequestFailed _ _ _ u -> u
  CriticUnavailable _         -> Nothing

criticResultToTool :: CriticResult -> ToolResult
criticResultToTool = \case
  CriticFeedback text prov model _ ->
    ToolSuccess (formatCriticToolOutput prov model text)
  CriticRequestFailed err _ _ _ ->
    ToolError err
  CriticUnavailable err ->
    ToolError err

applyPostToolContext :: Text -> Maybe Text -> AgentProgram Text
applyPostToolContext output Nothing = pure output
applyPostToolContext output (Just extra) = do
  let combined = output <> "\n[Additional Context]: " <> extra
  logEvent (EvPostToolContext combined)
  pure combined

toolResultMessage :: ToolResult -> Text -> Text -> Text -> Message
toolResultMessage (ToolError _) = ToolOutcomeMsg ToolOutcomeError
toolResultMessage (ToolSuccess _) = ToolMsg

compactHistory :: AgentConfig -> Maybe TokenUsage -> [Message] -> AgentProgram [Message]
compactHistory cfg usage history
  | compactionTriggered cfg usage = do
      let compacted = compactMessages unproductiveRepeatLimit history
      when (compacted /= history) (logEvent EvContextCompacted)
      pure compacted
  | otherwise = pure history

compactionLimit :: AgentConfig -> Maybe Int
compactionLimit = mfilter (> 0) . cfgAutoCompactLimit

compactionTriggered :: AgentConfig -> Maybe TokenUsage -> Bool
compactionTriggered cfg usage = case (compactionLimit cfg, usage) of
  (Just limit, Just tokens) -> tuTotalTokens tokens >= limit
  _ -> False

picoToDouble :: Pico -> Double
picoToDouble = picoToUsdDouble

usageCostPico :: Maybe TokenUsage -> Pico
usageCostPico usage = fromMaybe 0 (usage >>= tuCost)

budgetExceeded :: AgentConfig -> Pico -> Maybe (Pico, Pico)
budgetExceeded cfg spent = do
  budget <- cfgMaxBudgetUsd cfg
  if spent >= budget
    then Just (spent, budget)
    else Nothing

nextTurnLimit :: AgentConfig -> Int -> Pico -> Maybe StopReason
nextTurnLimit cfg turn spent
  | maybe False (turn >) (cfgMaxTurns cfg) = Just (StopMaxTurns (turn - 1))
  | otherwise = budgetLimit cfg spent

budgetLimit :: AgentConfig -> Pico -> Maybe StopReason
budgetLimit cfg spent = uncurry StopBudget <$> budgetExceeded cfg spent

stopForLimit :: StopReason -> AgentProgram AgentResult
stopForLimit = \case
  StopMaxTurns n -> do
    logEvent (EvError "Maximum turns exceeded")
    pure (AgentMaxTurnsReached n)
  StopBudget spent budget -> do
    logEvent (EvError "Budget exceeded")
    pure (AgentBudgetExceeded spent budget)

-- | The pure, recursive agent harness loop.
-- Unfolds turns until completion or the maximum turn limit is reached, and
-- reports the run's total reported spend in USD alongside the final history.
agentLoop
  :: AgentConfig
  -> [ToolDef]
  -> [Message]
  -> AgentProgram (AgentResult, [Message], Double)
agentLoop cfg tools initialHistory =
  (\(r, c, _, s) -> (r, c, s))
    <$> agentLoopWithHistoryAndSpend cfg tools initialHistory initialHistory

-- | Run the agent loop with separate compacted and uncompacted histories so
-- multi-submission front-ends (such as the TUI) retain pre-compaction context
-- for Critic review across submissions.
agentLoopWithHistory
  :: AgentConfig
  -> [ToolDef]
  -> [Message]
  -> [Message]
  -> AgentProgram (AgentResult, [Message], [Message])
agentLoopWithHistory cfg tools compacted uncompacted =
  (\(r, c, u, _) -> (r, c, u))
    <$> agentLoopWithHistoryAndSpend cfg tools compacted uncompacted

dropDeniedPrompt :: [Message] -> [Message]
dropDeniedPrompt history = case reverse history of
  []          -> history
  msg : prior -> case msg of
    UserMsg{}         -> reverse prior
    SystemMsg{}       -> history
    GoalGuidanceMsg{} -> history
    GoalNoticeMsg{}   -> history
    AssistantMsg{}    -> history
    ToolMsg{}         -> history
    ToolOutcomeMsg{}  -> history

agentLoopWithHistoryAndSpend
  :: AgentConfig
  -> [ToolDef]
  -> [Message]
  -> [Message]
  -> AgentProgram (AgentResult, [Message], [Message], Double)
agentLoopWithHistoryAndSpend cfg tools initialCompacted initialUncompacted =
  withPromptHooksDual
    (\err -> (AgentFailed err, dropDeniedPrompt initialCompacted, dropDeniedPrompt initialUncompacted, 0))
    (\(result, _, _, _) -> result)
    initialCompacted
    initialUncompacted
    (\compacted uncompacted -> loop 1 0 [] compacted (Just (reverse uncompacted)))
  where
    loop turn spent outcomes hist revUncompacted = do
      (step, observation) <- agentStepWithOutcomes cfg tools turn spent outcomes hist revUncompacted Nothing
      let nextRevUncompacted = appendStepEvidence observation <$> revUncompacted
      case step of
        Left (result, finalHist, finalSpent) ->
          pure (result, finalHist, maybe finalHist reverse nextRevUncompacted, picoToDouble finalSpent)
        Right (nextHist, spent') ->
          loop (turn + 1) spent' (outcomes ++ stepOutcomes observation) nextHist nextRevUncompacted

appendStepEvidence :: StepObservation -> [Message] -> [Message]
appendStepEvidence observation revHist = case observation of
  PromptSucceeded _ _ stepEv -> reverse (stepEvidenceMessages stepEv) ++ revHist
  NoPrompt                   -> revHist
  DetachedFollowup           -> revHist
  PromptFailed               -> revHist

-- | Consecutive identical read-only tool calls with no intervening edit
-- after which the harness fails fast instead of burning the context window.
unproductiveRepeatLimit :: Int
unproductiveRepeatLimit = 5

defaultBlockCap :: Int
defaultBlockCap = 8

-- | Zero disables the cap. Ignore invalid or negative overrides.
goalBlockCap :: IO Int
goalBlockCap = do
  raw <- lookupEnv "CLAUDE_CODE_STOP_HOOK_BLOCK_CAP"
  pure $ fromMaybe defaultBlockCap $ do
    input <- T.strip . T.filter (/= '_') . T.pack <$> raw
    let number = fromMaybe input (T.stripPrefix "+" input)
    value <- readMaybe (T.unpack number) :: Maybe Double
    if isNaN value || isInfinite value then Nothing else do
      let whole = truncate value :: Integer
      if value == fromInteger whole && whole >= 0 && whole <= toInteger (maxBound :: Int)
        then Just (fromInteger whole)
        else Nothing

goalLoop
  :: AgentConfig -> [ToolDef] -> Text -> Int -> [Message]
  -> AgentProgram (AgentResult, [Message], GoalState, Double)
goalLoop cfg tools condition blockCap history = do
  logEvent (EvGoalSet condition)
  goalLoopFrom cfg tools (initialGoalState condition) blockCap history

data GoalRunEnv = GoalRunEnv
  { greConfig    :: !AgentConfig
  , greTools     :: ![ToolDef]
  , greCondition :: !Text
  , greBlockCap  :: !Int
  }

data GoalIterState = GoalIterState
  { gisTurn          :: !Int
  , gisSpent         :: !Pico
  , gisOutcomes      :: ![ToolCallOutcome]
  , gisUsedTools     :: !Bool
  , gisGoal          :: !GoalState
  , gisHistory       :: ![Message]
  , gisEvidence      :: !(Maybe [Message])
  , gisCriticHistory :: ![Message]
  , gisFresh         :: ![Message]
  }

-- | Run one user submission with an existing goal. Only the no-progress streak
-- and the per-run Hach turn and spend limits start over.
goalLoopFrom
  :: AgentConfig -> [ToolDef] -> GoalState -> Int -> [Message]
  -> AgentProgram (AgentResult, [Message], GoalState, Double)
goalLoopFrom cfg tools initialState blockCap initialHistory =
  (\(r, c, _, gs, s) -> (r, c, gs, s))
    <$> goalLoopFromWithHistory cfg tools initialState blockCap initialHistory initialHistory

goalLoopFromWithHistory
  :: AgentConfig -> [ToolDef] -> GoalState -> Int -> [Message] -> [Message]
  -> AgentProgram (AgentResult, [Message], [Message], GoalState, Double)
goalLoopFromWithHistory cfg tools initialState blockCap initialCompacted initialUncompacted
  | gsStatus initialState /= GoalActive = do
      (result, hist, uncompacted, spent) <-
        agentLoopWithHistoryAndSpend cfg tools initialCompacted initialUncompacted
      pure (result, hist, uncompacted, initialState, spent)
  | otherwise = do
      gs <- refreshGoalState (initialState { gsNoProgressCount = 0 })
      let env = GoalRunEnv cfg tools (gsCondition initialState) (normalizeBlockCap blockCap)
      withPromptHooksDual
        (\err -> (AgentFailed err, dropDeniedPrompt initialCompacted, dropDeniedPrompt initialUncompacted, gs, 0))
        (\(result, _, _, _, _) -> result)
        initialCompacted
        initialUncompacted
        (\compacted uncompacted -> do
          logEvent (EvGoalUpdated gs)
          goalLoopCheckpointStep env (initialGoalIterState cfg gs compacted uncompacted))

normalizeBlockCap :: Int -> Int
normalizeBlockCap blockCap
  | blockCap < 0 = defaultBlockCap
  | otherwise = blockCap

initialGoalIterState :: AgentConfig -> GoalState -> [Message] -> [Message] -> GoalIterState
initialGoalIterState cfg gs compacted uncompacted =
  GoalIterState
    { gisTurn = 1
    , gisSpent = 0
    , gisOutcomes = []
    , gisUsedTools = False
    , gisGoal = gs
    , gisHistory = compacted
    , gisEvidence = reverse compacted <$ compactionLimit cfg
    , gisCriticHistory = reverse uncompacted
    , gisFresh = []
    }

refreshGoalState :: GoalState -> AgentProgram GoalState
refreshGoalState gs = Free (MonotonicTime (Pure . (`goalStateAt` gs)))

addGoalTokens :: Maybe TokenUsage -> GoalState -> GoalState
addGoalTokens usage gs = gs { gsTokens = safeAddInt (gsTokens gs) added }
  where
    added = maybe 0 (max 0 . tuTotalTokens) usage

isToolExecuted :: ToolCallOutcome -> Bool
isToolExecuted ToolExecuted{} = True
isToolExecuted _ = False

finishGoalRun
  :: AgentResult -> [Message] -> [Message] -> GoalState -> Pico
  -> AgentProgram (AgentResult, [Message], [Message], GoalState, Double)
finishGoalRun result hist revCritic gs spent = do
  let spentUsd = picoToDouble spent
      criticHist = reverse revCritic
  when (gsStatus gs /= GoalActive) (logEvent (EvGoalCheckpointWithCritic gs hist criticHist spentUsd))
  logEvent (EvGoalUpdated gs)
  pure (result, hist, criticHist, gs, spentUsd)

retireDetachedCriticHistory :: [Message] -> [Message]
retireDetachedCriticHistory [] = []
retireDetachedCriticHistory hist@(msg : rest) = case msg of
  GoalGuidanceMsg{} -> rest
  SystemMsg{}       -> hist
  UserMsg{}         -> hist
  GoalNoticeMsg{}   -> hist
  AssistantMsg{}    -> hist
  ToolMsg{}         -> hist
  ToolOutcomeMsg{}  -> hist

goalLoopCheckpointStep
  :: GoalRunEnv -> GoalIterState
  -> AgentProgram (AgentResult, [Message], [Message], GoalState, Double)
goalLoopCheckpointStep env st = do
  logEvent (EvGoalCheckpointWithCritic (gisGoal st) (gisHistory st) (reverse (gisCriticHistory st)) (picoToDouble (gisSpent st)))
  runGoalStep env id st

runGoalStep
  :: GoalRunEnv
  -> (AgentProgram (StepResult, StepObservation) -> AgentProgram (StepResult, StepObservation))
  -> GoalIterState
  -> AgentProgram (AgentResult, [Message], [Message], GoalState, Double)
runGoalStep env permit st = do
  (step, observation) <- agentStepWhen permit (greConfig env) (greTools env)
    (gisTurn st) (gisSpent st) (gisOutcomes st) (gisHistory st) (Just (gisCriticHistory st)) (gisFresh st <$ gisEvidence st)
  st' <- applyStepObservation (greConfig env) observation st
  handleGoalStepResult env st' observation step

applyStepObservation :: AgentConfig -> StepObservation -> GoalIterState -> AgentProgram GoalIterState
applyStepObservation cfg observation st = do
  let newOutcomes = stepOutcomes observation
      usedTools' = gisUsedTools st || any isToolExecuted newOutcomes
      progressed = if usedTools' then (gisGoal st) { gsNoProgressCount = 0 } else gisGoal st
      (evidence', fresh') = updateGoalEvidence cfg observation (gisEvidence st)
      critic' = appendStepEvidence observation (gisCriticHistory st)
      withTokens = applyObservationTokens observation progressed
  gs' <- refreshGoalState withTokens
  pure st
    { gisOutcomes = gisOutcomes st ++ newOutcomes
    , gisUsedTools = usedTools'
    , gisGoal = gs'
    , gisEvidence = evidence'
    , gisCriticHistory = critic'
    , gisFresh = fresh'
    }

applyObservationTokens :: StepObservation -> GoalState -> GoalState
applyObservationTokens = \case
  PromptSucceeded usage _ _ -> addGoalTokens usage
  NoPrompt                  -> id
  DetachedFollowup          -> id
  PromptFailed              -> id

updateGoalEvidence :: AgentConfig -> StepObservation -> Maybe [Message] -> (Maybe [Message], [Message])
updateGoalEvidence cfg observation evidence = case observation of
  PromptSucceeded usage _ stepEv ->
    ( appendStepEvidence observation <$> evidence
    , if compactionTriggered cfg usage then seToolResults stepEv else []
    )
  NoPrompt         -> (evidence, [])
  DetachedFollowup -> (evidence, [])
  PromptFailed     -> (evidence, [])

handleGoalStepResult
  :: GoalRunEnv -> GoalIterState -> StepObservation -> StepResult
  -> AgentProgram (AgentResult, [Message], [Message], GoalState, Double)
handleGoalStepResult env st observation = \case
  Right (nextHist, spent') -> do
    logEvent (EvGoalUpdated (gisGoal st))
    goalLoopCheckpointStep env st
      { gisTurn = gisTurn st + 1
      , gisSpent = spent'
      , gisHistory = nextHist
      }
  Left (result, completed, spent') | DetachedFollowup <- observation -> do
    let retiredCritic = retireDetachedCriticHistory (gisCriticHistory st)
    logEvent (EvGoalCheckpointWithCritic (gisGoal st) completed (reverse retiredCritic) (picoToDouble spent'))
    finishGoalRun result completed retiredCritic (gisGoal st) spent'
  Left (result@AgentCompleted{}, finalHist, spent') ->
    handleCompletedGoalStep env st { gisHistory = finalHist, gisSpent = spent' } result
  Left (result@(AgentFailed err), finalHist, spent')
    | PromptFailed <- observation, Just kind <- goalUnrecoverableReason err ->
        clearGoalAfterUnrecoverable env result finalHist (gisCriticHistory st) (gisGoal st) spent' err kind
  Left (result, finalHist, spent') ->
    finishGoalRun result finalHist (gisCriticHistory st) (gisGoal st) spent'

handleCompletedGoalStep
  :: GoalRunEnv -> GoalIterState -> AgentResult
  -> AgentProgram (AgentResult, [Message], [Message], GoalState, Double)
handleCompletedGoalStep env st result =
  case budgetLimit (greConfig env) (gisSpent st) of
    Just limit -> do
      stopped <- stopForLimit limit
      finishGoalRun stopped (gisHistory st) (gisCriticHistory st) (gisGoal st) (gisSpent st)
    Nothing -> evaluateGoalTurn env st result

clearGoalAfterUnrecoverable
  :: GoalRunEnv -> AgentResult -> [Message] -> [Message] -> GoalState -> Pico -> Text -> Text
  -> AgentProgram (AgentResult, [Message], [Message], GoalState, Double)
clearGoalAfterUnrecoverable env result finalHist revCritic gs spent err kind = do
  logEvent (EvGoalCleared (greCondition env))
  logEvent (EvGoalMessage ("Goal cleared after an unrecoverable error (" <> kind
    <> "): \"" <> err <> "\". Run /goal again to continue."))
  finishGoalRun result finalHist revCritic (gs { gsStatus = GoalCleared }) spent

evaluateGoalTurn
  :: GoalRunEnv -> GoalIterState -> AgentResult
  -> AgentProgram (AgentResult, [Message], [Message], GoalState, Double)
evaluateGoalTurn env st result = do
  logEvent (EvGoalCheckpointWithCritic (gisGoal st) (gisHistory st) (reverse (gisCriticHistory st)) (picoToDouble (gisSpent st)))
  evaluation <- evaluateGoal (greCondition env) (maybe (gisHistory st) reverse (gisEvidence st))
  let attempts = goalEvaluationAttempts evaluation
      usage = goalEvaluationUsage evaluation
      spent' = gisSpent st + usageCostPico usage
  emitGoalEvaluationUsage attempts usage
  gs' <- refreshGoalState (addGoalTokens usage (gisGoal st))
  let st' = st { gisGoal = gs', gisSpent = spent' }
  case evaluation of
    GoalEvaluatorError err _ -> handleEvaluatorError env st' result err
    GoalEvaluation verdict reason _ -> handleGoalVerdict env st' result verdict reason

emitGoalEvaluationUsage :: [GoalEvalAttemptUsage] -> Maybe TokenUsage -> AgentProgram ()
emitGoalEvaluationUsage [] mUsage = traverse_ (logEvent . EvGoalEvaluationUsage) mUsage
emitGoalEvaluationUsage attempts _ =
  traverse_ (\GoalEvalAttemptUsage{..} -> logEvent (EvGoalEvaluationAttemptUsage geauProvider geauModel geauUsage)) attempts

goalEvaluationUsage :: GoalEvaluation -> Maybe TokenUsage
goalEvaluationUsage (GoalEvaluation _ _ u) = u
goalEvaluationUsage (GoalEvaluatorError _ u) = u

handleEvaluatorError
  :: GoalRunEnv -> GoalIterState -> AgentResult -> Text
  -> AgentProgram (AgentResult, [Message], [Message], GoalState, Double)
handleEvaluatorError env st result err = do
  logEvent (EvGoalMessage ("Goal evaluator error: " <> err
    <> ". The goal stays set; the next turn is evaluated again."))
  paused <- maybe (pure result) stopForLimit (budgetLimit (greConfig env) (gisSpent st))
  finishGoalRun paused (gisHistory st) (gisCriticHistory st) (gisGoal st) (gisSpent st)

handleGoalVerdict
  :: GoalRunEnv -> GoalIterState -> AgentResult -> GoalVerdict -> Text
  -> AgentProgram (AgentResult, [Message], [Message], GoalState, Double)
handleGoalVerdict env st result verdict reason = do
  let checked = (gisGoal st)
        { gsTurnCount = gsTurnCount (gisGoal st) + 1
        , gsLastVerdict = Just verdict
        , gsLastReason = Just reason
        }
      st' = st { gisGoal = checked }
  logEvent (EvGoalEvaluated verdict reason)
  case verdict of
    GoalMet ->
      concludeGoalWithNotice env st' result GoalAchieved (EvGoalAchieved (greCondition env)) "Goal achieved" reason
    GoalImpossible ->
      concludeGoalWithNotice env st' result GoalFailed (EvGoalFailed (greCondition env) reason) "Goal could not be achieved" reason
    GoalNotYetMet ->
      advanceUnmetGoal env st' result reason

concludeGoalWithNotice
  :: GoalRunEnv -> GoalIterState -> AgentResult -> GoalStatus -> AgentEvent -> Text -> Text
  -> AgentProgram (AgentResult, [Message], [Message], GoalState, Double)
concludeGoalWithNotice env st result status event title reason = do
  logEvent event
  let gs = gisGoal st
      notice = title <> " (" <> goalSummaryText gs <> "): " <> greCondition env
        <> if T.null reason then "" else "\nEvaluator: " <> reason
      noticeMsg = GoalNoticeMsg notice
  logEvent (EvGoalMessage notice)
  finishGoalRun result (gisHistory st ++ [noticeMsg]) (noticeMsg : gisCriticHistory st) (gs { gsStatus = status }) (gisSpent st)

advanceUnmetGoal
  :: GoalRunEnv -> GoalIterState -> AgentResult -> Text
  -> AgentProgram (AgentResult, [Message], [Message], GoalState, Double)
advanceUnmetGoal env st result reason = do
  let checked = gisGoal st
      streak = if gisUsedTools st then 0 else gsNoProgressCount checked + 1
      active = checked { gsNoProgressCount = streak }
      cap = greBlockCap env
  case nextTurnLimit (greConfig env) (gisTurn st + 1) (gisSpent st) of
    Just limit -> do
      stopped <- stopForLimit limit
      finishGoalRun stopped (gisHistory st) (gisCriticHistory st) active (gisSpent st)
    Nothing | cap > 0 && streak >= cap -> do
      logEvent (EvGoalBlocked (greCondition env))
      logEvent (EvGoalMessage ("Goal paused after " <> T.pack (show cap)
        <> " turns in a row without tool use; it stays set and evaluation resumes after your next prompt."))
      finishGoalRun result (gisHistory st) (gisCriticHistory st) (active { gsNoProgressCount = 0 }) (gisSpent st)
    Nothing ->
      dispatchGoalFollowup env st { gisGoal = active } result reason

dispatchGoalFollowup
  :: GoalRunEnv -> GoalIterState -> AgentResult -> Text
  -> AgentProgram (AgentResult, [Message], [Message], GoalState, Double)
dispatchGoalFollowup env st result reason = do
  let active = gisGoal st
      guidance = "Goal not yet met (turn " <> T.pack (show (gsTurnCount active))
        <> " · " <> goalDurationText (gsElapsedSeconds active)
        <> " · " <> goalTokensText (gsTokens active) <> " tokens): " <> reason
        <> "\nGoal: " <> greCondition env
      message = GoalGuidanceMsg guidance
      nextHist = gisHistory st ++ [message]
      nextCritic = message : gisCriticHistory st
      permit = permitAttachedFollowup result (gisHistory st) (gisSpent st)
  logEvent (EvGoalCheckpointWithCritic active nextHist (reverse nextCritic) (picoToDouble (gisSpent st)))
  logEvent (EvGoalUpdated active)
  logEvent (EvGoalMessage guidance)
  runGoalStep env permit st
    { gisTurn = gisTurn st + 1
    , gisUsedTools = False
    , gisHistory = nextHist
    , gisEvidence = (message :) <$> gisEvidence st
    , gisCriticHistory = nextCritic
    , gisFresh = []
    }

permitAttachedFollowup
  :: AgentResult -> [Message] -> Pico
  -> AgentProgram (StepResult, StepObservation)
  -> AgentProgram (StepResult, StepObservation)
permitAttachedFollowup result hist spent start = do
  attached <- Free (GoalStillAttached Pure)
  let detached = pure (Left (result, hist, spent), DetachedFollowup)
  if not attached
    then detached
    else start >>= \case
      failed@(_, PromptFailed) -> do
        stillAttached <- Free (GoalStillAttached Pure)
        if stillAttached then pure failed else detached
      completed -> pure completed

-- | Why a run stopped before finishing: a configured limit was reached.
data StopReason
  = StopMaxTurns !Int
  | StopBudget !Pico !Pico  -- ^ spent, budget
  deriving (Show, Eq)

-- | Why a run failed.
data RunFailure
  = AgentError !Text  -- ^ the agent loop itself failed
  | GoalNotMet !Text  -- ^ the run finished but its goal was not achieved
  deriving (Show, Eq)

-- | What a finished run means for the user, shared by every front-end.
data RunOutcome
  = RunSucceeded !Text
  | RunStopped !StopReason
  | RunFailed !RunFailure
  deriving (Show, Eq)

-- | Classify a finished run from its result and, for goal runs, the final
-- goal state returned by 'goalLoop'. A completed answer only counts as
-- success when there is no goal or the goal was achieved.
runOutcome :: AgentResult -> Maybe GoalState -> RunOutcome
runOutcome result mGs = case result of
  AgentMaxTurnsReached n           -> RunStopped (StopMaxTurns n)
  AgentBudgetExceeded spent budget -> RunStopped (StopBudget spent budget)
  AgentFailed err                  -> RunFailed (AgentError err)
  AgentCompleted ans -> case mGs of
    Just gs | gsStatus gs /= GoalAchieved -> RunFailed (GoalNotMet (goalShortfall gs))
    _                                     -> RunSucceeded ans
  where
    goalShortfall gs = case gsLastReason gs of
      Just r | not (T.null (T.strip r)) -> r
      _                                 -> "condition not satisfied"

-- | A headless approval refusal blocks completion only if no mutation ran.
-- Executed errors count as execution too: this diagnoses approval, not tool
-- success. Output text, hook context, and legacy Transcript text are irrelevant.
outcomesBlockedByHeadlessAsks :: [ToolCallOutcome] -> Bool
outcomesBlockedByHeadlessAsks outcomes =
  any isHeadlessMutationDenial outcomes && not (any isExecutedMutation outcomes)
  where
    isHeadlessMutationDenial (ToolPermissionDenied (HeadlessAskDenied _ authority)) = isMutationAuthority authority
    isHeadlessMutationDenial _ = False
    isExecutedMutation (ToolExecuted authority) = isMutationAuthority authority
    isExecutedMutation _ = False

isMutationAuthority :: ToolAuthority -> Bool
isMutationAuthority authority = authority `elem` [AuthorityWorkspaceWrite, AuthorityCommand]

headlessAskBlockedMessageForOutcomes :: [ToolCallOutcome] -> Text
headlessAskBlockedMessageForOutcomes outcomes =
  let denials = [ (mode, authority)
                | ToolPermissionDenied (HeadlessAskDenied mode authority) <- outcomes
                , isMutationAuthority authority
                ]
      modes = map fst denials
      recoveryMode
        | ModeDontAsk `elem` modes = ModeDontAsk
        | ModeAcceptEdits `elem` modes = ModeAcceptEdits
        | ModeAuto `elem` modes = ModeAuto
        | otherwise = ModeDefault
  in headlessAskBlockedMessage recoveryMode (map snd denials)

isMutationTool :: Text -> Bool
isMutationTool name =
  case resolveToolIdentity name of
    Just (_, AuthorityRead) -> False
    Just _ -> True
    Nothing -> True

-- | Fail-fast detector for a stuck model that keeps issuing the same
-- read-only tool call. A mutation (write/command) resets the streak.
unproductiveRepeatedToolCall :: [Message] -> Maybe Text
unproductiveRepeatedToolCall hist =
  case map toolCallSignature (reverse (assistantToolCalls hist)) of
    (Just sig@(CallSig name args) : rest) ->
      let streak = 1 + length (takeWhile (== Just sig) rest)
      in if streak >= unproductiveRepeatLimit
           then Just (repeatedToolCallError name args streak)
           else Nothing
    _ -> Nothing

assistantToolCalls :: [Message] -> [ToolCall]
assistantToolCalls = concatMap $ \case
  AssistantMsg _ calls -> calls
  _ -> []

data CallSig = CallSig !Text !ArgSig
  deriving (Eq)

data ArgSig = ParsedArg !Aeson.Value | RawArg !Text
  deriving (Eq)

toolCallSignature :: ToolCall -> Maybe CallSig
toolCallSignature call
  | isMutationTool (functionName call) = Nothing
  | otherwise =
      Just (CallSig (canonicalToolName (functionName call)) (argSignature (callArgsRaw call)))

canonicalToolName :: Text -> Text
canonicalToolName name =
  case resolveToolIdentity name of
    Just (canonical, _) -> canonical
    Nothing -> name

argSignature :: Text -> ArgSig
argSignature raw =
  case Aeson.eitherDecodeStrict (TE.encodeUtf8 raw) of
    Right value -> ParsedArg value
    Left _ -> RawArg (T.strip raw)

repeatedToolCallError :: Text -> ArgSig -> Int -> Text
repeatedToolCallError name args streak =
  "Unproductive repeated tool call: "
  <> name
  <> " "
  <> argSigText args
  <> " ("
  <> T.pack (show streak)
  <> " times with no intervening edit)"

argSigText :: ArgSig -> Text
argSigText (ParsedArg value) = TE.decodeUtf8 (BSL.toStrict (Aeson.encode value))
argSigText (RawArg raw) = raw
