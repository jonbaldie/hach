{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Hach.Core
  ( -- * The Agent Instruction Functor & Free Monad
    AgentF(..)
  , AgentProgram(..)
  , AgentAlgebra(..)
  , foldAgentProgram

    -- * Smart Constructors
  , promptLLM
  , executeTool
  , logEvent
  , evaluateGoal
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
  , agentStep
  , unproductiveRepeatLimit

    -- * Goal-Directed Loop
  , goalLoop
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

import Hach.Types
import Hach.Tools (resolveTool, resolveToolIdentity, resolvedToolCanonicalName, resolvedToolAuthority)
import Control.Monad (forM)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import Data.Aeson.Types (Pair)
import qualified Data.ByteString.Lazy as BSL
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

-- | The core signature of interaction steps for an autonomous agent.
--
-- The interactions of an agent with its
-- environment (the LLM oracle, external tool runtime, and telemetry channels)
-- are modeled as a signature functor, separating the pure orchestration
-- strategy from operational interpreters.
data AgentF next
  = PromptLLM ![Message] ![ToolDef] (Either Text AssistantResponse -> next)
  | ExecuteTool !ToolCall (ToolResult -> next)
  | LogEvent !AgentEvent next
  | EvaluateGoal !Text ![Message] (GoalEvaluation -> next)
  | CheckPermission !Text !Text (Maybe PermissionDenial -> next)
  | RunHook !HookEvent !Text (HookResult -> next)
  | SaveSession !SessionInfo (Text -> next)
  | LoadSession !SessionId (Maybe SessionInfo -> next)
  | SpawnAgent !Text !Text (AgentId -> next)
  | SendMessageToAgent !AgentId !Text (Text -> next)
  | ListRunningAgents ([AgentInfo] -> next)
  | CallMcpTool !Text !Text !Text (ToolResult -> next)
  | ListMcpTools ([ToolDef] -> next)
  | RunBackground !Text (TaskId -> next)
  | GetTaskOutput !TaskId (TaskInfo -> next)
  | StopTask !TaskId (Bool -> next)
  | SendNotification !Text !Text (() -> next)
  | GitStatus (GitStatusInfo -> next)
  | CreateWorktree !Text (FilePath -> next)
  | EnterWorktree !FilePath (() -> next)
  | ExitWorktree (() -> next)
  | LoadMemory !FilePath (Text -> next)
  | ResolveImport !FilePath (Text -> next)
  deriving Functor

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
promptLLM :: [Message] -> [ToolDef] -> AgentProgram (Either Text AssistantResponse)
promptLLM msgs tools = Free (PromptLLM msgs tools Pure)

-- | Invoke a specific tool in the execution environment.
executeTool :: ToolCall -> AgentProgram ToolResult
executeTool call = Free (ExecuteTool call Pure)

-- | Record a harness event (telemetry, step tracking, debugging).
logEvent :: AgentEvent -> AgentProgram ()
logEvent ev = Free (LogEvent ev (Pure ()))

-- | Request a goal evaluation: send the condition and transcript to the
-- evaluator LLM and receive a verdict plus reason.
evaluateGoal :: Text -> [Message] -> AgentProgram GoalEvaluation
evaluateGoal condition transcript = Free (EvaluateGoal condition transcript Pure)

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
withPromptHooks
  :: (Text -> a)            -- ^ Outcome for a prompt the hooks rejected
  -> (a -> AgentResult)
  -> [Message]
  -> ([Message] -> AgentProgram a)
  -> AgentProgram a
withPromptHooks rejected resultOf history run = do
  submitted <- runHook HookUserPromptSubmit $
    lifecyclePayload HookUserPromptSubmit ["prompt" .= submittedPrompt history]
  case hrDecision submitted of
    Just (PermDeny reason) -> do
      let err = "Prompt blocked by user_prompt_submit hook: " <> T.strip reason
      logEvent (EvHookTriggered "UserPromptSubmit" "Blocked prompt")
      logEvent (EvError err)
      pure (rejected err)
    _ -> do
      outcome <- run (maybe history (withPromptContext history) (hrAdditionalContext submitted))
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
  { interpPrompt           :: [Message] -> [ToolDef] -> m (Either Text AssistantResponse)
  , interpTool             :: ToolCall -> m ToolResult
  , interpLog              :: AgentEvent -> m ()
  , interpEvaluate         :: Text -> [Message] -> m GoalEvaluation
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
  Free step -> case step of
    PromptLLM msgs tools k -> do
      resp <- interpPrompt alg msgs tools
      foldAgentProgram alg (k resp)
    ExecuteTool call k -> do
      res <- interpTool alg call
      foldAgentProgram alg (k res)
    LogEvent ev next -> do
      interpLog alg ev
      foldAgentProgram alg next
    EvaluateGoal cond msgs k -> do
      eval <- interpEvaluate alg cond msgs
      foldAgentProgram alg (k eval)
    CheckPermission tool args k -> do
      decision <- interpCheckPermission alg tool args
      foldAgentProgram alg (k decision)
    RunHook ev payload k -> do
      res <- interpRunHook alg ev payload
      foldAgentProgram alg (k res)
    SaveSession sinfo k -> do
      sid <- interpSaveSession alg sinfo
      foldAgentProgram alg (k sid)
    LoadSession sid k -> do
      res <- interpLoadSession alg sid
      foldAgentProgram alg (k res)
    SpawnAgent role desc k -> do
      aid <- interpSpawnAgent alg role desc
      foldAgentProgram alg (k aid)
    SendMessageToAgent aid msg k -> do
      reply <- interpSendMessage alg aid msg
      foldAgentProgram alg (k reply)
    ListRunningAgents k -> do
      agents <- interpListAgents alg
      foldAgentProgram alg (k agents)
    CallMcpTool srv tool args k -> do
      res <- interpCallMcpTool alg srv tool args
      foldAgentProgram alg (k res)
    ListMcpTools k -> do
      tools <- interpListMcpTools alg
      foldAgentProgram alg (k tools)
    RunBackground cmd k -> do
      tid <- interpRunBackground alg cmd
      foldAgentProgram alg (k tid)
    GetTaskOutput tid k -> do
      info <- interpGetTaskOutput alg tid
      foldAgentProgram alg (k info)
    StopTask tid k -> do
      ok <- interpStopTask alg tid
      foldAgentProgram alg (k ok)
    SendNotification title body k -> do
      interpSendNotification alg title body
      foldAgentProgram alg (k ())
    GitStatus k -> do
      st <- interpGitStatus alg
      foldAgentProgram alg (k st)
    CreateWorktree name k -> do
      path <- interpCreateWorktree alg name
      foldAgentProgram alg (k path)
    EnterWorktree path k -> do
      interpEnterWorktree alg path
      foldAgentProgram alg (k ())
    ExitWorktree k -> do
      interpExitWorktree alg
      foldAgentProgram alg (k ())
    LoadMemory path k -> do
      content <- interpLoadMemory alg path
      foldAgentProgram alg (k content)
    ResolveImport path k -> do
      content <- interpResolveImport alg path
      foldAgentProgram alg (k content)

-- | Execute a single turn of the agent harness.
-- Returns either 'Left (finalResult, updatedHistory, spent)' if the interaction
-- has terminated (either with an answer, an error, max turns, or budget),
-- or 'Right (updatedHistory, spent)' if another turn should be taken.
agentStep
  :: AgentConfig
  -> [ToolDef]
  -> Int
  -> Double
  -> [Message]
  -> AgentProgram (Either (AgentResult, [Message], Double) ([Message], Double))
agentStep cfg tools turn spent hist = do
  (step, _) <- agentStepWithOutcomes cfg tools turn spent [] hist
  pure step

-- | Execution facts are local to this run, parallel to the model-visible
-- Transcript. Legacy sessions contain no facts and cannot invent denials.
data ToolCallOutcome
  = ToolExecuted !ToolAuthority
  | ToolPermissionDenied !PermissionDenial
  | ToolHookBlocked
  | ToolInvalid
  deriving (Show, Eq)

type StepResult = Either (AgentResult, [Message], Double) ([Message], Double)

agentStepWithOutcomes
  :: AgentConfig -> [ToolDef] -> Int -> Double -> [ToolCallOutcome] -> [Message]
  -> AgentProgram (StepResult, [ToolCallOutcome])
agentStepWithOutcomes cfg tools turn spent outcomes currentHistory
  | maybe False (turn >) (cfgMaxTurns cfg) = do
      logEvent (EvError "Maximum turns exceeded")
      pure (Left (AgentMaxTurnsReached (turn - 1), currentHistory, spent), outcomes)
  | Just budget <- cfgMaxBudgetUsd cfg, spent >= budget = do
      logEvent (EvError "Budget exceeded")
      pure (Left (AgentBudgetExceeded spent budget, currentHistory, spent), outcomes)
  | otherwise = do
      logEvent (EvTurnStart turn)
      logEvent (EvPromptingLLM (length currentHistory))
      promptLLM currentHistory tools >>= \case
        Left err -> do
          logEvent (EvError err)
          pure (Left (AgentFailed err, currentHistory, spent), outcomes)
        Right resp -> do
          logEvent (EvLLMResponse (respContent resp) (respToolCalls resp) (respUsage resp))
          let spent' = spent + responseCostUsd resp

          case respToolCalls resp of
            [] -> do
              -- The assistant did not call any tools; return its final message.
              let content = fromMaybe "" (respContent resp)
                  finalHistory = currentHistory ++ [AssistantMsg (respContent resp) []]
                  result
                    | outcomesBlockedByHeadlessAsks outcomes =
                        AgentFailed (headlessAskBlockedMessageForOutcomes outcomes)
                    | otherwise = AgentCompleted content
              case result of
                AgentCompleted answer -> logEvent (EvDone answer)
                AgentFailed err -> logEvent (EvError err)
                _ -> pure ()
              pure (Left (result, finalHistory, spent'), outcomes)

            calls -> do
              -- The assistant invoked one or more tools.
              -- Record the assistant's intention in history first.
              let asstMsg = AssistantMsg (respContent resp) calls
              -- Execute each tool call in sequence, checking hooks and permissions.
              toolResults <- forM calls $ \call -> do
                logEvent (EvToolCall (functionName call) (callArgsRaw call))
                let offered = map toolName tools
                    name = functionName call
                    available = name `elem` offered || maybe False ((`elem` offered) . fst) (resolveToolIdentity name)
                case if available then resolveTool call else Nothing of
                  Just (Right _) -> do
                    -- 1. Hook PreToolUse
                    preHook <- runHook HookPreToolUse (functionName call <> " " <> callArgsRaw call)
                    let isBlocked = case hrDecision preHook of
                          Just (PermDeny _) -> True
                          _                 -> False
                    if isBlocked
                      then do
                        logEvent (EvHookTriggered "PreToolUse" "Blocked tool execution")
                        logEvent (EvPermissionDenied (functionName call) "Blocked by PreToolUse hook")
                        pure (ToolMsg (callId call) (functionName call) "Execution blocked by PreToolUse hook.", ToolHookBlocked)
                      else do
                        let effectiveCall = case hrModifiedInput preHook of
                              Just newVal -> call { callArgsRaw = TE.decodeUtf8 (BSL.toStrict (Aeson.encode newVal)) }
                              Nothing     -> call
                        case resolveTool effectiveCall of
                          Just (Right tool) -> do
                            -- Registry aliases are authorized under their canonical name.
                            let permissionTool = resolvedToolCanonicalName tool
                            mDenied <- checkPermission permissionTool (callArgsRaw effectiveCall)
                            case mDenied of
                              Just denial -> do
                                let reason = permissionDenialReason denial
                                logEvent (EvPermissionDenied permissionTool reason)
                                pure (ToolMsg (callId effectiveCall) (functionName effectiveCall) reason, ToolPermissionDenied denial)
                              Nothing -> do
                                res <- executeTool effectiveCall
                                logEvent (EvToolResult (functionName effectiveCall) res)
                                postHook <- runHook HookPostToolUse (functionName effectiveCall <> " " <> toolResultToText res)
                                let baseOutput = toolResultToText res
                                    finalOutput = case hrAdditionalContext postHook of
                                      Just extra -> baseOutput <> "\n[Additional Context]: " <> extra
                                      Nothing    -> baseOutput
                                pure (ToolMsg (callId effectiveCall) (functionName effectiveCall) finalOutput, ToolExecuted (resolvedToolAuthority tool))
                          Just (Left err) -> do
                            let res = ToolError err
                            logEvent (EvToolResult (functionName effectiveCall) res)
                            pure (ToolMsg (callId effectiveCall) (functionName effectiveCall) (toolResultToText res), ToolInvalid)
                          Nothing -> do
                            let res = ToolError ("Unknown tool function: " <> functionName effectiveCall)
                            logEvent (EvToolResult (functionName effectiveCall) res)
                            pure (ToolMsg (callId effectiveCall) (functionName effectiveCall) (toolResultToText res), ToolInvalid)
                  Just (Left err) -> do
                        let res = ToolError err
                        logEvent (EvToolResult (functionName call) res)
                        pure (ToolMsg (callId call) (functionName call) (toolResultToText res), ToolInvalid)
                  Nothing -> do
                    let res = ToolError ("Unknown tool function: " <> functionName call)
                    logEvent (EvToolResult (functionName call) res)
                    pure (ToolMsg (callId call) (functionName call) (toolResultToText res), ToolInvalid)

              let (toolMsgs, newOutcomes) = unzip toolResults
                  outcomes' = outcomes ++ newOutcomes
                  updatedHistory = currentHistory ++ [asstMsg] ++ toolMsgs
              logEvent (EvTurnComplete turn)
              case unproductiveRepeatedToolCall updatedHistory of
                Just err -> do
                  logEvent (EvError err)
                  pure (Left (AgentFailed err, updatedHistory, spent'), outcomes')
                Nothing ->
                  pure (Right (updatedHistory, spent'), outcomes')

responseCostUsd :: AssistantResponse -> Double
responseCostUsd resp = fromMaybe 0 (respUsage resp >>= tuCost)

-- | Reported cost of a goal-evaluator request, or 0 when not reported.
evaluationCostUsd :: GoalEvaluation -> Double
evaluationCostUsd eval = fromMaybe 0 (geUsage eval >>= tuCost)

-- | The pure, recursive agent harness loop.
-- Unfolds turns until completion or the maximum turn limit is reached, and
-- reports the run's total reported spend in USD alongside the final history.
agentLoop
  :: AgentConfig
  -> [ToolDef]
  -> [Message]
  -> AgentProgram (AgentResult, [Message], Double)
agentLoop cfg tools initialHistory =
  withPromptHooks (\err -> (AgentFailed err, initialHistory, 0)) (\(result, _, _) -> result)
    initialHistory (loop 1 0 [])
  where
    loop turn spent outcomes hist = do
      (step, outcomes') <- agentStepWithOutcomes cfg tools turn spent outcomes hist
      case step of
        Left done -> pure done
        Right (nextHist, spent') -> loop (turn + 1) spent' outcomes' nextHist

-- | Consecutive identical read-only tool calls with no intervening edit
-- after which the harness fails fast instead of burning the context window.
unproductiveRepeatLimit :: Int
unproductiveRepeatLimit = 5

-- | Default block cap: number of consecutive no-progress turns before the
-- goal loop stops and returns control to the user.
defaultBlockCap :: Int
defaultBlockCap = 3

-- | Goal-directed agent loop.
--
-- Wraps 'agentStep' with a post-turn evaluation step.  After each turn that
-- completes without tool calls (i.e. the agent would otherwise stop), the
-- harness sends the condition and transcript to the evaluator LLM.  The
-- verdict determines whether the loop continues, the goal is achieved, or the
-- goal is impossible.
--
-- Turn that make tool calls count as progress and reset the no-progress
-- counter.  Consecutive completed turns without tool use increment it; when it
-- reaches the block cap the loop stops with a warning and the goal stays
-- active so the user can resume.
--
-- The reported spend covers every turn and every evaluator request.
goalLoop
  :: AgentConfig
  -> [ToolDef]
  -> Text          -- ^ goal condition
  -> Int           -- ^ block cap (max consecutive no-progress turns)
  -> [Message]
  -> AgentProgram (AgentResult, [Message], GoalState, Double)
goalLoop cfg tools condition blockCap initialHistory = do
  logEvent (EvGoalSet condition)
  withPromptHooks rejected (\(result, _, _, _) -> result) initialHistory
    (loop 1 0 [] (initialGoalState condition))
  where
    rejected err =
      (AgentFailed err, initialHistory, (initialGoalState condition) { gsStatus = GoalFailed }, 0)
    -- Clamp to a minimum of 1: a block cap of 0 or less is degenerate because
    -- the block decision is only reached *after* a no-progress turn runs, so
    -- the counter would otherwise exceed the cap.  1 is the smallest value
    -- that lets the invariant 'gsNoProgressCount <= blockCap' hold.
    effectiveCap = max 1 blockCap
    loop turn spent outcomes gs hist = do
      (step, outcomes') <- agentStepWithOutcomes cfg tools turn spent outcomes hist
      case step of
        Right (nextHist, spent') ->
          -- Tool calls were made: progress.  Reset no-progress counter.
          loop (turn + 1) spent' outcomes' gs { gsNoProgressCount = 0 } nextHist

        Left (result, finalHist, spent') -> case result of
          AgentCompleted content ->
            case classifyCompletion content of
              GoalErrUnrecoverable -> do
                let g' = gs { gsStatus = GoalFailed }
                logEvent (EvGoalFailed condition content)
                pure (result, finalHist, g', spent')

              GoalErrTransient ->
                -- Stop the loop but keep the goal active for retry.
                pure (result, finalHist, gs, spent')

              GoalNoError -> do
                eval <- evaluateGoal condition finalHist
                -- The evaluator request is billable too.
                let spentWithEval = spent' + evaluationCostUsd eval
                    verdict = geVerdict eval
                    reason  = geReason eval
                    g1 = gs
                      { gsTurnCount       = gsTurnCount gs + 1
                      , gsLastVerdict     = Just verdict
                      , gsLastReason      = Just reason
                      , gsNoProgressCount = gsNoProgressCount gs + 1
                      }
                logEvent (EvGoalEvaluated verdict reason)
                case verdict of
                  GoalMet -> do
                    let g2 = g1 { gsStatus = GoalAchieved }
                    logEvent (EvGoalAchieved condition)
                    pure (result, finalHist, g2, spentWithEval)

                  GoalImpossible -> do
                    let g2 = g1 { gsStatus = GoalFailed }
                    logEvent (EvGoalFailed condition reason)
                    pure (result, finalHist, g2, spentWithEval)

                  GoalNotYetMet ->
                    if gsNoProgressCount g1 >= effectiveCap
                      then do
                        logEvent (EvGoalBlocked condition)
                        pure (result, finalHist, g1, spentWithEval)
                      else do
                        let guidance = UserMsg
                              ( "Goal not yet met. " <> reason
                              <> " Continue working toward: " <> condition )
                            newHist = finalHist ++ [guidance]
                        loop (turn + 1) spentWithEval outcomes' g1 newHist

          AgentMaxTurnsReached _n ->
            pure (result, finalHist, gs, spent')

          AgentBudgetExceeded _ _ ->
            pure (result, finalHist, gs, spent')

          AgentFailed err ->
            case classifyError err of
              GoalErrUnrecoverable -> do
                let g' = gs { gsStatus = GoalFailed }
                logEvent (EvGoalFailed condition err)
                pure (result, finalHist, g', spent')
              _ ->
                pure (result, finalHist, gs, spent')

-- | Why a run stopped before finishing: a configured limit was reached.
data StopReason
  = StopMaxTurns !Int
  | StopBudget !Double !Double  -- ^ spent, budget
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
      mode = if any ((== ModeAcceptEdits) . fst) denials then ModeAcceptEdits else ModeDefault
  in headlessAskBlockedMessage mode (map snd denials)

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
