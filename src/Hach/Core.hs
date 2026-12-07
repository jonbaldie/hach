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
  , preToolHookFailureWarning
  , unproductiveRepeatLimit

    -- * Goal-Directed Loop
  , goalLoop
  , goalLoopFrom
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
import Hach.Types
import Hach.Tools (resolveTool, resolveToolIdentity, resolvedToolCanonicalName, resolvedToolAuthority)
import Control.Monad (forM, mfilter, when)
import Data.Aeson ((.=))
import qualified Data.Aeson as Aeson
import Data.Aeson.Types (Pair)
import qualified Data.ByteString.Lazy as BSL
import Data.Foldable (traverse_)
import Data.List (dropWhileEnd)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Environment (lookupEnv)
import Text.Read (readMaybe)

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
  | GoalStillAttached (Bool -> next)
  | MonotonicTime (Double -> next)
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

preToolHookFailureWarning :: AgentEvent
preToolHookFailureWarning = EvWarning "pre_tool_use hook failed."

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
    GoalStillAttached k -> interpGoalAttached alg >>= foldAgentProgram alg . k
    MonotonicTime k -> interpMonotonicTime alg >>= foldAgentProgram alg . k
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
  (step, _) <- agentStepWithOutcomes cfg tools turn spent [] hist Nothing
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

data StepObservation
  = NoPrompt
  | DetachedFollowup
  | PromptFailed
  | PromptSucceeded !(Maybe TokenUsage) ![ToolCallOutcome] ![Message]

stepOutcomes :: StepObservation -> [ToolCallOutcome]
stepOutcomes (PromptSucceeded _ outcomes _) = outcomes
stepOutcomes _ = []

-- When collecting goal evidence, keep the raw messages emitted by this step.
-- Fresh tool results override their compacted copies for one model request.
agentStepWithOutcomes
  :: AgentConfig -> [ToolDef] -> Int -> Double -> [ToolCallOutcome] -> [Message]
  -> Maybe [Message]
  -> AgentProgram (StepResult, StepObservation)
agentStepWithOutcomes = agentStepWhen id

-- The automatic follow-up claims ownership immediately before dispatch, after
-- the last event that can block on a TUI checkpoint or notification.
agentStepWhen
  :: (AgentProgram (StepResult, StepObservation) -> AgentProgram (StepResult, StepObservation))
  -> AgentConfig -> [ToolDef] -> Int -> Double -> [ToolCallOutcome] -> [Message]
  -> Maybe [Message]
  -> AgentProgram (StepResult, StepObservation)
agentStepWhen permit cfg tools turn spent outcomes currentHistory freshGoalTools
  | Just limit <- nextTurnLimit cfg turn spent = do
      result <- stopForLimit limit
      pure (Left (result, currentHistory, spent), NoPrompt)
  | otherwise = do
      logEvent (EvTurnStart turn)
      logEvent (EvPromptingLLM (length modelHistory))
      permit $ promptLLM modelHistory tools >>= \case
        Left err -> do
          logEvent (EvError err)
          pure (Left (AgentFailed err, currentHistory, spent), PromptFailed)
        Right resp -> do
          let usage = respUsage resp
          logEvent (EvLLMResponse (respContent resp) (respToolCalls resp) usage)
          let spent' = spent + usageCostUsd usage

          case respToolCalls resp of
            [] -> do
              -- The assistant did not call any tools; return its final message.
              let content = fromMaybe "" (respContent resp)
                  additions = [AssistantMsg (respContent resp) []]
                  result
                    | outcomesBlockedByHeadlessAsks outcomes =
                        AgentFailed (headlessAskBlockedMessageForOutcomes outcomes)
                    | otherwise = AgentCompleted content
              finalHistory <- compactHistory cfg usage (currentHistory ++ additions)
              case result of
                AgentCompleted answer -> logEvent (EvDone answer)
                AgentFailed err -> logEvent (EvError err)
                _ -> pure ()
              pure (Left (result, finalHistory, spent'), observed usage [] additions)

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
                    when (isJust (hrError preHook)) $
                      logEvent preToolHookFailureWarning
                    let isBlocked = case hrDecision preHook of
                          Just (PermDeny _) -> True
                          _                 -> False
                    if isBlocked
                      then do
                        logEvent (EvHookTriggered "PreToolUse" "Blocked tool execution")
                        logEvent (EvPermissionDenied (functionName call) "Blocked by PreToolUse hook")
                        pure (ToolOutcomeMsg ToolOutcomeDenied (callId call) (functionName call) "Execution blocked by PreToolUse hook.", ToolHookBlocked)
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
                                pure (ToolOutcomeMsg ToolOutcomeDenied (callId effectiveCall) (functionName effectiveCall) reason, ToolPermissionDenied denial)
                              Nothing -> do
                                res <- executeTool effectiveCall
                                logEvent (EvToolResult (functionName effectiveCall) res)
                                let output = toolResultToText res
                                postHook <- runHook HookPostToolUse (functionName effectiveCall <> " " <> output)
                                finalOutput <- case hrAdditionalContext postHook of
                                  Nothing -> pure output
                                  Just extra -> do
                                    let combined = output <> "\n[Additional Context]: " <> extra
                                    logEvent (EvPostToolContext combined)
                                    pure combined
                                let msgCtor = case res of
                                      ToolError _ -> ToolOutcomeMsg ToolOutcomeError
                                      ToolSuccess _ -> ToolMsg
                                pure (msgCtor (callId effectiveCall) (functionName effectiveCall) finalOutput, ToolExecuted (resolvedToolAuthority tool))
                          Just (Left err) -> do
                            let res = ToolError err
                            logEvent (EvToolResult (functionName effectiveCall) res)
                            pure (ToolOutcomeMsg ToolOutcomeError (callId effectiveCall) (functionName effectiveCall) (toolResultToText res), ToolInvalid)
                          Nothing -> do
                            let res = ToolError ("Unknown tool function: " <> functionName effectiveCall)
                            logEvent (EvToolResult (functionName effectiveCall) res)
                            pure (ToolOutcomeMsg ToolOutcomeError (callId effectiveCall) (functionName effectiveCall) (toolResultToText res), ToolInvalid)
                  Just (Left err) -> do
                        let res = ToolError err
                        logEvent (EvToolResult (functionName call) res)
                        pure (ToolOutcomeMsg ToolOutcomeError (callId call) (functionName call) (toolResultToText res), ToolInvalid)
                  Nothing -> do
                    let res = ToolError ("Unknown tool function: " <> functionName call)
                    logEvent (EvToolResult (functionName call) res)
                    pure (ToolOutcomeMsg ToolOutcomeError (callId call) (functionName call) (toolResultToText res), ToolInvalid)

              let (toolMsgs, newOutcomes) = unzip toolResults
                  additions = asstMsg : toolMsgs
                  observation = observed usage newOutcomes additions
              updatedHistory <- compactHistory cfg usage (currentHistory ++ additions)
              logEvent (EvTurnComplete turn)
              case unproductiveRepeatedToolCall updatedHistory of
                Just err -> do
                  logEvent (EvError err)
                  pure (Left (AgentFailed err, updatedHistory, spent'), observation)
                Nothing ->
                  pure (Right (updatedHistory, spent'), observation)
  where
    modelHistory = case freshGoalTools of
      Just results@(_:_) -> dropWhileEnd isToolResult currentHistory ++ results
      _ -> currentHistory
    isToolResult ToolMsg{} = True
    isToolResult ToolOutcomeMsg{} = True
    isToolResult _ = False
    observed usage newOutcomes additions =
      PromptSucceeded usage newOutcomes (maybe [] (const additions) freshGoalTools)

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

usageCostUsd :: Maybe TokenUsage -> Double
usageCostUsd usage = fromMaybe 0 (usage >>= tuCost)

nextTurnLimit :: AgentConfig -> Int -> Double -> Maybe StopReason
nextTurnLimit cfg turn spent
  | maybe False (turn >) (cfgMaxTurns cfg) = Just (StopMaxTurns (turn - 1))
  | otherwise = budgetLimit cfg spent

budgetLimit :: AgentConfig -> Double -> Maybe StopReason
budgetLimit cfg spent = do
  budget <- cfgMaxBudgetUsd cfg
  if spent >= budget then Just (StopBudget spent budget) else Nothing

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
  withPromptHooks (\err -> (AgentFailed err, initialHistory, 0)) (\(result, _, _) -> result)
    initialHistory (loop 1 0 [])
  where
    loop turn spent outcomes hist = do
      (step, observation) <- agentStepWithOutcomes cfg tools turn spent outcomes hist Nothing
      case step of
        Left done -> pure done
        Right (nextHist, spent') -> loop (turn + 1) spent' (outcomes ++ stepOutcomes observation) nextHist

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

-- | Run one user submission with an existing goal. Only the no-progress streak
-- and the per-run Hach turn and spend limits start over.
goalLoopFrom
  :: AgentConfig -> [ToolDef] -> GoalState -> Int -> [Message]
  -> AgentProgram (AgentResult, [Message], GoalState, Double)
goalLoopFrom cfg tools initialState blockCap initialHistory
  | gsStatus initialState /= GoalActive = do
      (result, hist, spent) <- agentLoop cfg tools initialHistory
      pure (result, hist, initialState, spent)
  | otherwise = do
      gs <- refresh (initialState { gsNoProgressCount = 0 })
      logEvent (EvGoalUpdated gs)
      withPromptHooks (\err -> (AgentFailed err, initialHistory, gs, 0))
        (\(result, _, _, _) -> result) initialHistory $ \hist ->
          loop 1 0 [] False gs hist (reverse hist <$ compactionLimit cfg) []
  where
    condition = gsCondition initialState
    cap = if blockCap < 0 then defaultBlockCap else blockCap
    refresh gs = Free (MonotonicTime (\now -> Pure (goalStateAt now gs)))
    addTokens usage gs = gs { gsTokens = if tokens > maxBound - added then maxBound else tokens + added }
      where
        tokens = gsTokens gs
        added = maybe 0 (max 0 . tuTotalTokens) usage
    executed ToolExecuted{} = True
    executed _ = False

    done result hist gs spent = do
      when (gsStatus gs /= GoalActive) (logEvent (EvGoalCheckpoint gs hist spent))
      logEvent (EvGoalUpdated gs)
      pure (result, hist, gs, spent)

    loop turn spent outcomes usedTools gs hist evidence fresh = do
      logEvent (EvGoalCheckpoint gs hist spent)
      runStep id turn spent outcomes usedTools gs hist evidence fresh

    runStep permit turn spent outcomes usedTools gs hist evidence fresh = do
      (step, observation) <- agentStepWhen permit cfg tools turn spent outcomes hist (fresh <$ evidence)
      let newOutcomes = stepOutcomes observation
          outcomes' = outcomes ++ newOutcomes
          usedTools' = usedTools || any executed newOutcomes
          progressed = if usedTools' then gs { gsNoProgressCount = 0 } else gs
          (evidence', fresh') = case observation of
            PromptSucceeded usage _ additions ->
              ( (reverse additions ++) <$> evidence
              -- The first addition is the assistant message.
              , if compactionTriggered cfg usage then drop 1 additions else []
              )
            _ -> (evidence, [])
      gs' <- refresh $ case observation of
        PromptSucceeded usage _ _ -> addTokens usage progressed
        _ -> progressed
      case step of
        Right (nextHist, spent') -> do
          logEvent (EvGoalUpdated gs')
          loop (turn + 1) spent' outcomes' usedTools' gs' nextHist evidence' fresh'
        Left (result, completed, spent') | DetachedFollowup <- observation -> do
          logEvent (EvGoalCheckpoint gs' completed spent')
          done result completed gs' spent'
        Left (result@AgentCompleted{}, finalHist, spent') ->
          case budgetLimit cfg spent' of
            Just limit -> stopForLimit limit >>= \stopped -> done stopped finalHist gs' spent'
            Nothing -> judge turn result finalHist spent' outcomes' usedTools' gs' evidence'
        Left (result@(AgentFailed err), finalHist, spent')
          | PromptFailed <- observation, Just kind <- goalUnrecoverableReason err -> do
              logEvent (EvGoalCleared condition)
              logEvent (EvGoalMessage ("Goal cleared after an unrecoverable error (" <> kind
                <> "): \"" <> err <> "\". Run /goal again to continue."))
              done result finalHist (gs' { gsStatus = GoalCleared }) spent'
        Left (result, finalHist, spent') -> done result finalHist gs' spent'

    judge turn result hist spent outcomes usedTools gs evidence = do
      logEvent (EvGoalCheckpoint gs hist spent)
      evaluation <- evaluateGoal condition (maybe hist reverse evidence)
      let usage = case evaluation of
            GoalEvaluation _ _ u -> u
            GoalEvaluatorError _ u -> u
          spent' = spent + usageCostUsd usage
      traverse_ (logEvent . EvGoalEvaluationUsage) usage
      gs' <- refresh (addTokens usage gs)
      case evaluation of
        GoalEvaluatorError err _ -> do
          logEvent (EvGoalMessage ("Goal evaluator error: " <> err
            <> ". The goal stays set; the next turn is evaluated again."))
          paused <- maybe (pure result) stopForLimit (budgetLimit cfg spent')
          done paused hist gs' spent'
        GoalEvaluation verdict reason _ -> do
          let checked = gs'
                { gsTurnCount = gsTurnCount gs' + 1
                , gsLastVerdict = Just verdict
                , gsLastReason = Just reason
                }
          logEvent (EvGoalEvaluated verdict reason)
          case verdict of
            GoalMet -> finish GoalAchieved (EvGoalAchieved condition) "Goal achieved" checked reason spent'
            GoalImpossible -> finish GoalFailed (EvGoalFailed condition reason) "Goal could not be achieved" checked reason spent'
            GoalNotYetMet -> do
              let streak = if usedTools then 0 else gsNoProgressCount checked + 1
                  active = checked { gsNoProgressCount = streak }
              case nextTurnLimit cfg (turn + 1) spent' of
                Just limit -> stopForLimit limit >>= \stopped -> done stopped hist active spent'
                Nothing | cap > 0 && streak >= cap -> do
                  logEvent (EvGoalBlocked condition)
                  logEvent (EvGoalMessage ("Goal paused after " <> tshow cap
                    <> " turns in a row without tool use; it stays set and evaluation resumes after your next prompt."))
                  done result hist (active { gsNoProgressCount = 0 }) spent'
                Nothing -> do
                  let guidance = "Goal not yet met (turn " <> tshow (gsTurnCount active)
                        <> " · " <> goalDurationText (gsElapsedSeconds active)
                        <> " · " <> goalTokensText (gsTokens active) <> " tokens): " <> reason
                        <> "\nGoal: " <> condition
                      message = GoalGuidanceMsg guidance
                      nextHist = hist ++ [message]
                      permit start = do
                        attached <- Free (GoalStillAttached Pure)
                        let detached = pure (Left (result, hist, spent'), DetachedFollowup)
                        if not attached then detached else start >>= \case
                          failed@(_, PromptFailed) -> do
                            stillAttached <- Free (GoalStillAttached Pure)
                            if stillAttached then pure failed else detached
                          completed -> pure completed
                  logEvent (EvGoalCheckpoint active nextHist spent')
                  logEvent (EvGoalUpdated active)
                  logEvent (EvGoalMessage guidance)
                  runStep permit (turn + 1) spent' outcomes False active nextHist ((message :) <$> evidence) []
      where
        finish status event title gs' reason total = do
          logEvent event
          let notice = title <> " (" <> goalSummaryText gs' <> "): " <> condition
                <> if T.null reason then "" else "\nEvaluator: " <> reason
          logEvent (EvGoalMessage notice)
          done result (hist ++ [GoalNoticeMsg notice]) (gs' { gsStatus = status }) total

    tshow = T.pack . show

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
