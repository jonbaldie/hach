{-# LANGUAGE OverloadedStrings #-}

module Hach.Interpreter.Pure
  ( MockEnv(..)
  , emptyMockEnv
  , runPure
  , pureAlgebra
  , pureStep
  ) where

import Hach.Core
import Hach.Tools
import Hach.Types
import Data.Bifunctor (first)
import Data.List (find)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (takeDirectory)

-- | State environment for pure simulation and testing of the agent.
data MockEnv = MockEnv
  { mockLLMSteps          :: ![[Message] -> [ToolDef] -> Either Text AssistantResponse]
  , mockFiles             :: !(Map FilePath Text)
  , mockCommandOutputs    :: !(Map Text (Int, Text, Text)) -- ^ (exitCode, stdout, stderr)
  , mockEvents            :: ![AgentEvent]
  , mockGoalEvaluations   :: ![Text -> [Message] -> GoalEvaluation]
  , mockGoalEvaluationUsages :: ![Maybe TokenUsage]
  , mockCriticResults     :: ![Maybe Text -> [Message] -> CriticResult]
  , mockPermissions       :: !(Text -> Text -> Bool)
  , mockHooks             :: !(HookEvent -> Text -> HookResult)
  , mockHookCalls         :: ![(HookEvent, Text)]  -- ^ Hook dispatches, oldest first
  , mockSavedSessions     :: !(Map SessionId SessionInfo)
  , mockRunningAgents     :: ![AgentInfo]
  , mockMcpTools          :: ![ToolDef]
  , mockMcpResults        :: !(Map (Text, Text) ToolResult)
  , mockTasks             :: !(Map TaskId TaskInfo)
  , mockNotifications     :: ![(Text, Text)]
  , mockGitStatus         :: !GitStatusInfo
  , mockWorktrees         :: ![FilePath]
  , mockCurrentWorktree   :: !(Maybe FilePath)
  }

-- | An initial empty mock environment.
emptyMockEnv :: MockEnv
emptyMockEnv = MockEnv
  { mockLLMSteps        = []
  , mockFiles           = Map.empty
  , mockCommandOutputs  = Map.empty
  , mockEvents          = []
  , mockGoalEvaluations = []
  , mockGoalEvaluationUsages = []
  , mockCriticResults   = []
  , mockPermissions     = \_ _ -> True
  , mockHooks           = \_ _ -> HookResult Nothing Nothing Nothing Nothing
  , mockHookCalls       = []
  , mockSavedSessions   = Map.empty
  , mockRunningAgents   = []
  , mockMcpTools        = []
  , mockMcpResults      = Map.empty
  , mockTasks           = Map.empty
  , mockNotifications   = []
  , mockGitStatus       = GitStatusInfo "main" True [] []
  , mockWorktrees       = []
  , mockCurrentWorktree = Nothing
  }

-- | Helper to lift a successful pure assistant response function into 'Either Text AssistantResponse'.
pureStep :: ([Message] -> [ToolDef] -> AssistantResponse) -> ([Message] -> [ToolDef] -> Either Text AssistantResponse)
pureStep f msgs tools = Right (f msgs tools)

-- Simple state monad for pure interpretation
newtype PureM a = PureM { runPureM :: MockEnv -> (a, MockEnv) }

instance Functor PureM where
  fmap f (PureM m) = PureM $ \s -> let (a, s') = m s in (f a, s')

instance Applicative PureM where
  pure a = PureM $ \s -> (a, s)
  PureM mf <*> PureM mx = PureM $ \s ->
    let (f, s1) = mf s
        (x, s2) = mx s1
    in (f x, s2)

instance Monad PureM where
  PureM m >>= f = PureM $ \s ->
    let (a, s1) = m s
    in runPureM (f a) s1

getEnv :: PureM MockEnv
getEnv = PureM $ \s -> (s, s)

putEnv :: MockEnv -> PureM ()
putEnv s = PureM $ \_ -> ((), s)

modifyEnv :: (MockEnv -> MockEnv) -> PureM ()
modifyEnv f = PureM $ \s -> ((), f s)

-- | Pure algebra interpreting agent operations against 'MockEnv'.
pureAlgebra :: AgentAlgebra PureM
pureAlgebra = AgentAlgebra
  { interpPrompt           = purePrompt
  , interpTool             = pureTool
  , interpLog              = pureLog
  , interpMonotonicTime    = pure 0
  , interpGoalAttached     = pure True
  , interpEvaluate         = pureEvaluateGoal
  , interpConsultCritic    = pureConsultCritic
  , interpCheckPermission  = purePermission
  , interpRunHook          = pureHook
  , interpSaveSession      = pureSaveSession
  , interpLoadSession      = pureLoadSession
  , interpSpawnAgent       = pureSpawnAgent
  , interpSendMessage      = pureSendMessage
  , interpListAgents       = pureListAgents
  , interpCallMcpTool      = pureCallMcpTool
  , interpListMcpTools     = pureListMcpTools
  , interpRunBackground    = pureRunBackground
  , interpGetTaskOutput    = pureGetTaskOutput
  , interpStopTask         = pureStopTask
  , interpSendNotification = pureSendNotification
  , interpGitStatus        = pureGitStatus
  , interpCreateWorktree   = pureCreateWorktree
  , interpEnterWorktree    = pureEnterWorktree
  , interpExitWorktree     = pureExitWorktree
  , interpLoadMemory       = pureReadMockFile
  , interpResolveImport    = pureReadMockFile
  }

purePrompt :: [Message] -> [ToolDef] -> PureM (Either (Text, Maybe TokenUsage) AssistantResponse)
purePrompt msgs tools = do
  env <- getEnv
  case mockLLMSteps env of
    (stepFn : rest) -> do
      putEnv env { mockLLMSteps = rest }
      pure (first (, Nothing) (stepFn msgs tools))
    [] ->
      pure (Right (AssistantResponse (Just "Mock finished.") [] Nothing))

pureToolHandlers :: [([Text], ToolCall -> PureM ToolResult)]
pureToolHandlers =
  [ (["read_file", "ReadFile"], pureReadFileTool)
  , (["write_file", "WriteFile"], pureWriteFileTool)
  , (["run_command", "Bash", "bash"], pureBashTool)
  , (["list_dir", "ListDir"], pureListDirTool)
  , (["replace_file_content", "Edit", "edit"], pureEditTool)
  , (["find_files", "Glob", "glob"], pureGlobTool)
  , (["grep_search", "Grep", "grep"], pureGrepTool)
  ]

pureTool :: ToolCall -> PureM ToolResult
pureTool call =
  case find (elem (functionName call) . fst) pureToolHandlers of
    Just (_, handler) -> handler call
    Nothing -> pure (ToolError ("Unknown mock tool: " <> functionName call))

withParsedArgs
  :: (ToolCall -> Either String a)
  -> (a -> PureM ToolResult)
  -> ToolCall
  -> PureM ToolResult
withParsedArgs parse run call = case parse call of
  Left err -> pure (ToolError ("Parse error: " <> T.pack err))
  Right args -> run args

pureReadFileTool :: ToolCall -> PureM ToolResult
pureReadFileTool = withParsedArgs parseReadFileArgs $ \(ReadFileArgs path) -> do
  env <- getEnv
  pure $ case Map.lookup path (mockFiles env) of
    Just content -> ToolSuccess content
    Nothing -> ToolError ("File not found: " <> T.pack path)

pureWriteFileTool :: ToolCall -> PureM ToolResult
pureWriteFileTool = withParsedArgs parseWriteFileArgs $ \(WriteFileArgs path content) -> do
  modifyEnv $ \env -> env { mockFiles = Map.insert path content (mockFiles env) }
  pure (ToolSuccess ("Wrote " <> T.pack (show (T.length content)) <> " characters to " <> T.pack path))

pureBashTool :: ToolCall -> PureM ToolResult
pureBashTool = withParsedArgs parseBashArgs $ \(BashArgs cmd _) -> do
  env <- getEnv
  let (code, out, errOut) = fromMaybe (0, "", "") (Map.lookup cmd (mockCommandOutputs env))
      display t = if T.null t then "(empty)" else t
      summary = T.unlines
        [ "Exit Code: " <> T.pack (show code)
        , "STDOUT:\n" <> display out
        , "STDERR:\n" <> display errOut
        ]
  pure (ToolSuccess summary)

pureListDirTool :: ToolCall -> PureM ToolResult
pureListDirTool = withParsedArgs parseListDirArgs $ \(ListDirArgs path) -> do
  env <- getEnv
  let prefix = if path == "." || path == "./" then "" else path
      matching = filter (\k -> null prefix || takeDirectory k == prefix) (Map.keys (mockFiles env))
  pure (ToolSuccess (T.unlines (map T.pack matching)))

pureEditTool :: ToolCall -> PureM ToolResult
pureEditTool = withParsedArgs parseEditArgs $ \(EditArgs path oldContent newContent) -> do
  env <- getEnv
  case Map.lookup path (mockFiles env) of
    Nothing -> pure (ToolError ("File not found: " <> T.pack path))
    Just currentText -> case applyMockEdit path oldContent newContent currentText of
      Left err -> pure (ToolError err)
      Right updated -> do
        modifyEnv $ \e -> e { mockFiles = Map.insert path updated (mockFiles e) }
        pure (ToolSuccess ("Successfully replaced content in " <> T.pack path <> "."))

applyMockEdit :: FilePath -> Text -> Text -> Text -> Either Text Text
applyMockEdit path oldContent newContent currentText
  | T.null oldContent = Left "The 'old_content' parameter cannot be empty."
  | count == 0 = Left ("Target content not found in '" <> T.pack path <> "'.")
  | count > 1 = Left
      ("Target content found " <> T.pack (show count) <> " times in '" <> T.pack path <> "'; replacement requires a unique match.")
  | otherwise = Right (T.replace oldContent newContent currentText)
  where
    count = countOccurrencesUpToTwo oldContent currentText

pureGlobTool :: ToolCall -> PureM ToolResult
pureGlobTool = withParsedArgs parseGlobArgs $ \(GlobArgs pat _) -> do
  env <- getEnv
  let keys = Map.keys (mockFiles env)
      matches k = pat `T.isInfixOf` T.pack k || ("*" `T.isInfixOf` pat && not (null keys))
  pure (ToolSuccess (T.unlines (map T.pack (filter matches keys))))

pureGrepTool :: ToolCall -> PureM ToolResult
pureGrepTool = withParsedArgs parseGrepArgs $ \(GrepArgs query _ caseSens) -> do
  env <- getEnv
  let matches = concatMap (searchInFile query caseSens) (Map.toList (mockFiles env))
  pure (ToolSuccess (T.unlines matches))

pureLog :: AgentEvent -> PureM ()
pureLog ev = modifyEnv $ \env -> env { mockEvents = mockEvents env ++ [ev] }

pureEvaluateGoal :: Text -> [Message] -> PureM GoalEvaluation
pureEvaluateGoal cond msgs = do
  env <- getEnv
  let (mUsage, restUsages) = popOr Nothing (mockGoalEvaluationUsages env)
      (evalRes, restEvals) = case mockGoalEvaluations env of
        (evalFn : rest) -> (evalFn cond msgs, rest)
        [] -> (GoalEvaluation GoalNotYetMet "No evaluator steps left; defaulting to not yet met." Nothing, [])
  putEnv env
    { mockGoalEvaluationUsages = restUsages
    , mockGoalEvaluations = restEvals
    }
  pure (attachEvaluationUsage mUsage evalRes)

popOr :: a -> [a] -> (a, [a])
popOr fallback [] = (fallback, [])
popOr _ (x : xs) = (x, xs)

attachEvaluationUsage :: Maybe TokenUsage -> GoalEvaluation -> GoalEvaluation
attachEvaluationUsage Nothing evalRes = evalRes
attachEvaluationUsage mUsage (GoalEvaluatorError err _) = GoalEvaluatorError err mUsage
attachEvaluationUsage mUsage (GoalEvaluation verdict reason _) = GoalEvaluation verdict reason mUsage

pureConsultCritic :: Maybe Text -> [Message] -> PureM CriticResult
pureConsultCritic mFocus msgs = do
  env <- getEnv
  case mockCriticResults env of
    (criticFn : rest) -> do
      putEnv env { mockCriticResults = rest }
      pure (criticFn mFocus msgs)
    [] ->
      pure (CriticUnavailable "No mock critic results configured.")

purePermission :: Text -> Text -> PureM (Maybe PermissionDenial)
purePermission tool args = do
  env <- getEnv
  pure $ if mockPermissions env tool args
    then Nothing
    else Just (PolicyDenied "Permission denied by policy")

pureHook :: HookEvent -> Text -> PureM HookResult
pureHook ev payload = do
  modifyEnv $ \e -> e { mockHookCalls = mockHookCalls e ++ [(ev, payload)] }
  env <- getEnv
  pure (mockHooks env ev payload)

pureSaveSession :: SessionInfo -> PureM Text
pureSaveSession sinfo = do
  modifyEnv $ \e -> e { mockSavedSessions = Map.insert (siId sinfo) sinfo (mockSavedSessions e) }
  pure (siId sinfo)

pureLoadSession :: SessionId -> PureM (Maybe SessionInfo)
pureLoadSession sid = Map.lookup sid . mockSavedSessions <$> getEnv

pureSpawnAgent :: Text -> Text -> PureM AgentId
pureSpawnAgent role desc = do
  let aid = AgentId ("agent_" <> role)
  modifyEnv $ \e -> e { mockRunningAgents = mockRunningAgents e ++ [AgentInfo aid role desc "idle"] }
  pure aid

pureSendMessage :: AgentId -> Text -> PureM Text
pureSendMessage aid msg = pure ("Delivered to " <> unAgentId aid <> ": " <> msg)

pureListAgents :: PureM [AgentInfo]
pureListAgents = mockRunningAgents <$> getEnv

pureCallMcpTool :: Text -> Text -> Text -> PureM ToolResult
pureCallMcpTool srv tool _args =
  fromMaybe (ToolSuccess "mcp ok") . Map.lookup (srv, tool) . mockMcpResults <$> getEnv

pureListMcpTools :: PureM [ToolDef]
pureListMcpTools = mockMcpTools <$> getEnv

pureRunBackground :: Text -> PureM TaskId
pureRunBackground cmd = do
  let tid = TaskId "task_bg"
  modifyEnv $ \e -> e { mockTasks = Map.insert tid (TaskInfo tid cmd "running" "") (mockTasks e) }
  pure tid

pureGetTaskOutput :: TaskId -> PureM TaskInfo
pureGetTaskOutput tid =
  fromMaybe (TaskInfo tid "" "pending" "") . Map.lookup tid . mockTasks <$> getEnv

pureStopTask :: TaskId -> PureM Bool
pureStopTask tid = do
  modifyEnv $ \e -> e { mockTasks = Map.adjust (\t -> t { tiStatus = "stopped" }) tid (mockTasks e) }
  pure True

pureSendNotification :: Text -> Text -> PureM ()
pureSendNotification title body =
  modifyEnv $ \e -> e { mockNotifications = mockNotifications e ++ [(title, body)] }

pureGitStatus :: PureM GitStatusInfo
pureGitStatus = mockGitStatus <$> getEnv

pureCreateWorktree :: Text -> PureM FilePath
pureCreateWorktree name = do
  let p = ".agents/worktrees/" <> T.unpack name
  modifyEnv $ \e -> e { mockWorktrees = mockWorktrees e ++ [p] }
  pure p

pureEnterWorktree :: FilePath -> PureM ()
pureEnterWorktree path = modifyEnv $ \e -> e { mockCurrentWorktree = Just path }

pureExitWorktree :: PureM ()
pureExitWorktree = modifyEnv $ \e -> e { mockCurrentWorktree = Nothing }

pureReadMockFile :: FilePath -> PureM Text
pureReadMockFile path = fromMaybe "" . Map.lookup path . mockFiles <$> getEnv

searchInFile :: Text -> Bool -> (FilePath, Text) -> [Text]
searchInFile q cs (fp, content) =
  let ls = zip [1 :: Int ..] (T.lines content)
      check (_, line) =
        if cs then q `T.isInfixOf` line else T.toLower q `T.isInfixOf` T.toLower line
  in [ T.pack fp <> ":" <> T.pack (show lineNum) <> ": " <> line | (lineNum, line) <- filter check ls ]

-- | Run an 'AgentProgram' purely with a 'MockEnv'.
runPure :: MockEnv -> AgentProgram a -> (a, MockEnv)
runPure initialEnv prog = runPureM (foldAgentProgram pureAlgebra prog) initialEnv
