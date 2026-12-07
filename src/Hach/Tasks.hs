{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE DeriveGeneric #-}

module Hach.Tasks
  ( Task(..)
  , TaskStore
  , emptyTaskStore
  , createTask
  , createTaskWithId
  , getTask
  , listTasks
  , updateTask
  , formatTaskList
  , BackgroundRegistry
  , newBackgroundRegistry
  , spawnBackgroundProcess
  , getBackgroundOutput
  , stopBackgroundProcess
  , stopAllBackgroundProcesses
  , signalGroup
  ) where

import Hach.Exception (trySync)
import Hach.Types
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM
import Control.Exception (finally)
import Control.Monad (unless)
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.ByteString as BS
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import GHC.Clock (getMonotonicTime)
import GHC.Generics (Generic)
import System.IO (Handle, IOMode(ReadMode), hClose, openFile)
import System.Process
  ( CreateProcess(..)
  , ProcessHandle
  , StdStream(..)
  , createProcess
  , getPid
  , getProcessExitCode
  , shell
  )
import System.Posix.Signals (Signal, nullSignal, sigKILL, sigTERM, signalProcessGroup)
import System.Posix.Types (ProcessGroupID)

-- | Tracked task item for TaskCreate / TaskList, independent of the workspace checklist.
data Task = Task
  { taskId     :: !Text
  , taskTitle  :: !Text
  , taskStatus :: !Text
  } deriving (Show, Eq, Generic)

instance ToJSON Task
instance FromJSON Task

type TaskStore = Map Text Task

emptyTaskStore :: TaskStore
emptyTaskStore = Map.empty

createTaskWithId :: TaskStore -> Text -> Text -> (Task, TaskStore)
createTaskWithId store customId title =
  let newTask = Task customId title "pending"
  in (newTask, Map.insert customId newTask store)

createTask :: TaskStore -> Text -> (Task, TaskStore)
createTask store title =
  let nextId = unusedTaskId store 1
  in createTaskWithId store nextId title

-- | First unused 'task-N' identifier. Size-based allocation collides when
-- a custom id such as @task-2@ already occupies the generated namespace.
unusedTaskId :: TaskStore -> Int -> Text
unusedTaskId store n =
  let cid = "task-" <> T.pack (show n)
  in if Map.member cid store
       then unusedTaskId store (n + 1)
       else cid

getTask :: TaskStore -> Text -> Maybe Task
getTask store tid = Map.lookup tid store

listTasks :: TaskStore -> [Task]
listTasks = Map.elems

updateTask :: TaskStore -> Text -> Text -> TaskStore
updateTask store tid newStatus =
  Map.adjust (\t -> t { taskStatus = newStatus }) tid store

formatTaskList :: [Task] -> Text
formatTaskList [] = "No active tasks."
formatTaskList ts = T.unlines
  [ "- [" <> taskStatus t <> "] #" <> taskId t <> ": " <> taskTitle t
  | t <- ts
  ]

--------------------------------------------------------------------------------
-- Background Process Execution
--------------------------------------------------------------------------------

data OutputTail = OutputTail !Bool !BS.ByteString

appendOutput :: BS.ByteString -> OutputTail -> OutputTail
appendOutput chunk (OutputTail discarded bytes) =
  let combined = bytes <> chunk
      excess = BS.length combined - 24 * 1024
      -- The byte cap can cut through a UTF-8 character.
      tailBytes = BS.dropWhile (\b -> b >= 0x80 && b < 0xc0) (BS.drop excess combined)
  in OutputTail (discarded || excess > 0) tailBytes

data BgProcess = BgProcess
  { bpHandle  :: !ProcessHandle
  , bpGroup   :: !(TVar (Maybe ProcessGroupID))
    -- ^ The group the task's shell leads, captured at spawn: once the shell
    -- is reaped its handle forgets the pid, but its children remain. Cleared
    -- once the group is gone, so a reused id is never signalled.
  , bpOutput  :: !(TVar OutputTail)
  , bpRunning :: !(TVar Bool)
  }

type BackgroundRegistry = TVar (Map TaskId BgProcess)

newBackgroundRegistry :: IO BackgroundRegistry
newBackgroundRegistry = newTVarIO Map.empty

spawnBackgroundProcess :: BackgroundRegistry -> FilePath -> Text -> IO TaskId
spawnBackgroundProcess reg root cmd = do
  -- The task leads its own process group, so reading Hach's terminal would
  -- stop it with SIGTTIN; give it /dev/null instead (closed by createProcess).
  devNull <- openFile "/dev/null" ReadMode
  let procSpec = (shell (T.unpack cmd))
        { cwd = Just root
        , std_in = UseHandle devNull
        , std_out = CreatePipe
        , std_err = CreatePipe
        , create_group = True
        }
  (_, mOut, mErr, pHandle) <- createProcess procSpec
  groupVar <- newTVarIO =<< getPid pHandle
  outVar <- newTVarIO (OutputTail False BS.empty)
  runVar <- newTVarIO True

  case (mOut, mErr) of
    (Just hOut, Just hErr) -> do
      _ <- forkIO (readStream hOut outVar)
      _ <- forkIO (readStream hErr outVar)
      pure ()
    _ -> pure ()

  _ <- forkIO $ do
    awaitExit pHandle
    atomically $ writeTVar runVar False
    forgetGroupWhenGone groupVar

  tId <- atomically $ do
    m <- readTVar reg
    let tid = TaskId ("bg-" <> T.pack (show (Map.size m + 1)))
        bp = BgProcess pHandle groupVar outVar runVar
    writeTVar reg (Map.insert tid bp m)
    pure tid
  pure tId
  where
    readStream :: Handle -> TVar OutputTail -> IO ()
    readStream h var = go BS.empty (TE.streamDecodeUtf8With TE.lenientDecode) `finally` hClose h
      where
        append txt = unless (T.null txt) $
          atomically $ modifyTVar' var (appendOutput (TE.encodeUtf8 txt))
        go pending decode = do
          result <- trySync (BS.hGetSome h 4096)
          case result of
            Right chunk | not (BS.null chunk) -> case decode chunk of
              TE.Some txt rest next -> append txt >> go rest next
            _ -> append (TE.decodeUtf8With TE.lenientDecode pending)

-- | Wait for a process to exit by polling. 'waitForProcess' is a blocking
-- foreign call that stalls every thread under the non-threaded RTS.
awaitExit :: ProcessHandle -> IO ()
awaitExit ph = do
  res <- trySync (getProcessExitCode ph)
  case res of
    Right Nothing -> threadDelay 50000 >> awaitExit ph
    _ -> pure ()

-- | Clear a finished task's group once no process is left in it, so a later
-- stop never signals a group id the system has since reused. The id cannot
-- be reused while any member survives the shell.
forgetGroupWhenGone :: TVar (Maybe ProcessGroupID) -> IO ()
forgetGroupWhenGone groupVar = do
  mGroup <- readTVarIO groupVar
  case mGroup of
    Nothing -> pure ()
    Just pgid -> do
      alive <- groupAlive pgid
      if alive
        then threadDelay 50000 >> forgetGroupWhenGone groupVar
        else atomically $ writeTVar groupVar Nothing

getBackgroundOutput :: BackgroundRegistry -> TaskId -> IO ToolResult
getBackgroundOutput reg tid = do
  mBp <- atomically $ do
    m <- readTVar reg
    pure (Map.lookup tid m)
  case mBp of
    Nothing -> pure (ToolError ("No running background task with ID " <> unTaskId tid))
    Just bp -> do
      OutputTail discarded bytes <- readTVarIO (bpOutput bp)
      let txt = TE.decodeUtf8 bytes
          outputLines = T.lines txt
          lineCount = length outputLines
          -- Monitor's header always takes a line; the notice takes one only on discard.
          showNotice = discarded || lineCount > 999
          excessLines = lineCount - (if showNotice then 998 else 999)
          recent = if excessLines > 0 then T.unlines (drop excessLines outputLines) else txt
          notice = if showNotice then "[Earlier background output discarded]\n" else ""
      pure (ToolSuccess (if T.null txt then "(no output yet)" else notice <> recent))

-- | Stop a background task and everything it started. Succeeds only once its
-- shell is reaped and no process in its group is left; otherwise says what
-- survived.
stopBackgroundProcess :: BackgroundRegistry -> TaskId -> IO (Either Text ())
stopBackgroundProcess reg tid = do
  mBp <- Map.lookup tid <$> readTVarIO reg
  case mBp of
    Nothing -> pure (Left ("No background task with ID " <> unTaskId tid))
    Just bp -> do
      mGroup <- readTVarIO (bpGroup bp)
      gone <- maybe (pure True) (stopGroup (bpHandle bp)) mGroup
      if gone
        then do
          atomically $ do
            writeTVar (bpGroup bp) Nothing
            writeTVar (bpRunning bp) False
          pure (Right ())
        else pure (Left ("Processes in group " <> maybe "?" (T.pack . show) mGroup
                         <> " of task " <> unTaskId tid <> " survived SIGKILL"))

-- | Terminate the group a task's shell leads, then reap the shell. A child
-- the shell forked while the group was being killed can outlive the sweep,
-- so the group is checked again once the shell is gone.
stopGroup :: ProcessHandle -> ProcessGroupID -> IO Bool
stopGroup ph pgid = do
  _ <- terminateProcessGroup pgid
  _ <- within gracePeriod (reaped ph)
  alive <- groupAlive pgid
  if alive then killProcessGroup pgid else pure True

-- | Stop every background task, as Hach does on exit.
stopAllBackgroundProcesses :: BackgroundRegistry -> IO ()
stopAllBackgroundProcesses reg = do
  tids <- Map.keys <$> readTVarIO reg
  mapM_ (stopBackgroundProcess reg) tids

-- | Send a signal to a whole process group, ignoring a group that has gone.
signalGroup :: Signal -> ProcessGroupID -> IO ()
signalGroup sig pgid = do
  _ <- trySync (signalProcessGroup sig pgid)
  pure ()

-- | SIGTERM a process group, then SIGKILL it if it outlives a grace period.
-- True once the group has no members left.
terminateProcessGroup :: ProcessGroupID -> IO Bool
terminateProcessGroup pgid = do
  signalGroup sigTERM pgid
  termed <- within gracePeriod (not <$> groupAlive pgid)
  if termed then pure True else killProcessGroup pgid

-- | SIGKILL a process group until it has no members left, re-sending the
-- signal so that processes forked during the sweep are caught too.
killProcessGroup :: ProcessGroupID -> IO Bool
killProcessGroup pgid =
  within gracePeriod (signalGroup sigKILL pgid >> not <$> groupAlive pgid)

-- | Whether any process remains in a group. The kernel skips zombies here,
-- so a dead but unreaped group leader does not count.
groupAlive :: ProcessGroupID -> IO Bool
groupAlive pgid = either (const False) (const True)
  <$> trySync (signalProcessGroup nullSignal pgid)

-- | Whether the process has exited and been reaped.
reaped :: ProcessHandle -> IO Bool
reaped ph = either (const True) (maybe False (const True))
  <$> trySync (getProcessExitCode ph)

-- | Seconds a task gets to exit after each signal.
gracePeriod :: Double
gracePeriod = 2

-- | Poll a check until it holds or the given number of seconds has passed.
within :: Double -> IO Bool -> IO Bool
within secs holds = getMonotonicTime >>= poll . (+ secs)
  where
    poll deadline = do
      ok <- holds
      now <- getMonotonicTime
      if ok || now >= deadline
        then pure ok
        else threadDelay 50000 >> poll deadline
