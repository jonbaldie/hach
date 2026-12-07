module Hach.ProcessGroup (signalGroup, withForegroundProcess) where

import Hach.Exception (trySync)
import Control.Concurrent.MVar (modifyMVar_, newMVar, readMVar)
import Control.Exception (bracket, mask, onException)
import Control.Monad (when)
import System.IO (Handle)
import System.Posix.Signals (Handler(..), Signal, installHandler, raiseSignal, sigKILL, sigTERM, signalProcessGroup)
import System.Posix.Types (ProcessGroupID)
import System.Process (CreateProcess(..), ProcessHandle, getPid, withCreateProcess)

-- | Send a signal to a whole process group, ignoring a group that has gone.
signalGroup :: Signal -> ProcessGroupID -> IO ()
signalGroup sig pgid = do
  _ <- trySync (signalProcessGroup sig pgid)
  pure ()

-- | Run a foreground command in its own group. The callback can kill the
-- group on a limit; interruption or SIGTERM kills it even outside that path.
withForegroundProcess
  :: CreateProcess
  -> (IO () -> (Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle) -> IO a)
  -> IO a
withForegroundProcess spec action = mask $ \restore -> do
  state <- newMVar (False, Nothing)
  let kill = mapM_ (signalGroup sigKILL)
      onTerm = modifyMVar_ state $ \(_, group) -> do
        kill group
        pure (True, group)
      restoreHandler previous = do
        _ <- installHandler sigTERM previous Nothing
        -- Wait for the handler's group kill before re-raising SIGTERM (#325).
        (signalled, _) <- readMVar state
        when signalled (raiseSignal sigTERM)
  bracket (installHandler sigTERM (Catch onTerm) Nothing) restoreHandler $ \_ ->
    withCreateProcess spec { create_group = True } $ \mIn mOut mErr ph -> do
      -- The process handle can forget the leader's pid while children survive.
      group <- getPid ph
      modifyMVar_ state $ \(signalled, _) -> do
        when signalled (kill group)
        pure (signalled, group)
      restore (action (kill group) (mIn, mOut, mErr, ph)) `onException` kill group
