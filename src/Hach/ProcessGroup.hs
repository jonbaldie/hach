module Hach.ProcessGroup (installForegroundSignalHandler, signalGroup, withForegroundProcess) where

import Hach.Exception (trySync)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, modifyMVarMasked_, newEmptyMVar, newMVar, putMVar, readMVar)
import Control.Exception (bracket, finally, mask, mask_, onException, uninterruptibleMask_)
import Control.Monad (void)
import qualified Data.Map.Strict as Map
import Data.Unique (Unique, newUnique)
import System.IO (Handle)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Signals (Handler(..), Signal, installHandler, raiseSignal, sigKILL, sigTERM, signalProcessGroup)
import System.Posix.Types (ProcessGroupID)
import System.Process (CreateProcess(..), ProcessHandle, cleanupProcess, createProcess, getPid)

-- | Send a signal to a whole process group, ignoring a group that has gone.
signalGroup :: Signal -> ProcessGroupID -> IO ()
signalGroup sig pgid = do
  _ <- trySync (signalProcessGroup sig pgid)
  pure ()

-- Nothing closes the registry to new spawns after SIGTERM.
{-# NOINLINE foreground #-}
foreground :: MVar (Maybe (Map.Map Unique (Maybe ProcessGroupID)))
foreground = unsafePerformIO (newMVar (Just Map.empty))

killGroup :: Maybe ProcessGroupID -> IO ()
killGroup = mapM_ (signalGroup sigKILL)

-- | Install once at CLI startup, not for individual foreground commands.
installForegroundSignalHandler :: IO ()
installForegroundSignalHandler = mask_ $ do
  previous <- newEmptyMVar
  installHandler sigTERM (Catch (readMVar previous >>= onTerm)) Nothing >>= putMVar previous
  where
    onTerm previous = modifyMVarMasked_ foreground $ \case
      Nothing -> pure Nothing
      Just active -> do
        mapM_ killGroup active
        void (installHandler sigTERM previous Nothing)
        raiseSignal sigTERM
        pure Nothing

-- | Run a foreground command in its own group. The callback can kill the
-- group on a limit; interruption or SIGTERM kills it even outside that path.
withForegroundProcess
  :: CreateProcess
  -> (IO () -> (Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle) -> IO a)
  -> IO a
withForegroundProcess spec action = mask $ \restore ->
  bracket acquire release $ \(_, group, pipes) ->
    restore (action (killGroup group) pipes) `onException` killGroup group
  where
    -- Spawn and register under the same lock as SIGTERM. Neither the callback
    -- nor cleanup holds the lock.
    acquire = do
      scope <- newUnique
      modifyMVar foreground $ \case
        Nothing -> ioError (userError "Cannot start a foreground process after SIGTERM")
        Just active -> do
          pipes@(_, _, _, ph) <- createProcess spec { create_group = True }
          -- The handle can forget the leader's pid while children survive.
          group <- getPid ph
          pure (Just (Map.insert scope group active), (scope, group, pipes))
    release (scope, _, pipes) = cleanupProcess pipes `finally`
      uninterruptibleMask_ (modifyMVar_ foreground (pure . fmap (Map.delete scope)))
