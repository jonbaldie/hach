module Hach.ProcessGroup (signalGroup, withForegroundProcess) where

import Hach.Exception (trySync)
import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar)
import Control.Exception (bracket, mask, onException, uninterruptibleMask_)
import Control.Monad (void, when)
import qualified Data.Map.Strict as Map
import Data.Unique (Unique, newUnique)
import System.IO (Handle)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Signals (Handler(..), Signal, installHandler, raiseSignal, sigKILL, sigTERM, signalProcessGroup)
import System.Posix.Types (ProcessGroupID)
import System.Process (CreateProcess(..), ProcessHandle, getPid, withCreateProcess)

-- | Send a signal to a whole process group, ignoring a group that has gone.
signalGroup :: Signal -> ProcessGroupID -> IO ()
signalGroup sig pgid = do
  _ <- trySync (signalProcessGroup sig pgid)
  pure ()

-- A scope enters the registry before spawning, so even a signal during
-- startup is remembered until the new group can be killed.
data Foreground = Foreground
  { previousHandler :: !Handler
  , termPending :: !Bool
  , groups :: !(Map.Map Unique (Maybe ProcessGroupID))
  }

{-# NOINLINE foreground #-}
foreground :: MVar (Maybe Foreground)
foreground = unsafePerformIO (newMVar Nothing)

-- Updates must survive worker cancellation. The lock covers only bookkeeping
-- and signal syscalls, never subprocess creation, pipe IO or waiting for exit.
updateForeground :: (Maybe Foreground -> IO (Maybe Foreground)) -> IO ()
updateForeground update = uninterruptibleMask_ (modifyMVar_ foreground update)

killGroup :: Maybe ProcessGroupID -> IO ()
killGroup = mapM_ (signalGroup sigKILL)

onTerm :: IO ()
onTerm = updateForeground $ \case
  -- A callback already queued by the RTS can run after the last scope left.
  Nothing -> raiseSignal sigTERM >> pure Nothing
  Just active -> do
    mapM_ killGroup (groups active)
    pure (Just active { termPending = True })

enterForeground :: IO Unique
enterForeground = do
  scope <- newUnique
  updateForeground $ \case
    Nothing -> do
      previous <- installHandler sigTERM (Catch onTerm) Nothing
      pure (Just (Foreground previous False (Map.singleton scope Nothing)))
    Just active -> pure (Just active { groups = Map.insert scope Nothing (groups active) })
  pure scope

leaveForeground :: Unique -> IO ()
leaveForeground scope = updateForeground $ \case
  Nothing -> pure Nothing
  Just active -> do
    let remaining = Map.delete scope (groups active)
    if Map.null remaining
      then do
        void (installHandler sigTERM (previousHandler active) Nothing)
        when (termPending active) (raiseSignal sigTERM)
        pure Nothing
      else pure (Just active { groups = remaining })

publishGroup :: Unique -> Maybe ProcessGroupID -> IO ()
publishGroup scope group = updateForeground $ traverse $ \active -> do
  when (termPending active) (killGroup group)
  pure active { groups = Map.insert scope group (groups active) }

-- | Run a foreground command in its own group. The callback can kill the
-- group on a limit; interruption or SIGTERM kills it even outside that path.
withForegroundProcess
  :: CreateProcess
  -> (IO () -> (Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle) -> IO a)
  -> IO a
withForegroundProcess spec action = mask $ \restore ->
  bracket enterForeground leaveForeground $ \scope ->
    withCreateProcess spec { create_group = True } $ \mIn mOut mErr ph -> do
      -- The process handle can forget the leader's pid while children survive.
      group <- getPid ph
      publishGroup scope group
      restore (action (killGroup group) (mIn, mOut, mErr, ph)) `onException` killGroup group
