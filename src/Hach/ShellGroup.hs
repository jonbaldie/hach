-- | Foreground workspace shells.
--
-- 'run_command', '--exec', command hooks, and skill @!@ lines all start a
-- shell that can background children. Killing only that shell leaves the
-- children running (#220, #325, #406). Every foreground shell goes through
-- this module: its own process group, a timeout, and a SIGTERM handler that
-- kills the group before Hach itself exits.
module Hach.ShellGroup
  ( runWorkspaceShell
  , runWorkspaceCommand
  ) where

import Control.Concurrent.Async (wait, withAsync)
import Control.Concurrent.STM (atomically, newTVarIO, readTVarIO, writeTVar)
import Control.Exception (IOException, finally, onException, try)
import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Hach.Exception (trySync)
import System.Exit (ExitCode)
import System.IO (hClose)
import System.Posix.Signals
  ( Handler(..)
  , installHandler
  , raiseSignal
  , sigKILL
  , sigTERM
  , signalProcessGroup
  )
import System.Posix.Types (ProcessGroupID)
import System.Process
  ( CreateProcess(..)
  , StdStream(CreatePipe)
  , cleanupProcess
  , createProcess
  , getPid
  , shell
  , waitForProcess
  )
import System.Timeout (timeout)

-- | Run a command with the given launcher in its own process group.
--
-- 'Nothing' uses the 60-second default. The last argument is stdin, written
-- as UTF-8 and then closed. A timeout or launch failure is 'Left'.
runWorkspaceShell
  :: (String -> CreateProcess)
  -> FilePath
  -> Text
  -> Maybe Int
  -> Text
  -> IO (Either Text (ExitCode, Text, Text))
runWorkspaceShell launch root cmd mTimeout stdinText = do
  let secs = maybe 60 (max 1) mTimeout
      sh = (launch (T.unpack cmd))
        { cwd = Just root
        , std_in = CreatePipe
        , std_out = CreatePipe
        , std_err = CreatePipe
        , create_group = True
        }
  res <- trySync (runGroupWithTimeout (secs * 1000000) stdinText sh)
  case res of
    Left ex -> pure $ Left ("Process execution failed: " <> T.pack (show ex))
    Right Nothing ->
      pure $ Left ("Command timed out after " <> T.pack (show secs) <> " seconds: " <> cmd)
    Right (Just triple) -> pure $ Right triple

-- | 'runWorkspaceShell' using 'shell', so callers do not name it themselves.
runWorkspaceCommand
  :: FilePath
  -> Text
  -> Maybe Int
  -> Text
  -> IO (Either Text (ExitCode, Text, Text))
runWorkspaceCommand = runWorkspaceShell shell

-- | Run a command in its own process group, killing the group on timeout,
-- on interrupt, and on SIGTERM.
--
-- SIGINT raises 'UserInterrupt', so 'onException' below already cleans up
-- for it, but the default SIGTERM disposition kills Hach without a
-- catchable exception, which would leave the group running (#325).
-- Install a SIGTERM handler for the duration of the command: it records
-- the signal before killing the group, so the waiting thread cannot reap
-- the killed command and return before the signal is visible. Once the
-- command has been reaped and the previous handler restored, re-raise
-- SIGTERM so Hach still dies by the signal (143 for callers) after
-- cleaning up. If the previous disposition ignores SIGTERM, 'raiseSignal'
-- returns and the result is returned as usual.
runGroupWithTimeout :: Int -> Text -> CreateProcess -> IO (Maybe (ExitCode, Text, Text))
runGroupWithTimeout micros stdinText cp = do
  signalled <- newTVarIO False
  groupVar <- newTVarIO (Nothing :: Maybe ProcessGroupID)
  prevHandler <- installHandler sigTERM (Catch (onSigTerm signalled groupVar)) Nothing
  result <- runGroup signalled groupVar `finally` restoreHandler prevHandler
  signalledAfter <- readTVarIO signalled
  when signalledAfter $ raiseSignal sigTERM
  pure result
  where
    restoreHandler prevHandler = installHandler sigTERM prevHandler Nothing >> pure ()
    onSigTerm signalled groupVar = do
      atomically $ writeTVar signalled True
      mGroup <- readTVarIO groupVar
      mapM_ killGroup mGroup
    runGroup signalled groupVar = do
      procs@(mIn, mOut, mErr, ph) <- createProcess cp
      -- Capture the pid now: once the shell is reaped 'getPid' returns Nothing,
      -- but its backgrounded children still live in the group it led.
      mPid <- getPid ph
      atomically $ writeTVar groupVar mPid
      -- SIGTERM may have arrived before the group was known; kill it now.
      wasSignalled <- readTVarIO signalled
      when wasSignalled $ mapM_ killGroup mPid
      let killNow = do
            mapM_ killGroup mPid
            cleanupProcess procs
          collect = case (mIn, mOut, mErr) of
            (Just hIn, Just hOut, Just hErr) ->
              withAsync (feedStdin hIn) $ \inA ->
                withAsync (readLenient hOut) $ \outA ->
                  withAsync (readLenient hErr) $ \errA -> do
                    -- Drain the pipes before waiting: 'waitForProcess' is a blocking
                    -- foreign call the timeout cannot always interrupt.
                    out <- wait outA
                    err <- wait errA
                    code <- waitForProcess ph
                    wait inA
                    pure (code, out, err)
            _ -> ioError (userError "runWorkspaceShell: process pipes were not created")
      result <- timeout micros collect `onException` killNow
      case result of
        Nothing -> killNow
        Just _ -> cleanupProcess procs
      pure result

    -- Read raw bytes and decode leniently: commands may emit output that
    -- is not valid UTF-8, which must not abort the whole call.
    readLenient h = TE.decodeUtf8With TE.lenientDecode <$> BS.hGetContents h

    -- The command may exit without reading stdin. On Linux, flushing that
    -- buffer in hClose then raises EPIPE, which must not replace the exit code.
    feedStdin hIn = do
      unless (T.null stdinText) $
        ignorePipe (BS.hPut hIn (TE.encodeUtf8 stdinText))
      ignorePipe (hClose hIn)

    ignorePipe action = do
      result <- try action
      case result of
        Left (_ :: IOException) -> pure ()
        Right () -> pure ()

    killGroup pgid = do
      _ <- try (signalProcessGroup sigKILL pgid) :: IO (Either IOException ())
      pure ()
