{-# LANGUAGE LambdaCase #-}

-- Run in its own process: cabal exec -j2 -- runghc -XLambdaCase -isrc scripts/test-foreground-process.hs
import Control.Concurrent (Chan, MVar, newChan, newEmptyMVar, putMVar, readChan, takeMVar, threadDelay, writeChan)
import Control.Concurrent.Async (cancel, wait, withAsync)
import Control.Exception (bracket)
import Control.Monad (unless, void, when)
import Hach.ProcessGroup (withForegroundProcess)
import System.Exit (ExitCode(..))
import System.Posix.Signals (Handler(Catch), installHandler, raiseSignal, sigKILL, sigTERM)
import System.Process (ProcessHandle, getProcessExitCode, proc)
import System.Timeout (timeout)

foregroundSleep :: MVar ProcessHandle -> MVar () -> IO ()
foregroundSleep ready release =
  withForegroundProcess (proc "sleep" ["15"]) $ \_ (_, _, _, ph) -> do
    putMVar ready ph
    takeMVar release

within :: String -> IO a -> IO a
within label action = timeout 3000000 action >>= maybe (fail label) pure

expectKilled :: String -> ProcessHandle -> IO ()
expectKilled label ph = within (label <> " did not exit") $ do
  let awaitExit = getProcessExitCode ph >>= \case
        Nothing -> threadDelay 10000 >> awaitExit
        Just status -> pure status
  status <- awaitExit
  unless (status == ExitFailure (negate (fromIntegral sigKILL))) $
    fail (label <> " exited with " <> show status)

checkOverlap :: Bool -> Chan () -> IO ()
checkOverlap cancelOlder forwarded = do
  olderReady <- newEmptyMVar
  olderRelease <- newEmptyMVar
  newerReady <- newEmptyMVar
  newerRelease <- newEmptyMVar
  withAsync (foregroundSleep olderReady olderRelease) $ \older -> do
    olderProcess <- within "older scope did not start" (takeMVar olderReady)
    withAsync (foregroundSleep newerReady newerRelease) $ \newer -> do
      newerProcess <- within "newer scope did not start" (takeMVar newerReady)
      when cancelOlder (cancel older)
      raiseSignal sigTERM
      expectKilled "newer foreground process" newerProcess
      expectKilled "older foreground process" olderProcess
      unless cancelOlder (putMVar olderRelease () >> wait older)
      putMVar newerRelease ()
      wait newer
      within "SIGTERM was not forwarded to the previous handler" (readChan forwarded)
  raiseSignal sigTERM
  within "the previous SIGTERM handler was not restored" (readChan forwarded)

main :: IO ()
main = do
  forwarded <- newChan
  let install handler = installHandler sigTERM handler Nothing
  bracket (install (Catch (writeChan forwarded ()))) (void . install) $ \_ -> do
    checkOverlap True forwarded
    checkOverlap False forwarded
  putStrLn "PASS foreground SIGTERM with two active scopes and after the older scope was cancelled"
