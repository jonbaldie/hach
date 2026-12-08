{-# LANGUAGE LambdaCase #-}

-- Run in its own process: cabal exec -j2 -- runghc -XLambdaCase -isrc scripts/test-foreground-process.hs
import Control.Concurrent (Chan, newChan, newEmptyMVar, putMVar, readChan, takeMVar, threadDelay, writeChan)
import Control.Concurrent.Async (Async, cancel, withAsync)
import Control.Exception (bracket)
import Control.Monad (unless, void)
import Hach.ProcessGroup (installForegroundSignalHandler, withForegroundProcess)
import System.Exit (ExitCode(..))
import System.Posix.Signals (Handler(Catch), installHandler, raiseSignal, sigKILL, sigTERM)
import System.Process (ProcessHandle, getProcessExitCode, proc)
import System.Timeout (timeout)

withBlockedSleep :: (Async () -> ProcessHandle -> IO a) -> IO a
withBlockedSleep action = do
  ready <- newEmptyMVar
  release <- newEmptyMVar
  let run = withForegroundProcess (proc "sleep" ["15"]) $ \_ (_, _, _, ph) -> do
        putMVar ready ph
        takeMVar release
  withAsync run $ \worker -> do
    ph <- within "foreground process did not start" (takeMVar ready)
    action worker ph <* putMVar release ()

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

checkOverlap :: Chan () -> IO ()
checkOverlap forwarded =
  withBlockedSleep $ \older olderProcess ->
    withBlockedSleep $ \_ newerProcess -> do
      cancel older
      expectKilled "cancelled foreground process" olderProcess
      withBlockedSleep $ \_ latestProcess -> do
        raiseSignal sigTERM
        within "SIGTERM was not forwarded while callbacks were blocked" (readChan forwarded)
        expectKilled "newer foreground process" newerProcess
        expectKilled "latest foreground process" latestProcess

main :: IO ()
main = do
  forwarded <- newChan
  let install handler = installHandler sigTERM handler Nothing
  bracket (install (Catch (writeChan forwarded ()))) (void . install) $ \_ -> do
    installForegroundSignalHandler
    checkOverlap forwarded
    raiseSignal sigTERM
    within "the previous SIGTERM handler was not restored" (readChan forwarded)
  putStrLn "PASS foreground SIGTERM forwarded with two blocked callbacks after cancelling the older scope"
