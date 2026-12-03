module Hach.ExecutableFixture
  ( HachRun(..), HachResult(..), hachRun, runHach, hachExecutable
  ) where

import qualified Data.Text as T
import Hach.InferenceFixture (sandboxEnvironment)
import System.Exit (ExitCode)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode, readProcess)
import System.Timeout (timeout)

data HachRun = HachRun
  { hrArgs      :: ![String]
  , hrEnv       :: ![(String, String)]
  , hrStdin     :: !String
  , hrWorkspace :: !FilePath
  }

data HachResult = HachResult
  { hrExit   :: !ExitCode
  , hrStdout :: !String
  , hrStderr :: !String
  } deriving (Show)

hachRun :: FilePath -> [String] -> HachRun
hachRun workspace args = HachRun args [] "" workspace

hachExecutable :: IO FilePath
hachExecutable = do
  output <- readProcess "cabal" ["list-bin", "exe:hach"] ""
  pure (T.unpack (T.strip (T.pack output)))

runHach :: HachRun -> IO HachResult
runHach run = do
  executable <- hachExecutable
  environment <- sandboxEnvironment (hrWorkspace run) (hrEnv run)
  let command = (proc executable (hrArgs run))
        { cwd = Just (hrWorkspace run), env = Just environment }
  res <- timeout 90000000 (readCreateProcessWithExitCode command (hrStdin run))
  case res of
    Just (code, out, err) -> pure (HachResult code out err)
    Nothing -> fail ("hach did not finish within 90s: " <> unwords (hrArgs run))
