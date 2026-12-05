module Hach.ExecutableFixture
  ( HachRun(..), HachResult(..), hachRun, runHach, hachExecutable
  , expectedHachExecutable, resolveHachExecutable
  ) where

import qualified Data.Text as T
import Hach.InferenceFixture (sandboxEnvironment)
import System.Directory (canonicalizePath, doesFileExist)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..))
import System.FilePath (joinPath, splitPath, takeExtension)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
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

-- | The path of the @hach@ executable built for the current test run.
--
-- The test binary and @exe:hach@ are built by the same Cabal invocation, so
-- they live in the same package directory:
--
-- > <builddir>/build/<plat>/ghc-<ver>/hach-<ver>/t/hach-test/build/hach-test/hach-test
-- > <builddir>/build/<plat>/ghc-<ver>/hach-<ver>/x/hach/build/hach/hach
--
-- Cabal inserts a build-profile segment between the component directory and
-- @build/@ for non-default optimization levels, mirrored by both components:
-- @opt/@ for @--enable-optimization=2@ and @noopt/@ for
-- @--enable-optimization=0@ (e.g. @.../t/hach-test/opt/build/hach-test/hach-test@
-- pairs with @.../x/hach/opt/build/hach/hach@, issue #404).
--
-- Deriving the executable from the running test binary therefore honours a
-- custom @--builddir@ and the matching build profile automatically, unlike
-- a plain @cabal list-bin exe:hach@, which always queries the default build
-- directory and default profile and can silently select a stale binary
-- there (issues #397, #404).
hachExecutable :: IO FilePath
hachExecutable = getExecutablePath >>= resolveHachExecutable

-- | The sibling @exe:hach@ path expected next to a test binary, when the
-- test binary sits in a Cabal test layout. Pure, so it can be unit tested
-- without a build.
--
-- 'splitPath' components end with the platform separator (@/@ on POSIX,
-- @\\@ on Windows), so layout components are matched after stripping any
-- trailing separator. That makes a native Windows path from
-- 'getExecutablePath' match the same layout as its forward-slash form,
-- instead of falling back to the default-profile @cabal list-bin@. The
-- sibling is built with 'joinPath' from the original prefix components,
-- so prefix components are preserved verbatim (e.g. a POSIX directory
-- name containing a literal backslash is not rewritten).
expectedHachExecutable :: FilePath -> Maybe FilePath
expectedHachExecutable testExe =
  let parts = splitPath testExe
      cleanPart part = reverse (dropWhile (\c -> c == '/' || c == '\\') (reverse part))
      cleanParts = map cleanPart parts
      exeName = if takeExtension testExe == ".exe" then "hach.exe" else "hach"
  in case splitAt (length cleanParts - 6) cleanParts of
       (_cleanPrefix, [_packageDir, "t", "hach-test", "build", "hach-test", _testFile]) ->
         Just (joinPath (take (length parts - 5) parts ++ ["x", "hach", "build", "hach", exeName]))
       _ -> case splitAt (length cleanParts - 7) cleanParts of
              (_cleanPrefix, [_packageDir, "t", "hach-test", profileDir, "build", "hach-test", _testFile])
                | profileDir `elem` ["opt", "noopt"] ->
                  Just (joinPath (take (length parts - 6) parts ++ ["x", "hach", profileDir, "build", "hach", exeName]))
              _ -> Nothing

-- | Resolve the executable for the test binary at the given path.
--
-- In a Cabal test layout the sibling executable is authoritative: if it is
-- absent the run fails naming the expected path, instead of silently falling
-- back to a binary from a different build directory. Outside a Cabal layout
-- (e.g. a test binary copied elsewhere) the documented default lookup,
-- @cabal list-bin exe:hach@, is used.
resolveHachExecutable :: FilePath -> IO FilePath
resolveHachExecutable testExe = do
  canonicalTestExe <- canonicalizePath testExe
  case expectedHachExecutable canonicalTestExe of
    Just expected -> do
      exists <- doesFileExist expected
      if exists
        then pure expected
        else fail
          ( "hachExecutable: expected the hach executable built for this test run at "
            <> expected
            <> ", but it does not exist. Build it with the same Cabal build directory and build flags as the test run, e.g. cabal build exe:hach --builddir=<dir> (with the test run's --enable-optimization flag: =2 for an opt/ profile, =0 for noopt/) together with cabal test ... --builddir=<dir> using the same flags."
          )
    Nothing -> resolveViaListBin
  where
    resolveViaListBin = do
      (code, out, err) <- readCreateProcessWithExitCode (proc "cabal" ["list-bin", "exe:hach"]) ""
      case code of
        ExitSuccess -> do
          let path = T.unpack (T.strip (T.pack out))
          exists <- doesFileExist path
          if exists
            then pure path
            else fail
              ( "hachExecutable: cabal list-bin exe:hach returned "
                <> path
                <> ", but that file does not exist. Build exe:hach first, e.g. cabal build exe:hach."
              )
        ExitFailure status ->
          fail
            ( "hachExecutable: failed to locate exe:hach via cabal list-bin exe:hach (exit "
              <> show status
              <> "): "
              <> T.unpack (T.strip (T.pack err))
            )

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
