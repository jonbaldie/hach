module Hach.ExecutableFixtureSpec (spec) where

import Control.Exception (SomeException, finally, try)
import Hach.ExecutableFixture (expectedHachExecutable, resolveHachExecutable)
import System.Directory
  ( canonicalizePath
  , createDirectory
  , createDirectoryIfMissing
  , getTemporaryDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.FilePath (joinPath, takeDirectory, (</>))
import System.Info (os)
import System.IO (hClose, openTempFile)
import Test.Hspec

spec :: Spec
spec = describe "Hach.ExecutableFixture" $ do
  describe "expectedHachExecutable" $ do
    it "maps a cabal test binary in a custom build directory to the sibling exe" $
      expectedHachExecutable
        "/repo/dist-custom/build/aarch64-osx/ghc-9.12.1/hach-0.1.29.0/t/hach-test/build/hach-test/hach-test"
        `shouldBe`
        Just "/repo/dist-custom/build/aarch64-osx/ghc-9.12.1/hach-0.1.29.0/x/hach/build/hach/hach"

    it "maps an optimized (--enable-optimization=2) test binary to the sibling opt exe" $
      expectedHachExecutable
        "/repo/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.29.0/t/hach-test/opt/build/hach-test/hach-test"
        `shouldBe`
        Just "/repo/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.29.0/x/hach/opt/build/hach/hach"

    it "maps an unoptimized (--enable-optimization=0) test binary to the sibling noopt exe" $
      expectedHachExecutable
        "/repo/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.29.0/t/hach-test/noopt/build/hach-test/hach-test"
        `shouldBe`
        Just "/repo/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.29.0/x/hach/noopt/build/hach/hach"

    it "maps a test binary built with platform separators to the sibling opt exe" $
      expectedHachExecutable
        (joinPath ["C:", "repo", "dist-newstyle", "build", "x86_64-windows", "ghc-9.12.1", "hach-0.1.29.0", "t", "hach-test", "opt", "build", "hach-test", "hach-test.exe"])
        `shouldBe`
        Just (joinPath ["C:", "repo", "dist-newstyle", "build", "x86_64-windows", "ghc-9.12.1", "hach-0.1.29.0", "x", "hach", "opt", "build", "hach", "hach.exe"])

    it "preserves a POSIX prefix component containing a literal backslash" $ do
      if os == "mingw32"
        then pendingWith "a literal backslash in a name is a separator on Windows"
        else expectedHachExecutable
          "/tmp/repo\\name/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.29.0/t/hach-test/opt/build/hach-test/hach-test"
          `shouldBe`
          Just "/tmp/repo\\name/dist-newstyle/build/aarch64-osx/ghc-9.12.1/hach-0.1.29.0/x/hach/opt/build/hach/hach"

    it "uses the .exe suffix when the test binary has one" $
      expectedHachExecutable
        "/repo/dist/build/x86_64-windows/ghc-9.12.1/hach-0.1.29.0/t/hach-test/build/hach-test/hach-test.exe"
        `shouldBe`
        Just "/repo/dist/build/x86_64-windows/ghc-9.12.1/hach-0.1.29.0/x/hach/build/hach/hach.exe"

    it "returns Nothing outside a cabal test layout" $
      expectedHachExecutable "/usr/local/bin/hach-test" `shouldBe` Nothing

  describe "resolveHachExecutable" $ do
    it "selects the sibling exe from the test binary's build directory, not a stale default one" $
      withFakeLayout (True, True) $ \(testExe, customExe, _defaultExe) -> do
        resolved <- resolveHachExecutable testExe
        canonicalCustom <- canonicalizePath customExe
        resolved `shouldBe` canonicalCustom

    it "fails naming the expected path when the sibling exe is absent" $
      withFakeLayout (False, False) $ \(testExe, customExe, _defaultExe) -> do
        result <- try (resolveHachExecutable testExe) :: IO (Either SomeException FilePath)
        canonicalCustom <- canonicalizePath customExe
        case result of
          Left err -> show err `shouldContain` canonicalCustom
          Right path -> expectationFailure ("expected failure, resolved to " ++ path)

    it "selects the sibling opt exe for an optimized test binary, not a stale default-profile one" $
      withFakeProfileLayout "opt" (True, True) $ \(testExe, customExe, _defaultExe) -> do
        resolved <- resolveHachExecutable testExe
        canonicalCustom <- canonicalizePath customExe
        resolved `shouldBe` canonicalCustom

    it "fails naming the opt path when the sibling opt exe is absent, even with a stale default exe present" $
      withFakeProfileLayout "opt" (False, True) $ \(testExe, customExe, _defaultExe) -> do
        result <- try (resolveHachExecutable testExe) :: IO (Either SomeException FilePath)
        canonicalCustom <- canonicalizePath customExe
        case result of
          Left err -> show err `shouldContain` canonicalCustom
          Right path -> expectationFailure ("expected failure, resolved to " ++ path)

    it "selects the sibling noopt exe for an unoptimized test binary, not a stale default-profile one" $
      withFakeProfileLayout "noopt" (True, True) $ \(testExe, customExe, _defaultExe) -> do
        resolved <- resolveHachExecutable testExe
        canonicalCustom <- canonicalizePath customExe
        resolved `shouldBe` canonicalCustom

-- | Build a fake cabal layout under a fresh temporary directory:
-- a custom-builddir test binary, optionally its sibling exe, and an
-- optionally present stale exe in a default-builddir tree. The resolver
-- must never consult the default tree.
withFakeLayout :: (Bool, Bool) -> ((FilePath, FilePath, FilePath) -> IO a) -> IO a
withFakeLayout = withFakeProfileLayout ""

-- | Like 'withFakeLayout', but with a Cabal build-profile segment
-- (@"opt"@ for @--enable-optimization=2@, @"noopt"@ for
-- @--enable-optimization=0@, @""@ for the default profile) between the
-- component directory and @build/@, for both the test binary and its
-- sibling exe.
withFakeProfileLayout :: String -> (Bool, Bool) -> ((FilePath, FilePath, FilePath) -> IO a) -> IO a
withFakeProfileLayout profile (customExePresent, defaultExePresent) action = do
  temporaryDirectory <- getTemporaryDirectory
  (root, handle) <- openTempFile temporaryDirectory "hach-executable-fixture"
  hClose handle
  removeFile root
  createDirectory root
  let packageDir builddir =
        root </> builddir </> "build" </> "aarch64-osx" </> "ghc-9.12.1" </> "hach-0.1.29.0"
      withProfile path = if null profile then path else path </> profile
      testExe = withProfile (packageDir "dist-custom" </> "t" </> "hach-test") </> "build" </> "hach-test" </> "hach-test"
      customExe = withProfile (packageDir "dist-custom" </> "x" </> "hach") </> "build" </> "hach" </> "hach"
      defaultExe = packageDir "dist-newstyle" </> "x" </> "hach" </> "build" </> "hach" </> "hach"
      touch path = createDirectoryIfMissing True (takeDirectory path) >> writeFile path ""
  touch testExe
  when' customExePresent (touch customExe)
  when' defaultExePresent (touch defaultExe)
  action (testExe, customExe, defaultExe) `finally` removeDirectoryRecursive root
  where
    when' True io = io
    when' False _ = pure ()
