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
import System.FilePath (takeDirectory, (</>))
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

-- | Build a fake cabal layout under a fresh temporary directory:
-- a custom-builddir test binary, optionally its sibling exe, and an
-- optionally present stale exe in a default-builddir tree. The resolver
-- must never consult the default tree.
withFakeLayout :: (Bool, Bool) -> ((FilePath, FilePath, FilePath) -> IO a) -> IO a
withFakeLayout (customExePresent, defaultExePresent) action = do
  temporaryDirectory <- getTemporaryDirectory
  (root, handle) <- openTempFile temporaryDirectory "hach-executable-fixture"
  hClose handle
  removeFile root
  createDirectory root
  let packageDir builddir =
        root </> builddir </> "build" </> "aarch64-osx" </> "ghc-9.12.1" </> "hach-0.1.29.0"
      testExe = packageDir "dist-custom" </> "t" </> "hach-test" </> "build" </> "hach-test" </> "hach-test"
      customExe = packageDir "dist-custom" </> "x" </> "hach" </> "build" </> "hach" </> "hach"
      defaultExe = packageDir "dist-newstyle" </> "x" </> "hach" </> "build" </> "hach" </> "hach"
      touch path = createDirectoryIfMissing True (takeDirectory path) >> writeFile path ""
  touch testExe
  when' customExePresent (touch customExe)
  when' defaultExePresent (touch defaultExe)
  action (testExe, customExe, defaultExe) `finally` removeDirectoryRecursive root
  where
    when' True io = io
    when' False _ = pure ()
