{-# LANGUAGE OverloadedStrings #-}

module Hach.ComplexitySpec (spec) where

import Control.Exception (bracket)
import Data.List (isInfixOf)
import System.Directory (getTemporaryDirectory, removeDirectoryRecursive)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Posix.Temp (mkdtemp)
import System.Process (readProcessWithExitCode)
import Test.Hspec

runChecker :: [String] -> IO (ExitCode, String, String)
runChecker extraArgs =
  readProcessWithExitCode
    "runghc"
    (["-package=ghc", "scripts/check-complexity.hs"] ++ extraArgs)
    ""

withTempFixture :: String -> (FilePath -> IO a) -> IO a
withTempFixture source action = do
  tmp <- getTemporaryDirectory
  bracket (mkdtemp (tmp </> "hach-complexity-")) removeDirectoryRecursive $ \dir -> do
    let fp = dir </> "Fixture.hs"
    writeFile fp source
    action fp

spec :: Spec
spec = describe "Production complexity ceilings" $ do
  it "keeps every production function in src/ and app/ at CC <= 10 and NPath <= 200" $ do
    (exitCode, stdoutText, stderrText) <-
      runChecker ["--max-cc", "10", "--max-npath", "200", "src", "app"]
    case exitCode of
      ExitSuccess -> pure ()
      ExitFailure code ->
        expectationFailure $
          "Complexity check exited with " <> show code <> ":\n" <> stdoutText <> stderrText

  describe "checker soundness unit tests" $ do
    it "counts comma-separated boolean guards accurately (10 guards => CC 11, NPath 11)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "tenGuards :: Int -> Int"
              , "tenGuards x"
              , "  | x > 1, x > 2, x > 3, x > 4, x > 5, x > 6, x > 7, x > 8, x > 9, x > 10 = 1"
              , "  | otherwise = 0"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        out `shouldSatisfy` ("CC= 11" `isInfixOf`)
        out `shouldSatisfy` ("NPath=          11" `isInfixOf`)

    it "counts refutable do-block pattern binds (10 binds => CC 11)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "tenBinds :: Maybe Int -> Maybe Int"
              , "tenBinds m = do"
              , "  Just a1 <- Just m; Just a2 <- Just a1; Just a3 <- Just a2; Just a4 <- Just a3; Just a5 <- Just a4"
              , "  Just a6 <- Just a5; Just a7 <- Just a6; Just a8 <- Just a7; Just a9 <- Just a8; Just a10 <- Just a9"
              , "  Just a10"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        out `shouldSatisfy` ("CC= 11" `isInfixOf`)

    it "computes exact outcome-specific NPath for nested if conditions (4x => NPath 256)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "nestedIfs :: Bool -> Bool -> Bool -> Int"
              , "nestedIfs a b c ="
              , "  (if (if a then b else c) then 0 else 1)"
              , "  + (if (if a then b else c) then 0 else 1)"
              , "  + (if (if a then b else c) then 0 else 1)"
              , "  + (if (if a then b else c) then 0 else 1)"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        out `shouldSatisfy` ("NPath=         256" `isInfixOf`)

    it "counts prefix (&&) applications and short-circuit NPath (7x => CC 15, NPath 2187)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "prefixAnds :: Bool -> Bool -> Int"
              , "prefixAnds a b ="
              , "  (if (&&) a b then 1 else 0) + (if (&&) a b then 1 else 0) + (if (&&) a b then 1 else 0)"
              , "  + (if (&&) a b then 1 else 0) + (if (&&) a b then 1 else 0) + (if (&&) a b then 1 else 0)"
              , "  + (if (&&) a b then 1 else 0)"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        out `shouldSatisfy` ("CC= 15" `isInfixOf`)
        out `shouldSatisfy` ("NPath=        2187" `isInfixOf`)

    it "counts literal and/or predicate lists (11 predicates => CC 11)" $ do
      let src =
            unlines
              [ "module Fixture where"
              , "elevenAnds :: Bool -> Bool"
              , "elevenAnds x = and [x, x, x, x, x, x, x, x, x, x, x]"
              ]
      withTempFixture src $ \fp -> do
        (code, out, _) <- runChecker ["--max-cc", "10", "--max-npath", "200", fp]
        code `shouldNotBe` ExitSuccess
        out `shouldSatisfy` ("CC= 11" `isInfixOf`)

    it "fails visibly when given a missing scan path" $ do
      (code, _, err) <- runChecker ["--max-cc", "10", "--max-npath", "200", "nonexistent-dir-xyz"]
      code `shouldNotBe` ExitSuccess
      err `shouldSatisfy` ("does not exist" `isInfixOf`)
