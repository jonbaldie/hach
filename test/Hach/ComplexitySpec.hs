{-# LANGUAGE OverloadedStrings #-}

module Hach.ComplexitySpec (spec) where

import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)
import Test.Hspec

spec :: Spec
spec = describe "Production complexity ceilings" $ do
  it "keeps every production function in src/ and app/ at CC <= 10 and NPath <= 200" $ do
    (exitCode, stdoutText, stderrText) <-
      readProcessWithExitCode
        "runghc"
        ["-package=ghc", "scripts/check-complexity.hs", "--max-cc", "10", "--max-npath", "200", "src", "app"]
        ""
    case exitCode of
      ExitSuccess -> pure ()
      ExitFailure code ->
        expectationFailure $
          "Complexity check exited with " <> show code <> ":\n" <> stdoutText <> stderrText
