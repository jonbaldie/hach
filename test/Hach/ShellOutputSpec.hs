{-# LANGUAGE OverloadedStrings #-}

module Hach.ShellOutputSpec (spec) where

import Hach.Paths (Workspace(..))
import Hach.ShellOutput
import Hach.Tools (RunCommandArgs(..), executeProfileTool, executeRunCommand)
import Hach.Types (ToolCall(..), ToolProfile(..), ToolResult(..))
import Data.List (isPrefixOf)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (doesFileExist, getTemporaryDirectory, removeFile)
import Test.Hspec

spec :: Spec
spec = do
  describe "Hach.ShellOutput pure formatting" $ do
    it "keeps short output inline with the exact existing format" $ do
      let outTxt = "hello\nworld\n"
          errTxt = ""
      needsShellSpill outTxt errTxt `shouldBe` False
      formatShellResult 0 outTxt errTxt Nothing `shouldBe` T.unlines
        [ "Exit Code: 0"
        , "STDOUT:\n" <> outTxt
        , "STDERR:\n(empty)"
        ]

    it "summarizes verbose multi-line output with diagnostics, counts, head/tail, and log path" $ do
      let linesOut =
            [ "line-" <> T.pack (show i)
            | i <- [1 .. 120 :: Int]
            ]
            ++ ["FAIL: test_widget expected 1 got 2"]
            ++ ["line-" <> T.pack (show i) | i <- [121 .. 150 :: Int]]
          outTxt = T.unlines linesOut
          errTxt = "Error: build failed with exit 1\n"
      needsShellSpill outTxt errTxt `shouldBe` True
      let summary = formatShellResult 1 outTxt errTxt (Just "/tmp/hach-shell-logs/sample.log")
      T.length summary `shouldSatisfy` (< 4500)
      summary `shouldSatisfy` T.isInfixOf "Exit Code: 1"
      summary `shouldSatisfy` T.isInfixOf "STDOUT: 151 lines"
      summary `shouldSatisfy` T.isInfixOf "STDERR: 1 lines"
      summary `shouldSatisfy` T.isInfixOf "Full output saved to: /tmp/hach-shell-logs/sample.log"
      summary `shouldSatisfy` T.isInfixOf "FAIL: test_widget expected 1 got 2"
      summary `shouldSatisfy` T.isInfixOf "Error: build failed with exit 1"
      summary `shouldSatisfy` T.isInfixOf "line-1"
      summary `shouldSatisfy` T.isInfixOf "line-150"
      summary `shouldSatisfy` T.isInfixOf "lines omitted"

    it "caps huge single-line output well under 4500 chars while preserving the log path" $ do
      let hugeLine = T.replicate 20000 "x"
      needsShellSpill hugeLine "" `shouldBe` True
      let summary = formatShellResult 0 hugeLine "" (Just "/tmp/hach-shell-logs/huge.log")
      T.length summary `shouldSatisfy` (< 4500)
      summary `shouldSatisfy` T.isInfixOf "Full output saved to: /tmp/hach-shell-logs/huge.log"

  describe "Hach.ShellOutput disk spill and tool integration" $ do
    it "writes complete untruncated output to disk via spillShellOutput" $ do
      let fullOut = T.unlines ["row-" <> T.pack (show i) | i <- [1 .. 120 :: Int]]
          fullErr = "fatal error on step 99\n"
      mPath <- spillShellOutput 2 fullOut fullErr
      case mPath of
        Nothing -> expectationFailure "Expected spillShellOutput to return a log path"
        Just path -> do
          exists <- doesFileExist path
          exists `shouldBe` True
          diskContent <- TIO.readFile path
          diskContent `shouldSatisfy` T.isInfixOf "Exit Code: 2"
          diskContent `shouldSatisfy` T.isInfixOf fullOut
          diskContent `shouldSatisfy` T.isInfixOf fullErr
          removeFile path

    it "keeps short executeRunCommand output inline without spilling" $ do
      tmp <- getTemporaryDirectory
      res <- executeRunCommand tmp (RunCommandArgs "printf 'short-ok\\n'" Nothing)
      case res of
        ToolError err -> expectationFailure ("executeRunCommand failed: " <> T.unpack err)
        ToolSuccess out -> do
          out `shouldSatisfy` T.isInfixOf "Exit Code: 0"
          out `shouldSatisfy` T.isInfixOf "short-ok"
          out `shouldNotSatisfy` T.isInfixOf "Full output saved to:"

    it "spills noisy executeRunCommand and Slimline bash output to a readable log file" $ do
      tmp <- getTemporaryDirectory
      let cmd = "i=1; while [ $i -le 120 ]; do echo \"noise line $i\"; i=$((i+1)); done; echo \"Assertion failed: boom\" >&2; exit 3"
      res <- executeRunCommand tmp (RunCommandArgs cmd Nothing)
      case res of
        ToolError err -> expectationFailure ("executeRunCommand failed: " <> T.unpack err)
        ToolSuccess out -> do
          T.length out `shouldSatisfy` (< 5000)
          out `shouldSatisfy` T.isInfixOf "Exit Code: 3"
          out `shouldSatisfy` T.isInfixOf "Assertion failed: boom"
          out `shouldSatisfy` T.isInfixOf "noise line 1"
          out `shouldSatisfy` T.isInfixOf "noise line 120"
          logPath <- extractSavedPath out
          disk <- TIO.readFile logPath
          disk `shouldSatisfy` T.isInfixOf "noise line 60"
          disk `shouldSatisfy` T.isInfixOf "Assertion failed: boom"
          removeFile logPath

      let slimCall = ToolCall "slim-1" "bash" "{\"command\":\"i=1; while [ $i -le 100 ]; do echo \\\"slim $i\\\"; i=$((i+1)); done\"}"
      slimRes <- executeProfileTool Slimline (Workspace tmp []) slimCall
      case slimRes of
        ToolError err -> expectationFailure ("Slimline bash failed: " <> T.unpack err)
        ToolSuccess out -> do
          T.length out `shouldSatisfy` (< 5000)
          out `shouldSatisfy` T.isInfixOf "slim 1"
          out `shouldSatisfy` T.isInfixOf "slim 100"
          logPath <- extractSavedPath out
          disk <- TIO.readFile logPath
          disk `shouldSatisfy` T.isInfixOf "slim 50"
          removeFile logPath

extractSavedPath :: T.Text -> IO FilePath
extractSavedPath summary =
  case [ drop (length prefix) line | line <- lines (T.unpack summary), prefix `isPrefixOf` line ] of
    (p : _) -> pure p
    []      -> fail ("Missing saved log path in summary:\n" <> T.unpack summary)
  where
    prefix = "Full output saved to: "
