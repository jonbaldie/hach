{-# LANGUAGE OverloadedStrings #-}

module Hach.ShellOutputSpec (spec) where

import Hach.Paths (Workspace(..))
import Hach.ShellOutput
import Hach.Tools (RunCommandArgs(..), executeProfileTool, executeRunCommand)
import Hach.Types (ToolCall(..), ToolProfile(..), ToolResult(..))
import Data.List (isPrefixOf)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import System.Directory (createDirectoryIfMissing, doesFileExist, getFileSize, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.FilePath ((</>), takeDirectory)
import System.Posix.Files (accessModes, fileMode, getFileStatus, intersectFileModes)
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

    it "falls back to full output when spill fails (mLogPath is Nothing)" $ do
      let linesOut = ["row-" <> T.pack (show i) | i <- [1 .. 120 :: Int]]
          outTxt = T.unlines linesOut
      needsShellSpill outTxt "" `shouldBe` True
      let rendered = formatShellResult 0 outTxt "" Nothing
      rendered `shouldSatisfy` T.isInfixOf "row-1"
      rendered `shouldSatisfy` T.isInfixOf "row-60"
      rendered `shouldSatisfy` T.isInfixOf "row-120"
      rendered `shouldNotSatisfy` T.isInfixOf "lines omitted"

    it "preserves tail summary lines even when opening lines are very long" $ do
      let longHead = [T.pack (show i) <> "-" <> T.replicate 200 "a" | i <- [1 .. 30 :: Int]]
          middle = ["mid-" <> T.pack (show i) | i <- [1 .. 80 :: Int]]
          tailLines = ["FINAL_TEST_SUMMARY: 42 passed, 0 skipped"]
          outTxt = T.unlines (longHead ++ middle ++ tailLines)
          summary = formatShellResult 0 outTxt "" (Just "/tmp/hach-shell-logs/long-head.log")
      T.length summary `shouldSatisfy` (< 4500)
      summary `shouldNotSatisfy` T.isInfixOf "Diagnostics:"
      summary `shouldSatisfy` T.isInfixOf "FINAL_TEST_SUMMARY: 42 passed, 0 skipped"

    it "keeps complete UTF-8 intact across chunk boundaries within the capture limit" $ do
      let chunks = ["hi \xe2", "\x82\xac", " \xf0\x9f", "\x98\x80\n"]
          captured = finalizeBoundedCapture (foldl' (flip appendBoundedChunk) (emptyBoundedCapture 4 16) chunks)
      captured `shouldBe` CompleteStream "hi \x20AC \x1F600\n"

    it "bounds capture with clean UTF-8 cuts and exact discarded byte accounting" $ do
      let payload = TE.encodeUtf8 ("HEAD:" <> T.replicate 4 "\x20AC" <> "MIDDLE-BODY" <> T.replicate 4 "\x20AC" <> ":TAIL")
          headCapThroughEuro = 7
          tailCapThroughEuro = 9
          captured = finalizeBoundedCapture (appendBoundedChunk payload (emptyBoundedCapture headCapThroughEuro tailCapThroughEuro))
      case captured of
        CompleteStream _ -> expectationFailure "Expected TruncatedStream"
        TruncatedStream h t disc -> do
          h `shouldBe` "HEAD:"
          t `shouldBe` "\x20AC:TAIL"
          BS.length (TE.encodeUtf8 h) + BS.length (TE.encodeUtf8 t) + fromIntegral disc `shouldBe` BS.length payload

    it "preserves invalid UTF-8 bytes as replacement characters even when truncated" $ do
      let payload = "bad \xff\xfe" <> BS.replicate 40 0x61 <> "end \xff"
          captured = finalizeBoundedCapture (appendBoundedChunk payload (emptyBoundedCapture 6 6))
      case captured of
        CompleteStream _ -> expectationFailure "Expected TruncatedStream"
        TruncatedStream h t disc -> do
          h `shouldBe` "bad \xFFFD\xFFFD"
          t `shouldBe` "aend \xFFFD"
          disc `shouldBe` 39

    it "formats truncated streams with honest discard notices both with and without a spill path" $ do
      let outS = TruncatedStream "head-1\nerror: early\n" "tail-99\n" 12345
          errS = TruncatedStream "err-head\n" "FAIL: late\n" 678
          withPath = formatCapturedShellResult 2 outS errS (Just "/tmp/hach-shell-logs/cap.log")
          noPath = formatCapturedShellResult 2 outS errS Nothing
      withPath `shouldSatisfy` T.isInfixOf "Output capture limit reached: discarded 12345 bytes from STDOUT, 678 bytes from STDERR"
      withPath `shouldSatisfy` T.isInfixOf "Captured output saved to: /tmp/hach-shell-logs/cap.log"
      withPath `shouldNotSatisfy` T.isInfixOf "Full output saved to:"
      withPath `shouldSatisfy` T.isInfixOf "error: early"
      withPath `shouldSatisfy` T.isInfixOf "FAIL: late"
      noPath `shouldSatisfy` T.isInfixOf "Output capture limit reached: discarded 12345 bytes from STDOUT, 678 bytes from STDERR"
      noPath `shouldSatisfy` T.isInfixOf "Captured output could not be saved to disk."
      noPath `shouldNotSatisfy` T.isInfixOf "Full output saved to:"

  describe "Hach.ShellOutput disk spill and tool integration" $ do
    it "writes complete untruncated output to a 0600 file in a 0700 directory via spillShellOutput" $ do
      let fullOut = T.unlines ["row-" <> T.pack (show i) | i <- [1 .. 120 :: Int]]
          fullErr = "fatal error on step 99\n"
      mPath <- spillShellOutput 2 fullOut fullErr
      case mPath of
        Nothing -> expectationFailure "Expected spillShellOutput to return a log path"
        Just path -> do
          exists <- doesFileExist path
          exists `shouldBe` True
          dirSt <- getFileStatus (takeDirectory path)
          fileSt <- getFileStatus path
          (fileMode dirSt `intersectFileModes` accessModes) `shouldBe` 0o700
          (fileMode fileSt `intersectFileModes` accessModes) `shouldBe` 0o600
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

    it "bounds capture above the limit and reports discarded bytes honestly (issue #521)" $ do
      tmp <- getTemporaryDirectory
      let workDir = tmp </> "hach-shell-521-fixture"
      createDirectoryIfMissing True workDir
      let fixtureLines =
            ["START-MARKER-521"]
              ++ [ "line-" <> T.pack (show i) <> " 0123456789abcdefghijklmnopqrstuvwxyz0123456789"
                 | i <- [1 .. 11000 :: Int]
                 ]
              ++ ["END-MARKER-521"]
          fixtureText = T.unlines fixtureLines
          fixturePath = workDir </> "big.txt"
      TIO.writeFile fixturePath fixtureText
      fixtureSize <- getFileSize fixturePath
      res <- executeRunCommand workDir (RunCommandArgs "cat big.txt; printf 'STDERR-MARKER-521\\n' >&2; exit 4" Nothing)
      removeDirectoryRecursive workDir
      case res of
        ToolError err -> expectationFailure ("executeRunCommand failed: " <> T.unpack err)
        ToolSuccess out -> do
          T.length out `shouldSatisfy` (< 5000)
          out `shouldSatisfy` T.isInfixOf "Exit Code: 4"
          out `shouldSatisfy` T.isInfixOf "START-MARKER-521"
          out `shouldSatisfy` T.isInfixOf "END-MARKER-521"
          out `shouldSatisfy` T.isInfixOf "STDERR-MARKER-521"
          out `shouldSatisfy` T.isInfixOf "Output capture limit reached:"
          out `shouldSatisfy` T.isInfixOf "discarded"
          out `shouldSatisfy` T.isInfixOf "Captured output saved to: "
          out `shouldNotSatisfy` T.isInfixOf "Full output saved to: "
          logPath <- extractSavedPathWith "Captured output saved to: " out
          savedSize <- getFileSize logPath
          savedSize `shouldSatisfy` (< fixtureSize - 50000)
          disk <- TIO.readFile logPath
          disk `shouldSatisfy` T.isInfixOf "START-MARKER-521"
          disk `shouldSatisfy` T.isInfixOf "END-MARKER-521"
          disk `shouldSatisfy` T.isInfixOf "STDERR-MARKER-521"
          disk `shouldSatisfy` T.isInfixOf "discarded"
          removeFile logPath

extractSavedPath :: T.Text -> IO FilePath
extractSavedPath = extractSavedPathWith "Full output saved to: "

extractSavedPathWith :: String -> T.Text -> IO FilePath
extractSavedPathWith prefix summary =
  case [ drop (length prefix) line | line <- lines (T.unpack summary), prefix `isPrefixOf` line ] of
    (p : _) -> pure p
    []      -> fail ("Missing saved log path (" <> prefix <> ") in summary:\n" <> T.unpack summary)
