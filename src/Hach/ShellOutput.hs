{-# LANGUAGE OverloadedStrings #-}

module Hach.ShellOutput
  ( shellInlineMaxLines
  , shellInlineMaxChars
  , shellHeadLines
  , shellTailLines
  , shellMaxDiagnosticLines
  , shellDiagnosticLineCap
  , ShellOutputMode(..)
  , needsShellSpill
  , formatShellResult
  , spillShellOutput
  ) where

import Control.Exception (IOException, catch)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
import System.FilePath ((</>))
import System.IO (IOMode(WriteMode), hSetEncoding, utf8, withFile)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (ownerModes, ownerReadMode, ownerWriteMode, setFileMode, unionFileModes)
import System.Posix.Process (getProcessID)
import System.Posix.User (getEffectiveUserID)

shellInlineMaxLines :: Int
shellInlineMaxLines = 80

shellInlineMaxChars :: Int
shellInlineMaxChars = 8000

shellHeadLines :: Int
shellHeadLines = 15

shellTailLines :: Int
shellTailLines = 25

shellMaxDiagnosticLines :: Int
shellMaxDiagnosticLines = 20

shellDiagnosticLineCap :: Int
shellDiagnosticLineCap = 240

shellExcerptLineCap :: Int
shellExcerptLineCap = 160

shellSummaryMaxChars :: Int
shellSummaryMaxChars = 4200

shellDiagnosticBudgetChars :: Int
shellDiagnosticBudgetChars = 1400

data ShellOutputMode
  = InlineOutput
  | SpilledOutput !FilePath
  deriving (Show, Eq)

needsShellSpill :: Text -> Text -> Bool
needsShellSpill outTxt errTxt =
  totalLines > shellInlineMaxLines || totalChars > shellInlineMaxChars
  where
    totalLines = countLines outTxt + countLines errTxt
    totalChars = T.length outTxt + T.length errTxt

formatShellResult :: Int -> Text -> Text -> Maybe FilePath -> Text
formatShellResult codeInt outTxt errTxt mLogPath
  | not (needsShellSpill outTxt errTxt) =
      formatFullShellText codeInt outTxt errTxt
  | otherwise =
      let header = T.unlines
            [ "Exit Code: " <> T.pack (show codeInt)
            , streamCountLine "STDOUT" outTxt
            , streamCountLine "STDERR" errTxt
            , case mLogPath of
                Just path -> "Full output saved to: " <> T.pack path
                Nothing   -> "Full output could not be saved to disk."
            ]
          diagLines = extractDiagnosticLines outTxt errTxt
          diagSection =
            if null diagLines
              then T.empty
              else capText shellDiagnosticBudgetChars
                     ("Diagnostics:\n" <> T.unlines (map ("  " <>) diagLines))
                   <> "\n"
          remaining = max 400 (shellSummaryMaxChars - T.length header - T.length diagSection - 4)
          nonEmptyStreams =
            [ ("STDOUT", outTxt) | not (T.null outTxt) ]
            ++ [ ("STDERR", errTxt) | not (T.null errTxt) ]
          perStreamBudget =
            case length nonEmptyStreams of
              0 -> 0
              n -> max 200 (remaining `div` n)
          excerpts = T.concat
            [ renderStreamExcerpt label content perStreamBudget
            | (label, content) <- nonEmptyStreams
            ]
          assembled = header <> diagSection <> excerpts
      in if T.length assembled <= shellSummaryMaxChars
           then assembled
           else T.take (shellSummaryMaxChars - 24) assembled <> "\n... (summary capped)\n"

formatFullShellText :: Int -> Text -> Text -> Text
formatFullShellText codeInt outTxt errTxt =
  T.unlines
    [ "Exit Code: " <> T.pack (show codeInt)
    , "STDOUT:\n" <> if T.null outTxt then "(empty)" else outTxt
    , "STDERR:\n" <> if T.null errTxt then "(empty)" else errTxt
    ]

countLines :: Text -> Int
countLines t
  | T.null t  = 0
  | otherwise = length (T.lines t)

streamCountLine :: Text -> Text -> Text
streamCountLine label content =
  label <> ": " <> T.pack (show (countLines content)) <> " lines ("
    <> T.pack (show (T.length content)) <> " chars)"

diagnosticTokens :: [Text]
diagnosticTokens =
  [ "error"
  , "fail"
  , "failed"
  , "panic"
  , "exception"
  , "traceback"
  , "assertion"
  ]

isDiagnosticLine :: Text -> Bool
isDiagnosticLine line =
  let folded = T.toLower line
  in any (`T.isInfixOf` folded) diagnosticTokens

extractDiagnosticLines :: Text -> Text -> [Text]
extractDiagnosticLines outTxt errTxt =
  take shellMaxDiagnosticLines . ordNub $
    [ capLine shellDiagnosticLineCap cleaned
    | rawLine <- T.lines errTxt ++ T.lines outTxt
    , let cleaned = T.strip rawLine
    , not (T.null cleaned)
    , isDiagnosticLine cleaned
    ]

renderStreamExcerpt :: Text -> Text -> Int -> Text
renderStreamExcerpt label content budget =
  let ls = map (capLine shellExcerptLineCap) (T.lines content)
      total = length ls
      excerptLines =
        if total <= shellHeadLines + shellTailLines
          then ls
          else
            let omitted = total - shellHeadLines - shellTailLines
                headPart = take shellHeadLines ls
                tailPart = drop (total - shellTailLines) ls
            in headPart
                 ++ ["... (" <> T.pack (show omitted) <> " lines omitted) ..."]
                 ++ tailPart
      body = label <> " excerpt:\n" <> T.unlines excerptLines
  in capText budget body <> "\n"

capLine :: Int -> Text -> Text
capLine maxLen line
  | T.length line <= maxLen = line
  | maxLen <= 3             = T.take maxLen line
  | otherwise               = T.take (maxLen - 3) line <> "..."

capText :: Int -> Text -> Text
capText maxLen txt
  | T.length txt <= maxLen = txt
  | maxLen <= 20           = T.take maxLen txt
  | otherwise              = T.take (maxLen - 16) txt <> "\n... (capped)"

ordNub :: Ord a => [a] -> [a]
ordNub = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise           = x : go (Set.insert x seen) xs

{-# NOINLINE spillCounter #-}
spillCounter :: IORef Int
spillCounter = unsafePerformIO (newIORef 0)

nextSpillId :: IO Int
nextSpillId = atomicModifyIORef' spillCounter (\n -> let n' = n + 1 in (n', n'))

spillShellOutput :: Int -> Text -> Text -> IO (Maybe FilePath)
spillShellOutput codeInt outTxt errTxt =
  writeSpill `catch` (\(_ :: IOException) -> pure Nothing)
  where
    writeSpill = do
      tmp <- getTemporaryDirectory
      uid <- getEffectiveUserID
      let dir = tmp </> ("hach-shell-logs-" <> show uid)
      createDirectoryIfMissing True dir
      setFileMode dir ownerModes
      now <- getCurrentTime
      pid <- getProcessID
      seqId <- nextSpillId
      let stamp = formatTime defaultTimeLocale "%Y%m%dT%H%M%S%q" now
          path = dir </> ("shell-" <> stamp <> "-" <> show pid <> "-" <> show seqId <> ".log")
          body = formatFullShellText codeInt outTxt errTxt
      withFile path WriteMode $ \h -> do
        hSetEncoding h utf8
        TIO.hPutStr h body
      setFileMode path (ownerReadMode `unionFileModes` ownerWriteMode)
      pure (Just path)
