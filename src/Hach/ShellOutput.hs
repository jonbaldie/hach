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

import Control.Exception (IOException, bracket, bracketOnError, catch)
import Control.Monad (unless)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import System.Directory (getTemporaryDirectory)
import System.FilePath ((</>))
import System.IO (Handle, hClose, hSetEncoding, utf8)
import System.IO.Error (catchIOError, isAlreadyExistsError)
import System.IO.Unsafe (unsafePerformIO)
import qualified System.Posix.Directory as Posix
import System.Posix.Files
  ( fileMode
  , fileOwner
  , getFdStatus
  , intersectFileModes
  , isDirectory
  )
import System.Posix.IO
  ( OpenFileFlags(..)
  , OpenMode(ReadOnly, WriteOnly)
  , closeFd
  , defaultFileFlags
  , fdToHandle
  , openFd
  )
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
  | Nothing <- mLogPath =
      formatFullShellText codeInt outTxt errTxt
  | Just path <- mLogPath =
      let header = T.unlines
            [ "Exit Code: " <> T.pack (show codeInt)
            , streamCountLine "STDOUT" outTxt
            , streamCountLine "STDERR" errTxt
            , "Full output saved to: " <> T.pack path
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
  let headerLine = label <> " excerpt:\n"
      bodyBudget = max 80 (budget - T.length headerLine)
      ls = map (capLine shellExcerptLineCap) (T.lines content)
      total = length ls
      fullRendered = T.unlines ls
  in if total <= shellHeadLines + shellTailLines && T.length fullRendered <= bodyBudget
       then headerLine <> fullRendered <> "\n"
       else
         let markerReserve = 48
             avail = max 40 (bodyBudget - markerReserve)
             headBudget = (avail * 40) `div` 100
             tailBudget = avail - headBudget
             keptHead = takeLinesWithin headBudget (take shellHeadLines ls)
             rest = drop (length keptHead) ls
             tailCandidates = drop (max 0 (length rest - shellTailLines)) rest
             keptTail = reverse (takeTailLinesWithin tailBudget (reverse tailCandidates))
             omitted = length rest - length keptTail
             excerptLines
               | omitted <= 0 = keptHead ++ keptTail
               | otherwise =
                   keptHead
                     ++ ["... (" <> T.pack (show omitted) <> " lines omitted) ..."]
                     ++ keptTail
             body = headerLine <> T.unlines excerptLines
         in capText budget body <> "\n"

takeLinesWithin :: Int -> [Text] -> [Text]
takeLinesWithin maxChars = go 0
  where
    go _ [] = []
    go used (l : rest)
      | used + cost <= maxChars = l : go (used + cost) rest
      | otherwise = []
      where
        cost = T.length l + 1

takeTailLinesWithin :: Int -> [Text] -> [Text]
takeTailLinesWithin _ [] = []
takeTailLinesWithin maxChars (firstLine : more) =
  let firstCost = T.length firstLine + 1
  in if firstCost > maxChars
       then [capLine (max 1 (maxChars - 1)) firstLine]
       else firstLine : takeLinesWithin (maxChars - firstCost) more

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
    dirFlags = defaultFileFlags { nofollow = True, nonBlock = True, cloexec = True }
    fileFlags = defaultFileFlags
      { exclusive = True
      , nofollow  = True
      , cloexec   = True
      , creat     = Just 0o600
      }

    openExclusiveHandle :: FilePath -> IO Handle
    openExclusiveHandle path =
      bracketOnError (openFd path WriteOnly fileFlags) closeFd fdToHandle

    writeSpill = do
      tmp <- getTemporaryDirectory
      uid <- getEffectiveUserID
      let dir = tmp </> ("hach-shell-logs-" <> show uid)
      Posix.createDirectory dir 0o700 `catchIOError` \e ->
        unless (isAlreadyExistsError e) (ioError e)
      bracket (openFd dir ReadOnly dirFlags) closeFd $ \fd -> do
        st <- getFdStatus fd
        unless (isDirectory st && fileOwner st == uid && fileMode st `intersectFileModes` 0o077 == 0) $
          ioError (userError "Unsafe shell spill directory")
      now <- getCurrentTime
      pid <- getProcessID
      seqId <- nextSpillId
      let stamp = formatTime defaultTimeLocale "%Y%m%dT%H%M%S%q" now
          path = dir </> ("shell-" <> stamp <> "-" <> show pid <> "-" <> show seqId <> ".log")
          body = formatFullShellText codeInt outTxt errTxt
      bracket (openExclusiveHandle path) hClose $ \h -> do
        hSetEncoding h utf8
        TIO.hPutStr h body
      pure (Just path)
