{-# LANGUAGE OverloadedStrings #-}

module Hach.ShellOutput
  ( shellInlineMaxLines
  , shellInlineMaxChars
  , shellHeadLines
  , shellTailLines
  , shellMaxDiagnosticLines
  , shellDiagnosticLineCap
  , shellCaptureHeadBytes
  , shellCaptureTailBytes
  , shellCaptureMaxBytes
  , ShellOutputMode(..)
  , CapturedStream(..)
  , BoundedCapture
  , emptyBoundedCapture
  , appendBoundedChunk
  , finalizeBoundedCapture
  , streamDiscardedBytes
  , needsShellSpill
  , needsCapturedShellSpill
  , formatShellResult
  , formatCapturedShellResult
  , formatPartialOutput
  , spillShellOutput
  , spillCapturedShellOutput
  ) where

import Control.Exception (IOException, bracket, bracketOnError, catch)
import Control.Monad (unless)
import qualified Data.ByteString as BS
import Data.Foldable (toList)
import Data.Int (Int64)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Maybe (maybeToList)
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import qualified Data.Text.IO as TIO
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Word (Word8)
import System.Directory (getTemporaryDirectory)
import System.FilePath ((</>))
import System.IO (hClose, hSetEncoding, utf8)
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
  , openFdAt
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

shellCaptureHeadBytes :: Int
shellCaptureHeadBytes = 128 * 1024

shellCaptureTailBytes :: Int
shellCaptureTailBytes = 384 * 1024

shellCaptureMaxBytes :: Int
shellCaptureMaxBytes = shellCaptureHeadBytes + shellCaptureTailBytes

data ShellOutputMode
  = InlineOutput
  | SpilledOutput !FilePath
  deriving (Show, Eq)

data CapturedStream
  = CompleteStream !Text
  | TruncatedStream
      { tsHead           :: !Text
      , tsTail           :: !Text
      , tsDiscardedBytes :: !Int64
      }
  deriving (Show, Eq)

data BoundedCapture = BoundedCapture
  { bcHeadLimit :: !Int
  , bcTailLimit :: !Int
  , bcHead      :: ![BS.ByteString]
  , bcHeadBytes :: !Int
  , bcTail      :: !(Seq BS.ByteString)
  , bcTailBytes :: !Int
  , bcDiscarded :: !Int64
  }

emptyBoundedCapture :: Int -> Int -> BoundedCapture
emptyBoundedCapture headCap tailCap =
  BoundedCapture (max 0 headCap) (max 0 tailCap) [] 0 Seq.empty 0 0

appendBoundedChunk :: BS.ByteString -> BoundedCapture -> BoundedCapture
appendBoundedChunk chunk bc@BoundedCapture{..}
  | BS.null chunk = bc
  | otherwise =
      let headRoom = bcHeadLimit - bcHeadBytes
          (forHead, forTail) =
            if headRoom > 0
              then BS.splitAt headRoom chunk
              else (BS.empty, chunk)
          head' = if BS.null forHead then bcHead else BS.copy forHead : bcHead
          !headBytes' = bcHeadBytes + BS.length forHead
      in if BS.null forTail
           then bc { bcHead = head', bcHeadBytes = headBytes' }
           else
             let (tail', tailBytes', discarded') = pushTail bcTailLimit forTail bcTail bcTailBytes bcDiscarded
             in BoundedCapture bcHeadLimit bcTailLimit head' headBytes' tail' tailBytes' discarded'

pushTail :: Int -> BS.ByteString -> Seq BS.ByteString -> Int -> Int64 -> (Seq BS.ByteString, Int, Int64)
pushTail tailLimit chunk queue queueBytes discarded
  | tailLimit <= 0 =
      (Seq.empty, 0, discarded + fromIntegral (BS.length chunk))
  | BS.length chunk >= tailLimit =
      let excess = BS.length chunk - tailLimit
          kept = BS.copy (BS.drop excess chunk)
          !discarded' = discarded + fromIntegral queueBytes + fromIntegral excess
      in (Seq.singleton kept, BS.length kept, discarded')
  | otherwise =
      trimTail tailLimit (queue Seq.|> BS.copy chunk) (queueBytes + BS.length chunk) discarded

trimTail :: Int -> Seq BS.ByteString -> Int -> Int64 -> (Seq BS.ByteString, Int, Int64)
trimTail tailLimit !queue !queueBytes !discarded
  | queueBytes <= tailLimit = (queue, queueBytes, discarded)
  | otherwise = case Seq.viewl queue of
      Seq.EmptyL -> (Seq.empty, 0, discarded)
      first Seq.:< rest ->
        let excess = queueBytes - tailLimit
            len = BS.length first
        in if len <= excess
             then trimTail tailLimit rest (queueBytes - len) (discarded + fromIntegral len)
             else
               let kept = BS.copy (BS.drop excess first)
               in (kept Seq.<| rest, tailLimit, discarded + fromIntegral excess)

finalizeBoundedCapture :: BoundedCapture -> CapturedStream
finalizeBoundedCapture BoundedCapture{..}
  | bcDiscarded == 0 =
      CompleteStream (TE.decodeUtf8With TE.lenientDecode (BS.concat (reverse bcHead ++ toList bcTail)))
  | otherwise =
      let rawHead = BS.concat (reverse bcHead)
          rawTail = BS.concat (toList bcTail)
          (cleanHead, headCut) = trimIncompleteUtf8Suffix rawHead
          (tailCutBytes, cleanTail) = BS.span isUtf8Continuation rawTail
          totalDiscarded = bcDiscarded + fromIntegral headCut + fromIntegral (BS.length tailCutBytes)
      in TruncatedStream
           (TE.decodeUtf8With TE.lenientDecode cleanHead)
           (TE.decodeUtf8With TE.lenientDecode cleanTail)
           totalDiscarded

isUtf8Continuation :: Word8 -> Bool
isUtf8Continuation b = b >= 0x80 && b < 0xC0

utf8LeadLength :: Word8 -> Int
utf8LeadLength b
  | b >= 0xC2 && b <= 0xDF = 2
  | b >= 0xE0 && b <= 0xEF = 3
  | b >= 0xF0 && b <= 0xF4 = 4
  | otherwise              = 0

trimIncompleteUtf8Suffix :: BS.ByteString -> (BS.ByteString, Int)
trimIncompleteUtf8Suffix bs
  | BS.null bs = (bs, 0)
  | otherwise = go (BS.length bs - 1) 1
  where
    go idx seen
      | idx < 0 || seen > 4 = (bs, 0)
      | otherwise =
          let b = BS.index bs idx
          in if isUtf8Continuation b
               then go (idx - 1) (seen + 1)
               else
                 let expected = utf8LeadLength b
                 in if expected > 0 && seen < expected
                      then (BS.take idx bs, seen)
                      else (bs, 0)

streamDiscardedBytes :: CapturedStream -> Int64
streamDiscardedBytes = \case
  CompleteStream _ -> 0
  TruncatedStream _ _ n -> n

isStreamEmpty :: CapturedStream -> Bool
isStreamEmpty = \case
  CompleteStream t -> T.null t
  TruncatedStream h t d -> T.null h && T.null t && d == 0

needsShellSpill :: Text -> Text -> Bool
needsShellSpill outTxt errTxt =
  totalLines > shellInlineMaxLines || totalChars > shellInlineMaxChars
  where
    totalLines = countLines outTxt + countLines errTxt
    totalChars = T.length outTxt + T.length errTxt

needsCapturedShellSpill :: CapturedStream -> CapturedStream -> Bool
needsCapturedShellSpill outS errS =
  case (outS, errS) of
    (CompleteStream outTxt, CompleteStream errTxt) -> needsShellSpill outTxt errTxt
    _ -> True

formatShellResult :: Int -> Text -> Text -> Maybe FilePath -> Text
formatShellResult codeInt outTxt errTxt mLogPath =
  formatCapturedShellResult codeInt (CompleteStream outTxt) (CompleteStream errTxt) mLogPath

formatCapturedShellResult :: Int -> CapturedStream -> CapturedStream -> Maybe FilePath -> Text
formatCapturedShellResult codeInt outS errS mLogPath =
  case (outS, errS) of
    (CompleteStream outTxt, CompleteStream errTxt)
      | not (needsShellSpill outTxt errTxt) ->
          formatFullShellText codeInt outTxt errTxt
      | Nothing <- mLogPath ->
          formatFullShellText codeInt outTxt errTxt
      | Just path <- mLogPath ->
          renderSummary codeInt outS errS False (Just path)
    _ ->
      renderSummary codeInt outS errS True mLogPath

renderSavedOutputLine :: Bool -> Maybe FilePath -> [Text]
renderSavedOutputLine truncated (Just path) =
  [ (if truncated then "Captured" else "Full") <> " output saved to: " <> T.pack path
  , "Temporary file: may expire before this session resumes. Use the excerpt if unavailable."
  ]
renderSavedOutputLine True  Nothing     = ["Captured output could not be saved to disk."]
renderSavedOutputLine False Nothing     = []

renderSummaryHeader :: Int -> CapturedStream -> CapturedStream -> Bool -> Maybe FilePath -> Text
renderSummaryHeader codeInt outS errS truncated mLogPath =
  T.unlines $
    [ "Exit Code: " <> T.pack (show codeInt)
    , capturedStreamCountLine "STDOUT" outS
    , capturedStreamCountLine "STDERR" errS
    ]
    ++ maybeToList (renderDiscardNotice outS errS)
    ++ renderSavedOutputLine truncated mLogPath

renderDiagnosticSection :: CapturedStream -> CapturedStream -> Text
renderDiagnosticSection outS errS = case extractCapturedDiagnosticLines outS errS of
  [] -> T.empty
  diagLines ->
    capText shellDiagnosticBudgetChars
      ("Diagnostics:\n" <> T.unlines (map ("  " <>) diagLines))
      <> "\n"

renderStreamExcerpts :: Int -> CapturedStream -> CapturedStream -> Text
renderStreamExcerpts remaining outS errS =
  case filter (not . isStreamEmpty . snd) [("STDOUT", outS), ("STDERR", errS)] of
    [] -> T.empty
    nonEmpty ->
      let perStreamBudget = max 200 (remaining `div` length nonEmpty)
      in T.concat [renderCapturedStreamExcerpt label stream perStreamBudget | (label, stream) <- nonEmpty]

formatPartialOutput :: CapturedStream -> CapturedStream -> Text
formatPartialOutput outS errS
  | isStreamEmpty outS && isStreamEmpty errS = ""
  | otherwise = "\nPartial output (the command may have made changes):\n"
      <> T.unlines (maybeToList (renderDiscardNotice outS errS))
      <> renderStreamExcerpts shellSummaryMaxChars outS errS

renderSummary :: Int -> CapturedStream -> CapturedStream -> Bool -> Maybe FilePath -> Text
renderSummary codeInt outS errS truncated mLogPath =
  let header = renderSummaryHeader codeInt outS errS truncated mLogPath
      diagSection = renderDiagnosticSection outS errS
      remaining = max 400 (shellSummaryMaxChars - T.length header - T.length diagSection - 4)
      assembled = header <> diagSection <> renderStreamExcerpts remaining outS errS
  in if T.length assembled <= shellSummaryMaxChars
       then assembled
       else T.take (shellSummaryMaxChars - 24) assembled <> "\n... (summary capped)\n"

renderDiscardNotice :: CapturedStream -> CapturedStream -> Maybe Text
renderDiscardNotice outS errS =
  case parts of
    [] -> Nothing
    _  -> Just ("Output capture limit reached: discarded " <> T.intercalate ", " parts)
  where
    parts =
      [ T.pack (show d) <> " bytes from " <> label
      | (label, s) <- [("STDOUT", outS), ("STDERR", errS)]
      , let d = streamDiscardedBytes s
      , d > 0
      ]

formatFullShellText :: Int -> Text -> Text -> Text
formatFullShellText codeInt outTxt errTxt =
  T.unlines
    [ "Exit Code: " <> T.pack (show codeInt)
    , "STDOUT:\n" <> if T.null outTxt then "(empty)" else outTxt
    , "STDERR:\n" <> if T.null errTxt then "(empty)" else errTxt
    ]

formatFullCapturedShellText :: Int -> CapturedStream -> CapturedStream -> Text
formatFullCapturedShellText codeInt outS errS =
  case (outS, errS) of
    (CompleteStream outTxt, CompleteStream errTxt) ->
      formatFullShellText codeInt outTxt errTxt
    _ ->
      T.unlines $
        [ "Exit Code: " <> T.pack (show codeInt) ]
        ++ [ notice | Just notice <- [renderDiscardNotice outS errS] ]
        ++ [ "STDOUT:\n" <> renderCapturedBody "STDOUT" outS
           , "STDERR:\n" <> renderCapturedBody "STDERR" errS
           ]

renderCapturedBody :: Text -> CapturedStream -> Text
renderCapturedBody _ (CompleteStream t) =
  if T.null t then "(empty)" else t
renderCapturedBody label (TruncatedStream h t d) =
  let lead = if T.null h || "\n" `T.isSuffixOf` h then "" else "\n"
      trail = if T.null t then "" else "\n"
      marker = lead <> "... [" <> label <> " output discarded during capture: "
        <> T.pack (show d) <> " bytes omitted] ..." <> trail
  in h <> marker <> t

countLines :: Text -> Int
countLines t
  | T.null t  = 0
  | otherwise = length (T.lines t)

streamCountLine :: Text -> Text -> Text
streamCountLine label content =
  label <> ": " <> T.pack (show (countLines content)) <> " lines ("
    <> T.pack (show (T.length content)) <> " chars)"

capturedStreamCountLine :: Text -> CapturedStream -> Text
capturedStreamCountLine label = \case
  CompleteStream content -> streamCountLine label content
  TruncatedStream h t d ->
    label <> ": " <> T.pack (show (countLines h + countLines t)) <> " captured lines ("
      <> T.pack (show (T.length h + T.length t)) <> " chars; "
      <> T.pack (show d) <> " bytes discarded)"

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

streamLines :: CapturedStream -> [Text]
streamLines = \case
  CompleteStream txt -> T.lines txt
  TruncatedStream h t _ -> T.lines h ++ T.lines t

extractCapturedDiagnosticLines :: CapturedStream -> CapturedStream -> [Text]
extractCapturedDiagnosticLines outS errS =
  take shellMaxDiagnosticLines . ordNub $
    [ capLine shellDiagnosticLineCap cleaned
    | rawLine <- streamLines errS ++ streamLines outS
    , let cleaned = T.strip rawLine
    , not (T.null cleaned)
    , isDiagnosticLine cleaned
    ]

renderCapturedStreamExcerpt :: Text -> CapturedStream -> Int -> Text
renderCapturedStreamExcerpt label stream budget = case stream of
  CompleteStream content -> renderStreamExcerpt label content budget
  TruncatedStream h t d -> renderTruncatedStreamExcerpt label h t d budget

renderTruncatedStreamExcerpt :: Text -> Text -> Text -> Int64 -> Int -> Text
renderTruncatedStreamExcerpt label headTxt tailTxt discarded budget =
  let headerLine = label <> " excerpt:\n"
      bodyBudget = max 80 (budget - T.length headerLine)
      markerReserve = 72
      avail = max 40 (bodyBudget - markerReserve)
      headBudget = (avail * 40) `div` 100
      tailBudget = avail - headBudget
      headLs = map (capLine shellExcerptLineCap) (T.lines headTxt)
      tailLs = map (capLine shellExcerptLineCap) (T.lines tailTxt)
      keptHead = takeLinesWithin headBudget (take shellHeadLines headLs)
      tailCandidates = drop (max 0 (length tailLs - shellTailLines)) tailLs
      keptTail = reverse (takeTailLinesWithin tailBudget (reverse tailCandidates))
      omittedCaptured = (length headLs - length keptHead) + (length tailLs - length keptTail)
      marker =
        "... (" <> T.pack (show discarded) <> " bytes discarded during capture"
          <> (if omittedCaptured > 0
                then "; " <> T.pack (show omittedCaptured) <> " captured lines omitted"
                else "")
          <> ") ..."
      excerptLines = keptHead ++ [marker] ++ keptTail
      body = headerLine <> T.unlines excerptLines
  in capText budget body <> "\n"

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
  spillCapturedShellOutput codeInt (CompleteStream outTxt) (CompleteStream errTxt)

spillCapturedShellOutput :: Int -> CapturedStream -> CapturedStream -> IO (Maybe FilePath)
spillCapturedShellOutput codeInt outS errS =
  writeSpill `catch` (\(_ :: IOException) -> pure Nothing)
  where
    dirFlags = defaultFileFlags { nofollow = True, nonBlock = True, cloexec = True }
    fileFlags = defaultFileFlags
      { exclusive = True
      , nofollow  = True
      , cloexec   = True
      , creat     = Just 0o600
      }

    writeSpill = do
      tmp <- getTemporaryDirectory
      uid <- getEffectiveUserID
      let dir = tmp </> ("hach-shell-logs-" <> show uid)
      Posix.createDirectory dir 0o700 `catchIOError` \e ->
        unless (isAlreadyExistsError e) (ioError e)
      now <- getCurrentTime
      pid <- getProcessID
      seqId <- nextSpillId
      let stamp = formatTime defaultTimeLocale "%Y%m%dT%H%M%S%q" now
          fileName = "shell-" <> stamp <> "-" <> show pid <> "-" <> show seqId <> ".log"
          path = dir </> fileName
          body = formatFullCapturedShellText codeInt outS errS
      bracket (openFd dir ReadOnly dirFlags) closeFd $ \dirFd -> do
        st <- getFdStatus dirFd
        unless (isDirectory st && fileOwner st == uid && fileMode st `intersectFileModes` 0o7777 == 0o700) $
          ioError (userError "Unsafe shell spill directory")
        bracket (bracketOnError (openFdAt (Just dirFd) fileName WriteOnly fileFlags) closeFd fdToHandle) hClose $ \h -> do
          hSetEncoding h utf8
          TIO.hPutStr h body
      pure (Just path)
