{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.Sessions
  ( saveSession
  , loadSession
  , listSessions
  , getLatestSessionId
  , makeCompactedHistory
  , formatHistoryForCompaction
  , compactionSystemPrompt
  , generateSessionId
  , defaultSessionsDir
  , legacySessionsDir
  , saveWorkspaceSession
  , loadWorkspaceSession
  , loadSessionGoal
  , saveSessionGoal
  , getLatestWorkspaceSessionId
  , currentTimestampIso8601
  , SessionTarget(..)
  , resolveSessionTarget
  , resolveSessionLoad
  , buildSessionHistory
  , saveRunSession
  , checkpointRunSession
  ) where

import Hach.UserData (privateChild, sessionStore)
import Crypto.Hash (Digest, SHA256, hash)
import qualified Data.ByteString.Char8 as BC
import qualified System.Posix.Files as Posix
import qualified GHC.Foreign as GHC
import GHC.IO.Encoding (getFileSystemEncoding)
import System.Posix.Files (getSymbolicLinkStatus, isRegularFile, linkCount)
import Hach.Inference (InferenceConnection(icInterface), InferenceInterface(InterfaceChatGPT), interfaceName)
import Hach.Types
import Control.Exception (Exception, bracket, bracketOnError, catch, finally, mask_, onException, throwIO)
import Control.Monad (unless, when)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.List (sortBy)
import Data.Ord (Down(..), comparing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (getCurrentTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Numeric (showHex)
import System.Directory
  ( canonicalizePath
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  , removeFile
  , renameFile
  )
import System.FilePath ((</>), (<.>), takeDirectory, takeFileName)
import System.IO (hClose, hPutStrLn, openBinaryTempFile, stderr)
import System.IO.Error (catchIOError, isDoesNotExistError, tryIOError)

-- | Best-effort interpreter save. Run checkpoints use the throwing writer below.
saveSession :: FilePath -> SessionInfo -> [Message] -> IO ()
saveSession dir info msgs = writeSession dir info msgs `catchIOError` \err ->
  hPutStrLn stderr ("Session save error: " <> show err)

-- Stage both files before publishing either. With one writer, a failed
-- second rename restores the old metadata, assuming the filesystem still
-- permits rollback. Readers can see a mixed pair between renames; the pair
-- is not crash-atomic and successful return does not imply an fsync.
writeSession :: FilePath -> SessionInfo -> [Message] -> IO ()
writeSession dir info msgs = do
  validateSessionId (siId info)
  createDirectoryIfMissing True dir
  let base = dir </> T.unpack (siId info)
      meta = base <.> "meta.json"
      transcript = base <.> "jsonl"
      jsonl = BSL.intercalate "\n" (map Aeson.encode msgs) <> "\n"
      publish newMeta newTranscript rollback = mask_ $ do
        renameFile newMeta meta
        renameFile newTranscript transcript `onException` rollback
  withStaged dir (Aeson.encode info) $ \newMeta ->
    withStaged dir jsonl $ \newTranscript -> do
      previous <- tryIOError (checkSessionFile meta >> BS.readFile meta)
      case previous of
        Left err | isDoesNotExistError err -> publish newMeta newTranscript (removeFile meta)
                 | otherwise -> ioError err
        Right bytes -> withStaged dir (BSL.fromStrict bytes) $ \backup ->
          publish newMeta newTranscript (renameFile backup meta)

withStaged :: FilePath -> BSL.ByteString -> (FilePath -> IO a) -> IO a
withStaged dir bytes use = bracket (openBinaryTempFile dir "session.tmp") cleanup $ \(path, h) -> do
  BSL.hPut h bytes
  hClose h
  use path
  where
    cleanup (path, h) = hClose h `finally` removeTemp path
    removeTemp path = removeFile path `catchIOError` \err ->
      unless (isDoesNotExistError err) $
        hPutStrLn stderr ("Session temp cleanup error: " <> show err)

-- | A selected transcript is not an absent session. Keep this failure distinct
-- so workspace lookup cannot fall back to an older, legacy copy.
newtype SessionLoadError = SessionLoadError String
  deriving (Show)

instance Exception SessionLoadError

-- | Load session metadata and transcript messages from the sessions directory.
-- Reject the entire transcript before exposing any history if a nonempty line
-- cannot decode. Diagnostics deliberately omit both content and decoder errors,
-- which may contain private messages.
loadSession :: FilePath -> Text -> IO (Maybe (SessionInfo, [Message]))
loadSession dir sid = do
  validateSessionId sid
  let sidStr = T.unpack sid
      metaFile = dir </> (sidStr <.> "meta.json")
      jsonlFile = dir </> (sidStr <.> "jsonl")
  metaOk <- doesFileExist metaFile
  jsonlOk <- doesFileExist jsonlFile
  when (metaOk /= jsonlOk) $ throwIO (SessionLoadError "Incomplete saved session.")
  if not (metaOk && jsonlOk)
    then pure Nothing
    else do
      mapM_ checkSessionFile [metaFile, jsonlFile]
      metaBytes <- BS.readFile metaFile
      jsonlBytes <- BS.readFile jsonlFile
      case Aeson.decodeStrict metaBytes of
        Just info | siId info == sid -> do
          let numberedLines = zip [1 :: Int ..] (BS.split 10 jsonlBytes)
              decodeLine (lineNumber, bytes) = case Aeson.decodeStrict bytes of
                Just msg -> pure msg
                Nothing -> throwIO $ SessionLoadError
                  ("Session load error: " <> jsonlFile <> ": line " <> show lineNumber
                    <> ": invalid message in transcript.")
          parsedMsgs <- mapM decodeLine (filter (not . BS.null . snd) numberedLines)
          pure (Just (info, parsedMsgs))
        _ -> throwIO (SessionLoadError "Invalid saved session metadata.")

-- | List all sessions in the directory, sorted by creation date descending.
listSessions :: FilePath -> IO [SessionInfo]
listSessions dir = do
  exists <- doesDirectoryExist dir
  if not exists
    then pure []
    else do
      entries <- listDirectory dir
      let metaFiles = [ dir </> e | e <- entries, ".meta.json" `T.isSuffixOf` T.pack e ]
      infos <- mapM readMeta metaFiles
      pure (sortBy (comparing (Down . siCreatedAt)) infos)
  where
    readMeta fp = do
      checkSessionFile fp
      bytes <- BS.readFile fp
      case Aeson.decodeStrict bytes of
        Just info | T.unpack (siId info) <.> "meta.json" == takeFileName fp -> pure info
        _ -> throwIO (SessionLoadError "Invalid saved session metadata.")

-- | Get the ID of the most recently created session.
getLatestSessionId :: FilePath -> IO (Maybe Text)
getLatestSessionId dir = do
  sessions <- listSessions dir
  pure $ case sessions of
    (latest : _) -> Just (siId latest)
    []           -> Nothing

-- | Format history into human-readable text suitable for LLM compaction prompt.
formatHistoryForCompaction :: [Message] -> Text
formatHistoryForCompaction = T.unlines . map msgText
  where
    msgText = \case
      SystemMsg c        -> "[System Instructions]: " <> c
      UserMsg c          -> "[User]: " <> c
      GoalGuidanceMsg c  -> "[Goal evaluator]: " <> c
      GoalNoticeMsg c    -> "[Goal evaluator]: " <> c
      AssistantMsg mc tc ->
        let mainTxt = case mc of
              Just c  -> "[Assistant]: " <> c
              Nothing -> "[Assistant]"
            toolTxt = if null tc then "" else " [Called tools: " <> T.intercalate ", " (map functionName tc) <> "]"
        in mainTxt <> toolTxt
      ToolMsg cid name c -> "[Tool Result " <> name <> " (" <> cid <> ")]: " <> T.take 300 c

-- | System prompt for LLM-based context compaction.
compactionSystemPrompt :: Text
compactionSystemPrompt =
  "You are an expert context summarizer. Provide a concise, dense, and structured summary " <>
  "of the conversation history below. Retain key facts, user requests, files read or edited, " <>
  "important tool outputs, architectural decisions, and open tasks. " <>
  "Do not include conversational filler."

-- | Build compacted conversation history replacing old turns with a structured summary message.
makeCompactedHistory :: Maybe Text -> Text -> [Message]
makeCompactedHistory mSysPrompt summary =
  let sysMsg = maybe [] (\s -> [SystemMsg s]) mSysPrompt
      summaryMsg = UserMsg ("[Context summary of earlier turns]:\n" <> summary)
  in sysMsg ++ [summaryMsg]


-- | Generate a unique session identifier.
generateSessionId :: IO Text
generateSessionId = do
  posix <- getPOSIXTime
  let nanos = round (posix * 1000000) :: Integer
      hex = showHex nanos ""
  pure ("sess-" <> T.pack hex)

validateSessionId :: Text -> IO ()
validateSessionId sid = unless (not (T.null sid) && sid /= "." && sid /= ".." &&
    T.all (`notElem` ("/\\\NUL" :: String)) sid) $ throwIO (SessionLoadError "Invalid session ID.")

checkSessionFile :: FilePath -> IO ()
checkSessionFile path = do
  st <- getSymbolicLinkStatus path
  unless (isRegularFile st && linkCount st == 1) $ throwIO (SessionLoadError "Unsafe saved session file.")

defaultSessionsDir :: FilePath -> IO FilePath
defaultSessionsDir ws = do
  workspace <- canonicalizePath ws
  root <- sessionStore
  encoding <- getFileSystemEncoding
  bytes <- GHC.withCStringLen encoding workspace BS.packCStringLen
  st <- Posix.getFileStatus workspace
  let identity = show (Posix.deviceID st) <> ":" <> show (Posix.fileID st)
  privateChild root (show (hash (bytes <> "\NUL" <> BC.pack identity) :: Digest SHA256))

legacySessionsDir :: FilePath -> FilePath
legacySessionsDir ws = ws </> ".agent" </> "sessions"

-- Never follow a repository's legacy directory links into another project's store.
findWorkspaceSession :: FilePath -> (FilePath -> IO (Maybe a)) -> IO (Maybe a)
findWorkspaceSession ws readFrom = do
  dir <- defaultSessionsDir ws
  workspace <- canonicalizePath ws
  let legacy = [workspace </> ".agents" </> "sessions", legacySessionsDir workspace]
      tryLegacy [] = pure Nothing
      tryLegacy (p:ps) = do
        actual <- canonicalizePath p
        if actual /= p then tryLegacy ps else readFrom p >>= maybe (tryLegacy ps) (pure . Just)
  readFrom dir >>= maybe (tryLegacy legacy) (pure . Just)

saveWorkspaceSession :: FilePath -> SessionInfo -> [Message] -> IO ()
saveWorkspaceSession ws info msgs =
  (defaultSessionsDir ws >>= \dir -> writeSession dir info msgs) `catchIOError` \err ->
    hPutStrLn stderr ("Session save error: " <> show err)

loadWorkspaceSession :: FilePath -> Text -> IO (Maybe (SessionInfo, [Message]))
loadWorkspaceSession ws sid = findWorkspaceSession ws (`loadSession` sid)

-- Store only the active condition. Runtime counters and achieved summaries
-- belong to the current process, not a resumed session.
goalPath :: FilePath -> Text -> IO FilePath
goalPath ws sid = do
  validateSessionId sid
  dir <- defaultSessionsDir ws
  pure (dir </> (T.unpack sid <.> "goal.json"))

loadSessionGoal :: FilePath -> Text -> IO (Maybe Text)
loadSessionGoal ws sid = do
  path <- goalPath ws sid
  exists <- doesFileExist path
  if not exists then pure Nothing else do
    checkSessionFile path
    bytes <- BS.readFile path
    case Aeson.decodeStrict bytes of
      Just condition | not (T.null (T.strip condition)) && goalLength condition <= maxGoalConditionLength -> pure (Just condition)
      _ -> do
        hPutStrLn stderr "Ignoring invalid saved goal condition."
        pure Nothing

saveSessionGoal :: FilePath -> Text -> Maybe Text -> IO ()
saveSessionGoal ws sid active = do
  path <- goalPath ws sid
  case active of
    Nothing -> removeFile path `catchIOError` \e ->
      if isDoesNotExistError e then pure () else ioError e
    Just condition -> do
      let dir = takeDirectory path
      bracketOnError (openBinaryTempFile dir "goal.tmp")
        (\(tmp, h) -> hClose h >> removeFile tmp) $ \(tmp, h) -> do
          BSL.hPut h (Aeson.encode condition)
          hClose h
          renameFile tmp path

-- | Get ID of the most recently created session in the workspace.
getLatestWorkspaceSessionId :: FilePath -> IO (Maybe Text)
getLatestWorkspaceSessionId ws = findWorkspaceSession ws getLatestSessionId

-- | ISO-8601 formatted current timestamp.
currentTimestampIso8601 :: IO Text
currentTimestampIso8601 = do
  t <- getCurrentTime
  pure (T.pack (iso8601Show t))

-- | Session target parsed from CLI flags.
data SessionTarget
  = SessionNone
  | SessionContinue
  | SessionSpecific !Text
  deriving (Show, Eq)

-- | Determine session target from CLI continuation/resume flags.
resolveSessionTarget :: Bool -> Bool -> Maybe Text -> SessionTarget
resolveSessionTarget optContinue optResume optSessionId =
  case optSessionId of
    Just sid -> SessionSpecific sid
    Nothing
      | optContinue || optResume -> SessionContinue
      | otherwise                -> SessionNone

-- | Resolve and load session from workspace according to session target.
resolveSessionLoad
  :: FilePath
  -> SessionTarget
  -> IO (Either String (Maybe (SessionInfo, [Message])))
resolveSessionLoad workspace target =
  (resolve target `catch` \(SessionLoadError err) -> pure (Left err))
    `catchIOError` (const (pure (Left "Cannot access private session storage.")))
  where
  resolve = \case
    SessionNone -> pure (Right Nothing)
    SessionContinue -> do
      mLatestId <- getLatestWorkspaceSessionId workspace
      case mLatestId of
        Nothing -> pure (Left "No stored session found in workspace.")
        Just sid -> do
          mSession <- loadWorkspaceSession workspace sid
          case mSession of
            Just sess -> pure (Right (Just sess))
            Nothing   -> pure (Left ("No stored session found in workspace (failed to load " <> T.unpack sid <> ")."))
    SessionSpecific sid -> do
      mSession <- loadWorkspaceSession workspace sid
      case mSession of
        Just sess -> pure (Right (Just sess))
        Nothing   -> pure (Left ("No stored session found for session ID: " <> T.unpack sid))

isSystemMsg :: Message -> Bool
isSystemMsg (SystemMsg _) = True
isSystemMsg _             = False

-- | Drop trailing unanswered user prompts so history ends on an assistant
-- or tool turn. Matching tool results are kept.
dropTrailingUnansweredUser :: [Message] -> [Message]
dropTrailingUnansweredUser = reverse . dropWhile isUserMsg . reverse
  where
    isUserMsg UserMsg{} = True
    isUserMsg _ = False

isToolMsg :: Message -> Bool
isToolMsg ToolMsg{} = True
isToolMsg _         = False

-- | Strip assistant tool_calls that have no matching tool results, and drop
-- orphan tool messages, so the sequence is OpenAI-compatible.
closeUnresolvedToolCalls :: [Message] -> [Message]
closeUnresolvedToolCalls = go
  where
    go [] = []
    go (AssistantMsg content calls : rest)
      | null calls = AssistantMsg content [] : go rest
      | otherwise =
          let (tools, afterTools) = span isToolMsg rest
              gotIds = [cid | ToolMsg cid _ _ <- tools]
              wantIds = map callId calls
          in if gotIds == wantIds
               then AssistantMsg content calls : tools ++ go afterTools
               else AssistantMsg content [] : go rest
    go (ToolMsg{} : rest) = go rest
    go (m : rest) = m : go rest

cleanHistoryForSession :: [Message] -> [Message]
cleanHistoryForSession = closeUnresolvedToolCalls . dropTrailingUnansweredUser

-- | Build initial conversation history for a new or resumed session.
-- Preserves prior dialogue messages while ensuring the current system prompt is at the head.
buildSessionHistory :: Text -> Maybe [Message] -> Text -> [Message]
buildSessionHistory sysPrompt mPriorHistory prompt =
  let priorDialogue = case mPriorHistory of
        Nothing   -> []
        Just msgs -> cleanHistoryForSession (filter (not . isSystemMsg) msgs)
  in SystemMsg sysPrompt : priorDialogue ++ [UserMsg prompt]

-- | Persist agent dialogue, billed spend, or a ChatGPT plan selection so a
-- failed first request can resume with the same provider and model.
saveRunSession, checkpointRunSession
  :: FilePath
  -> Text
  -> InferenceConnection
  -> Text
  -> Maybe SessionInfo
  -> Double          -- ^ reported spend of this run, in USD
  -> [Message]
  -> IO ()
saveRunSession workspace sid connection model previous spend history =
  checkpointRunSession workspace sid connection model previous spend history `catchIOError` \err ->
    hPutStrLn stderr ("Session save error: " <> show err)

checkpointRunSession workspace activeSid connection model mPrevInfo runSpendUsd finalHistory = do
  let cleanHistory = cleanHistoryForSession finalHistory
      totalTurns = length [() | AssistantMsg _ _ <- cleanHistory]
      totalCost = maybe 0.0 siCostUsd mPrevInfo + runSpendUsd
  path <- goalPath workspace activeSid
  active <- doesFileExist path
  when (icInterface connection == InterfaceChatGPT || totalTurns > 0 || totalCost /= 0 || active) $ do
    timestamp <- currentTimestampIso8601
    let sessionInfo = SessionInfo
          { siId        = activeSid
          , siCreatedAt = timestamp
          , siModel     = model
          , siTurns     = totalTurns
          , siCostUsd   = totalCost
          , siProvider  = Just (interfaceName (icInterface connection))
          }
    writeSession (takeDirectory path) sessionInfo cleanHistory

