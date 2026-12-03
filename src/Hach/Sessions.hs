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

import Hach.Inference (InferenceConnection(icInterface), interfaceName)
import Hach.Types
import Control.Exception (Exception, SomeException, bracket, bracketOnError, catch, finally, mask_, onException, throwIO, try)
import Control.Monad (when)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.List (sortBy)
import Data.Maybe (catMaybes)
import Data.Ord (Down(..), comparing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (getCurrentTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Numeric (showHex)
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  , removeFile
  , renameFile
  )
import System.FilePath ((</>), (<.>), takeFileName)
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
      previous <- tryIOError (BS.readFile meta)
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
      when (not (isDoesNotExistError err)) $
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
  let sidStr = T.unpack sid
      metaFile = dir </> (sidStr <.> "meta.json")
      jsonlFile = dir </> (sidStr <.> "jsonl")
  metaOk <- doesFileExist metaFile
  jsonlOk <- doesFileExist jsonlFile
  if not (metaOk && jsonlOk)
    then pure Nothing
    else do
      metaBytes <- BS.readFile metaFile
      jsonlBytes <- BS.readFile jsonlFile
      case Aeson.decodeStrict metaBytes of
        Nothing -> pure Nothing
        Just info -> do
          let numberedLines = zip [1 :: Int ..] (BS.split 10 jsonlBytes)
              decodeLine (lineNumber, bytes) = case Aeson.decodeStrict bytes of
                Just msg -> pure msg
                Nothing -> throwIO $ SessionLoadError
                  ("Session load error: " <> jsonlFile <> ": line " <> show lineNumber
                    <> ": invalid message in transcript.")
          parsedMsgs <- mapM decodeLine (filter (not . BS.null . snd) numberedLines)
          pure (Just (info, parsedMsgs))

-- | List all sessions in the directory, sorted by creation date descending.
listSessions :: FilePath -> IO [SessionInfo]
listSessions dir = do
  exists <- doesDirectoryExist dir
  if not exists
    then pure []
    else do
      entriesRes <- try (listDirectory dir) :: IO (Either SomeException [FilePath])
      case entriesRes of
        Left _ -> pure []
        Right entries -> do
          let metaFiles = [ dir </> e | e <- entries, ".meta.json" `T.isSuffixOf` T.pack e ]
          infos <- mapM readMeta metaFiles
          pure (sortBy (comparing (Down . siCreatedAt)) (catMaybes infos))
  where
    readMeta fp = do
      res <- try (BS.readFile fp) :: IO (Either SomeException BS.ByteString)
      case res of
        Left _      -> pure Nothing
        Right bytes -> pure (Aeson.decodeStrict bytes)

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

-- | Default sessions directory inside a workspace root.
defaultSessionsDir :: FilePath -> FilePath
defaultSessionsDir ws = ws </> ".agents" </> "sessions"

-- | Legacy sessions directory used by earlier versions.
legacySessionsDir :: FilePath -> FilePath
legacySessionsDir ws = ws </> ".agent" </> "sessions"

-- | Save session to workspace default sessions directory.
saveWorkspaceSession :: FilePath -> SessionInfo -> [Message] -> IO ()
saveWorkspaceSession ws sinfo msgs =
  saveSession (defaultSessionsDir ws) sinfo msgs

-- | Load session from workspace, checking canonical .agents and falling back to legacy .agent.
loadWorkspaceSession :: FilePath -> Text -> IO (Maybe (SessionInfo, [Message]))
loadWorkspaceSession ws sid = do
  mRes <- loadSession (defaultSessionsDir ws) sid
  case mRes of
    Just _  -> pure mRes
    Nothing -> loadSession (legacySessionsDir ws) sid

-- Store only the active condition. Runtime counters and achieved summaries
-- belong to the current process, not a resumed session.
goalPath :: FilePath -> Text -> IO FilePath
goalPath ws sid
  | T.null sid || takeFileName name /= name = ioError (userError "Invalid goal session ID")
  | otherwise = pure (defaultSessionsDir ws </> (name <.> "goal.json"))
  where name = T.unpack sid

loadSessionGoal :: FilePath -> Text -> IO (Maybe Text)
loadSessionGoal ws sid = do
  path <- goalPath ws sid
  exists <- doesFileExist path
  if not exists then pure Nothing else do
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
      let dir = defaultSessionsDir ws
      createDirectoryIfMissing True dir
      bracketOnError (openBinaryTempFile dir "goal.tmp")
        (\(tmp, h) -> hClose h >> removeFile tmp) $ \(tmp, h) -> do
          BSL.hPut h (Aeson.encode condition)
          hClose h
          renameFile tmp path

-- | Get ID of the most recently created session in the workspace.
getLatestWorkspaceSessionId :: FilePath -> IO (Maybe Text)
getLatestWorkspaceSessionId ws = do
  mLatest <- getLatestSessionId (defaultSessionsDir ws)
  case mLatest of
    Just sid -> pure (Just sid)
    Nothing  -> getLatestSessionId (legacySessionsDir ws)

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
  resolve target `catch` \(SessionLoadError err) -> pure (Left err)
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

-- | Persist agent dialogue or billed spend to the workspace session directory,
-- adding the run's reported spend to the session's saved cost. Interrupted-only
-- sessions may have empty history, but must not lose their incurred spend.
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
  when (totalTurns > 0 || totalCost /= 0 || active) $ do
    timestamp <- currentTimestampIso8601
    let sessionInfo = SessionInfo
          { siId        = activeSid
          , siCreatedAt = timestamp
          , siModel     = model
          , siTurns     = totalTurns
          , siCostUsd   = totalCost
          , siProvider  = Just (interfaceName (icInterface connection))
          }
    writeSession (defaultSessionsDir workspace) sessionInfo cleanHistory

