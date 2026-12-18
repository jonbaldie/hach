{-# LANGUAGE ScopedTypeVariables #-}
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
  , loadSessionAcpId
  , loadSessionAcpRoute
  , saveSessionAcpId
  , clearSessionAcpId
  , getLatestWorkspaceSessionId
  , currentTimestampIso8601
  , SessionDestination
  , SessionTarget(..)
  , resolveSessionTarget
  , resolveSessionLoad
  , buildSessionHistory
  , cleanHistoryForSession
  , saveRunSession
  , checkpointRunSession
  ) where

import Hach.SessionFiles (listSessionFiles, readSessionFile, withSessionDirectory, withSessionSubdirectory)
import Hach.UserData (privateChild, sessionStore)
import Crypto.Hash (Digest, SHA256, hash)
import qualified Data.ByteString.Char8 as BC
import qualified System.Posix.Files as Posix
import qualified GHC.Foreign as GHC
import GHC.IO.Encoding (getFileSystemEncoding)
import System.Posix.Types (Fd)
import Hach.Inference (InferenceConnection(icInterface), interfaceName)
import Hach.Types
import Control.Exception (Exception, IOException, bracket, bracketOnError, catch, finally, mask_, onException, throwIO, try)
import Control.Applicative (empty, (<|>))
import Control.Monad (guard, join, unless, when)
import Control.Monad.Trans.Maybe (MaybeT(..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Types as AesonTypes
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.List (isSuffixOf, sortBy)
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe)
import Data.Ord (Down(..), comparing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (getCurrentTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Numeric (showHex)
import System.Directory
  ( canonicalizePath
  , getHomeDirectory
  , createDirectoryIfMissing
  , removeFile
  , renameFile
  )
import System.FilePath ((</>), (<.>), splitDirectories, splitDrive, takeDirectory, takeFileName)
import System.IO (hClose, hPutStrLn, openBinaryTempFile, stderr)
import System.IO.Error (catchIOError, ioeGetErrorString, isDoesNotExistError, tryIOError)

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
  previous <- readStoredFile meta
  let storedInfo = previous >>= decodeMetadata (takeFileName meta)
      metadata = info { siCreatedAt = maybe (siCreatedAt info) siCreatedAt storedInfo }
  withStaged dir (Aeson.encode metadata) $ \newMeta ->
    withStaged dir jsonl $ \newTranscript ->
      case previous of
        Nothing -> publish newMeta newTranscript (removeFile meta)
        Just bytes -> withStaged dir (BSL.fromStrict bytes) $ \backup ->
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
  join <$> withSessionDirectory dir [] (loadSessionAt sid dir)

loadSessionAt :: Text -> FilePath -> Fd -> IO (Maybe (SessionInfo, [Message]))
loadSessionAt sid dir fd = do
  let name = T.unpack sid
      transcript = name <.> "jsonl"
  meta <- readSessionFile fd (name <.> "meta.json")
  history <- readSessionFile fd transcript
  case (meta, history) of
    (Nothing, Nothing) -> pure Nothing
    (Just bytes, Just jsonl) -> do
      info <- maybe (throwIO (SessionLoadError "Invalid saved session metadata.")) pure
        (decodeMetadata (name <.> "meta.json") bytes)
      let numberedLines = zip [1 :: Int ..] (BS.split 10 jsonl)
          decodeLine (lineNumber, line) = case Aeson.decodeStrict line of
            Just msg -> pure msg
            Nothing -> throwIO $ SessionLoadError
              ("Session load error: " <> (dir </> transcript) <> ": line " <> show lineNumber
                <> ": invalid message in transcript.")
      messages <- mapM decodeLine (filter (not . BS.null . snd) numberedLines)
      pure (Just (info, messages))
    _ -> throwIO (SessionLoadError "Incomplete saved session.")

decodeMetadata :: FilePath -> BS.ByteString -> Maybe SessionInfo
decodeMetadata filename bytes = do
  info <- Aeson.decodeStrict bytes
  guard (validSessionId (siId info) && T.unpack (siId info) <.> "meta.json" == filename)
  pure info

-- | List all sessions in the directory, sorted by creation date descending.
listSessions :: FilePath -> IO [SessionInfo]
listSessions dir = fromMaybe [] <$> withSessionDirectory dir [] listSessionsAt

listSessionsAt :: Fd -> IO [SessionInfo]
listSessionsAt fd = do
  entries <- listSessionFiles fd
  let readMeta name = do
        bytes <- readSessionFile fd name
        pure (bytes >>= decodeMetadata name)
  infos <- mapM readMeta (filter (".meta.json" `isSuffixOf`) entries)
  pure (sortBy (comparing (Down . siCreatedAt)) (catMaybes infos))

-- | Get the ID of the most recently created session.
getLatestSessionId :: FilePath -> IO (Maybe Text)
getLatestSessionId dir = fmap siId . listToMaybe <$> listSessions dir

-- | Format history into human-readable text suitable for LLM compaction prompt.
formatHistoryForCompaction :: [Message] -> Text
formatHistoryForCompaction = T.unlines . map formatMessageForCompaction

formatMessageForCompaction :: Message -> Text
formatMessageForCompaction = \case
  SystemMsg c -> "[System Instructions]: " <> c
  UserMsg c -> "[User]: " <> c
  GoalGuidanceMsg c -> "[Goal evaluator]: " <> c
  GoalNoticeMsg c -> "[Goal evaluator]: " <> c
  AssistantMsg mc tc -> formatAssistantCompaction mc tc
  ToolMsg cid name c -> formatToolCompaction "Tool Result" cid name c
  ToolOutcomeMsg outcome cid name c -> formatToolCompaction (toolOutcomeTag outcome) cid name c

formatAssistantCompaction :: Maybe Text -> [ToolCall] -> Text
formatAssistantCompaction mContent toolCalls = mainTxt <> toolTxt
  where
    mainTxt = maybe "[Assistant]" ("[Assistant]: " <>) mContent
    toolTxt
      | null toolCalls = ""
      | otherwise = " [Called tools: " <> T.intercalate ", " (map functionName toolCalls) <> "]"

formatToolCompaction :: Text -> Text -> Text -> Text -> Text
formatToolCompaction tag cid name content =
  "[" <> tag <> " " <> name <> " (" <> cid <> ")]: " <> T.take 300 content

toolOutcomeTag :: ToolOutcome -> Text
toolOutcomeTag = \case
  ToolOutcomeError     -> "Tool Error"
  ToolOutcomeDenied    -> "Tool Denied"
  ToolOutcomeCancelled -> "Tool Cancelled"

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

validSessionId :: Text -> Bool
validSessionId sid = not (T.null sid) && sid /= "." && sid /= ".." &&
  T.all (`notElem` ("/\\\NUL" :: String)) sid

validateSessionId :: Text -> IO ()
validateSessionId sid = unless (validSessionId sid) $ ioError (userError "Invalid session ID.")

-- The digest names this workspace for the whole run. Validate the private
-- directories at each access, including when saving after a long idle period.
data SessionDestination = SessionDestination !FilePath !(Digest SHA256)
  deriving (Eq, Show)

data WorkspaceSessions = WorkspaceSessions
  { workspacePath :: !FilePath
  , workspaceFd :: !Fd
  , destination :: !SessionDestination
  }

withWorkspace :: FilePath -> (WorkspaceSessions -> IO a) -> IO a
withWorkspace ws use = do
  path <- canonicalizePath ws
  let (root, relative) = splitDrive path
  opened <- withSessionDirectory root (splitDirectories relative) $ \fd -> do
    home <- getHomeDirectory
    encoding <- getFileSystemEncoding
    bytes <- GHC.withCStringLen encoding path BS.packCStringLen
    st <- Posix.getFdStatus fd
    let identity = show (Posix.deviceID st) <> ":" <> show (Posix.fileID st)
        key = hash (bytes <> "\NUL" <> BC.pack identity)
    use (WorkspaceSessions path fd (SessionDestination home key))
  maybe (ioError (userError "Missing workspace directory.")) pure opened

defaultSessionsDir :: FilePath -> IO FilePath
defaultSessionsDir ws = withWorkspace ws (privateSessionsDir . destination)

privateSessionsDir :: SessionDestination -> IO FilePath
privateSessionsDir (SessionDestination home key) = do
  root <- sessionStore home
  privateChild root (show key)

legacySessionsDir :: FilePath -> FilePath
legacySessionsDir ws = ws </> ".agent" </> "sessions"

findWorkspaceSession :: WorkspaceSessions -> (FilePath -> Fd -> IO (Maybe a)) -> IO (Maybe a)
findWorkspaceSession WorkspaceSessions{..} readFrom = do
  store <- try (privateSessionsDir destination)
  let legacy name = MaybeT $ join <$> withSessionSubdirectory workspaceFd [name, "sessions"]
        (readFrom (workspacePath </> name </> "sessions"))
      stored = case store of
        Right private -> MaybeT (withStoredDirectory private (readFrom private))
        Left (_ :: IOException) -> empty
  found <- runMaybeT $ stored <|> legacy ".agents" <|> legacy ".agent"
  case (found, store) of
    (Nothing, Left err) -> ioError err
    _ -> pure found

-- Private storage was just created or validated. Its disappearance is an error.
withStoredDirectory :: FilePath -> (Fd -> IO a) -> IO a
withStoredDirectory dir action = withSessionDirectory dir [] action >>=
  maybe (ioError (userError "Missing session storage directory.")) pure

readStoredFile :: FilePath -> IO (Maybe BS.ByteString)
readStoredFile path = withStoredDirectory (takeDirectory path) $ \fd ->
  readSessionFile fd (takeFileName path)

saveWorkspaceSession :: FilePath -> SessionInfo -> [Message] -> IO ()
saveWorkspaceSession ws info msgs =
  (defaultSessionsDir ws >>= \dir -> writeSession dir info msgs) `catchIOError` \err ->
    hPutStrLn stderr ("Session save error: " <> show err)

loadWorkspaceSession :: FilePath -> Text -> IO (Maybe (SessionInfo, [Message]))
loadWorkspaceSession path sid = withWorkspace path (loadById sid)

loadById :: Text -> WorkspaceSessions -> IO (Maybe (SessionInfo, [Message]))
loadById sid ws = do
  validateSessionId sid
  findWorkspaceSession ws (loadSessionAt sid)

-- Store only the active condition. Runtime counters and achieved summaries
-- belong to the current process, not a resumed session.
sidecarPath :: String -> SessionDestination -> Text -> IO FilePath
sidecarPath ext dest sid = do
  validateSessionId sid
  dir <- privateSessionsDir dest
  pure (dir </> (T.unpack sid <.> ext))

goalPath :: SessionDestination -> Text -> IO FilePath
goalPath = sidecarPath "goal.json"

acpIdPath :: SessionDestination -> Text -> IO FilePath
acpIdPath = sidecarPath "acp.json"

writeAtomicJsonSidecar :: Aeson.ToJSON a => FilePath -> String -> a -> IO ()
writeAtomicJsonSidecar path prefix value = do
  let dir = takeDirectory path
  bracketOnError (openBinaryTempFile dir prefix)
    (\(tmp, h) -> hClose h >> removeFile tmp) $ \(tmp, h) -> do
      BSL.hPut h (Aeson.encode value)
      hClose h
      renameFile tmp path

loadSessionGoal :: SessionDestination -> Text -> IO (Maybe Text)
loadSessionGoal dest sid = do
  validateSessionId sid
  try (goalPath dest sid) >>= \case
    Left (_ :: IOException) -> pure Nothing
    Right path -> readStoredFile path >>= \case
      Nothing -> pure Nothing
      Just bytes -> case Aeson.decodeStrict bytes of
        Just condition | not (T.null (T.strip condition)) && goalLength condition <= maxGoalConditionLength -> pure (Just condition)
        _ -> do
          hPutStrLn stderr "Ignoring invalid saved goal condition."
          pure Nothing

saveSessionGoal :: SessionDestination -> Text -> Maybe Text -> IO ()
saveSessionGoal dest sid active = do
  path <- goalPath dest sid
  case active of
    Nothing -> removeFile path `catchIOError` \e ->
      if isDoesNotExistError e then pure () else ioError e
    Just condition -> writeAtomicJsonSidecar path "goal.tmp" condition

loadSessionAcpId :: SessionDestination -> Text -> IO (Maybe Text)
loadSessionAcpId dest sid = fmap fst <$> loadSessionAcpRoute dest sid

-- Saved ACP IDs used to be bare strings. Those sessions predate mixed
-- routes, so their tool calls can all be identified as ACP on import.
loadSessionAcpRoute :: SessionDestination -> Text -> IO (Maybe (Text, Bool))
loadSessionAcpRoute dest sid = do
  validateSessionId sid
  try (acpIdPath dest sid) >>= \case
    Left (_ :: IOException) -> pure Nothing
    Right path -> readStoredFile path >>= \case
      Nothing -> pure Nothing
      Just bytes -> case Aeson.decodeStrict bytes >>= AesonTypes.parseMaybe parseAcpRoute of
        Just route@(acpId, _) | not (T.null (T.strip acpId)) -> pure (Just route)
        _ -> do
          hPutStrLn stderr "Ignoring invalid saved ACP session ID."
          pure Nothing
  where
    parseAcpRoute (Aeson.String acpId) = pure (acpId, False)
    parseAcpRoute value = Aeson.withObject "ACP session" (\o -> do
      acpId <- o Aeson..: "session_id"
      tagged <- o Aeson..: "tool_origins_recorded"
      pure (acpId, tagged)) value

saveSessionAcpId :: SessionDestination -> Text -> Text -> IO ()
saveSessionAcpId dest sid acpId = do
  when (T.null (T.strip acpId)) $ ioError (userError "Invalid ACP session ID.")
  path <- acpIdPath dest sid
  writeAtomicJsonSidecar path "acp.tmp" $
    Aeson.object ["session_id" Aeson..= acpId, "tool_origins_recorded" Aeson..= True]

clearSessionAcpId :: SessionDestination -> Text -> IO ()
clearSessionAcpId dest sid = do
  path <- acpIdPath dest sid
  removeFile path `catchIOError` \err ->
    unless (isDoesNotExistError err) (ioError err)

-- | Get ID of the most recently created session in the workspace.
getLatestWorkspaceSessionId :: FilePath -> IO (Maybe Text)
getLatestWorkspaceSessionId path = withWorkspace path latestSessionId

latestSessionId :: WorkspaceSessions -> IO (Maybe Text)
latestSessionId ws = findWorkspaceSession ws $ \_ fd ->
  fmap siId . listToMaybe <$> listSessionsAt fd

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

-- | Select history and its private destination using one open workspace.
resolveSessionLoad
  :: FilePath
  -> SessionTarget
  -> IO (Either String (SessionDestination, Maybe (SessionInfo, [Message])))
resolveSessionLoad workspace target =
  (Right <$> withWorkspace workspace start)
    `catch` (\(SessionLoadError err) -> pure (Left err))
    `catchIOError` (const (pure (Left "Cannot access private session storage.")))
  where
    start ws = do
      loaded <- case target of
        SessionNone -> pure Nothing
        SessionContinue -> latestSessionId ws >>= \case
          Nothing -> missing "No stored session found in workspace."
          Just sid -> requireSession ws sid ("No stored session found in workspace (failed to load " <> T.unpack sid <> ").")
        SessionSpecific sid -> requireSession ws sid ("No stored session found for session ID: " <> T.unpack sid)
      when (isJust loaded) $ try (privateSessionsDir (destination ws)) >>= \case
        Left (err :: IOException) -> hPutStrLn stderr $
          "Warning: private session storage is unavailable (" <> ioeGetErrorString err
            <> "); resuming a workspace copy that may be older than your latest session."
        Right _ -> pure ()
      pure (destination ws, loaded)
    requireSession ws sid err = loadById sid ws >>= maybe (missing err) (pure . Just)
    missing = throwIO . SessionLoadError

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
isToolMsg ToolMsg{}        = True
isToolMsg ToolOutcomeMsg{} = True
isToolMsg _                = False

toolMsgCallId :: Message -> Maybe Text
toolMsgCallId (ToolMsg cid _ _)          = Just cid
toolMsgCallId (ToolOutcomeMsg _ cid _ _) = Just cid
toolMsgCallId _                          = Nothing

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
              gotIds = catMaybes (map toolMsgCallId tools)
              wantIds = map callId calls
          in if gotIds == wantIds
               then AssistantMsg content calls : tools ++ go afterTools
               else AssistantMsg content [] : go rest
    go (m : rest) | isToolMsg m = go rest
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

-- | Persist agent dialogue, billed spend, or an active goal.
saveRunSession, checkpointRunSession
  :: SessionDestination
  -> Text
  -> InferenceConnection
  -> Text
  -> Maybe SessionInfo
  -> Double          -- ^ reported spend of this run, in USD
  -> Maybe SessionTokenUsage
  -> [Message]
  -> IO Bool
saveRunSession dest sid connection model previous spend displayedUsage history =
  checkpointRunSession dest sid connection model previous spend displayedUsage history `catchIOError` \err -> do
    hPutStrLn stderr ("Session save error: " <> show err)
    pure False

hasSavedGoalFile :: FilePath -> IO Bool
hasSavedGoalFile path = tryIOError (Posix.getSymbolicLinkStatus path) >>= \case
  Left e
    | isDoesNotExistError e -> pure False
    | otherwise -> ioError e
  Right st
    | Posix.isRegularFile st && Posix.linkCount st == 1 -> pure True
    | otherwise -> ioError (userError "Unsafe saved goal file.")

checkpointRunSession dest activeSid connection model mPrevInfo runSpendUsd displayedUsage finalHistory = do
  let cleanHistory = cleanHistoryForSession finalHistory
      totalTurns = length [() | AssistantMsg _ _ <- cleanHistory]
      totalCost = maybe 0.0 siCostUsd mPrevInfo + runSpendUsd
  path <- goalPath dest activeSid
  active <- hasSavedGoalFile path
  if totalTurns > 0 || totalCost /= 0 || active
    then do
      timestamp <- maybe currentTimestampIso8601 (pure . siCreatedAt) mPrevInfo
      let sessionInfo = SessionInfo
            { siId        = activeSid
            , siCreatedAt = timestamp
            , siModel     = model
            , siTurns     = totalTurns
            , siCostUsd   = totalCost
            , siProvider  = Just (interfaceName (icInterface connection))
            , siDisplayedUsage = displayedUsage
            }
      writeSession (takeDirectory path) sessionInfo cleanHistory
      pure True
    else pure False

