{-# LANGUAGE ForeignFunctionInterface #-}

module Hach.Update (updateHach) where

import Control.Exception (IOException, bracket, catch, displayException)
import Control.Monad (unless, when)
import Crypto.Hash (Context, Digest, SHA256, hashFinalize, hashInit, hashUpdate)
import Data.Aeson (FromJSON(..), decodeStrict', withObject, (.:))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Data.Char (isDigit)
import Data.List (stripPrefix)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Version (showVersion)
import Foreign.C.Types (CInt(..))
import Hach.HTTP (tryNewHTTPManager)
import Hach.Version (userAgent)
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types (hAccept, hLocation, hUserAgent, statusCode)
import qualified Paths_hach as Paths
import System.Directory (canonicalizePath, removePathForcibly, renameFile)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode(..))
import System.FilePath ((</>), joinPath, splitDirectories, takeDirectory)
import System.Info (arch, os)
import System.IO (IOMode(WriteMode), withBinaryFile)
import System.IO.Error (ioeGetErrorString, isUserError)
import System.Posix.Files
  ( FileStatus, deviceID, fileID, fileMode, fileOwner, getFdStatus
  , getSymbolicLinkStatus, intersectFileModes, isRegularFile, setFileMode
  )
import System.Posix.IO (OpenMode(ReadOnly), closeFd, cloexec, defaultFileFlags, nofollow, openFd)
import System.Posix.Temp (mkdtemp)
import System.Posix.Types (Fd(..))
import System.Posix.User (getEffectiveUserID)
import System.Process
  ( CreateProcess(..), StdStream(NoStream, UseHandle), proc
  , readProcessWithExitCode, waitForProcess, withCreateProcess
  )
import System.Timeout (timeout)
import Text.Read (readMaybe)

newtype ReleaseVersion = ReleaseVersion (Integer, Integer, Integer, Integer)
  deriving (Eq, Ord)

data Release = Release
  { releaseTag :: !Text
  , releaseVersion :: !ReleaseVersion
  }

instance FromJSON Release where
  parseJSON = withObject "GitHub release" $ \object -> do
    tag <- object .: "tag_name"
    draft <- object .: "draft"
    prerelease <- object .: "prerelease"
    case T.stripPrefix "v" tag >>= parseVersion of
      Just version | not draft && not prerelease -> pure (Release tag version)
      _ -> fail "Expected a published stable Hach release."

parseVersion :: Text -> Maybe ReleaseVersion
parseVersion raw = case T.splitOn "." raw of
  [major, minor, patch] -> numbers major minor patch "0"
  [major, minor, patch, revision] -> numbers major minor patch revision
  _ -> Nothing
  where
    numbers major minor patch revision =
      ReleaseVersion <$> ((,,,) <$> number major <*> number minor <*> number patch <*> number revision)
    number part
      | T.length part > 12 || T.any (not . isDigit) part = Nothing
      | otherwise = readMaybe (T.unpack part)

data Platform = DarwinArm64 | DarwinAmd64 | LinuxAmd64

platform :: Maybe Platform
platform = case (os, arch) of
  ("darwin", "aarch64") -> Just DarwinArm64
  ("darwin", "x86_64") -> Just DarwinAmd64
  ("linux", "x86_64") -> Just LinuxAmd64
  _ -> Nothing

archiveName :: Release -> Platform -> Text
archiveName release target = "hach_" <> T.drop 1 (releaseTag release) <> "_" <> suffix <> ".tar.gz"
  where
    suffix = case target of
      DarwinArm64 -> "darwin_arm64"
      DarwinAmd64 -> "darwin_amd64"
      LinuxAmd64 -> "linux_amd64"

updateHach :: IO (Either Text Text)
updateHach = (Right <$> update) `catch` \(err :: IOException) -> do
    let reason = if isUserError err then ioeGetErrorString err else displayException err
    pure (Left ("Could not update Hach. " <> T.pack reason))
  where
    update = do
      target <- getExecutablePath >>= canonicalizePath
      original <- getSymbolicLinkStatus target
      let current = T.pack (showVersion Paths.version)
      installed <- maybe (fail "Invalid installed Hach version.") pure (parseVersion current)
      manager <- tryNewHTTPManager tlsManagerSettings >>= either (fail . T.unpack) pure
      release <- latestRelease manager
      if releaseVersion release <= installed
        then pure ("Hach " <> current <> " is up to date.")
        else do
          updated <- case homebrewPrefix target of
            Just prefix -> upgradeHomebrew prefix release
            Nothing -> case platform of
              Nothing -> fail "This platform has no published Hach binary."
              Just supported -> do
                replaceStandalone manager release supported target original installed
                pure (T.drop 1 (releaseTag release))
          pure ("Updated Hach to " <> updated <> ".")

latestRelease :: HTTP.Manager -> IO Release
latestRelease manager = do
  bytes <- smallDownload manager "https://api.github.com/repos/jonbaldie/hach/releases/latest"
  maybe (fail "GitHub did not return a valid stable Hach release.") pure (decodeStrict' bytes)

homebrewPrefix :: FilePath -> Maybe FilePath
homebrewPrefix target = do
  afterBin <- stripPrefix ["hach", "bin"] (reverse (splitDirectories target))
  afterVersion <- case afterBin of
    _version : rest -> Just rest
    [] -> Nothing
  prefix <- stripPrefix ["hach", "Cellar"] afterVersion
  if null prefix then Nothing else Just (joinPath (reverse prefix))

upgradeHomebrew :: FilePath -> Release -> IO Text
upgradeHomebrew prefix release = do
  let brew = prefix </> "bin" </> "brew"
      run args = withCreateProcess (proc brew args) { cwd = Just prefix } $ \_ _ _ process ->
        waitForProcess process >>= \code ->
          unless (code == ExitSuccess) (fail ("Homebrew failed to " <> unwords args <> "."))
  run ["update"]
  run ["upgrade", "jonbaldie/tap/hach"]
  (version, found) <- executableVersion (prefix </> "opt" </> "hach" </> "bin" </> "hach")
  unless (found >= releaseVersion release) (fail "The Homebrew formula has not caught up with the latest GitHub release.")
  pure version

replaceStandalone :: HTTP.Manager -> Release -> Platform -> FilePath -> FileStatus -> ReleaseVersion -> IO ()
replaceStandalone manager release supported target original installed = do
  uid <- getEffectiveUserID
  unless (isRegularFile original && fileOwner original == uid)
    (fail "The running executable must be a regular file owned by you.")
  let parent = takeDirectory target
      asset = archiveName release supported
      assetUrl name = "https://github.com/jonbaldie/hach/releases/download/" <> releaseTag release <> "/" <> name
  bracket (mkdtemp (parent </> ".hach-update-")) removePathForcibly $ \staging -> do
    manifest <- smallDownload manager (assetUrl "checksums.txt")
    expected <- maybe (fail "The release manifest has no valid checksum for this platform.") pure
      (archiveChecksum asset manifest)
    let archive = staging </> "release.tar.gz"
        replacement = staging </> "hach"
    actual <- withBinaryFile archive WriteMode $ \output ->
      withDownload manager (assetUrl asset) $ \reader ->
        streamDownload (256 * 1024 * 1024) reader (BS.hPut output)
    unless (actual == expected) (fail "The update archive checksum does not match the release manifest.")
    extractExecutable archive replacement
    setFileMode replacement (fileMode original `intersectFileModes` 0o777)
    (_, version) <- executableVersion replacement
    unless (version == releaseVersion release) (fail "The update archive contains an unexpected Hach version.")
    replaceBinary target original installed replacement

replaceBinary :: FilePath -> FileStatus -> ReleaseVersion -> FilePath -> IO ()
replaceBinary target original installed replacement =
  bracket (openFd target ReadOnly defaultFileFlags { nofollow = True, cloexec = True }) closeFd $ \fd@(Fd descriptor) -> do
    locked <- flock descriptor 6 -- LOCK_EX | LOCK_NB
    unless (locked == 0) (fail "Another Hach update may be running. Try again shortly.")
    opened <- getFdStatus fd
    unless (matches original opened) changed
    (_, version) <- executableVersion target
    current <- getSymbolicLinkStatus target
    unless (version == installed && matches opened current) changed
    renameFile replacement target
  where
    matches a b = deviceID a == deviceID b && fileID a == fileID b
    changed = fail "The running executable changed during the update. Run hach update again."

foreign import ccall unsafe "flock" flock :: CInt -> CInt -> IO CInt

extractExecutable :: FilePath -> FilePath -> IO ()
extractExecutable archive output = withBinaryFile output WriteMode $ \handle -> do
  let tar = (proc "/usr/bin/tar" ["-xOzf", archive, "hach"])
        { std_in = NoStream, std_out = UseHandle handle }
  withCreateProcess tar $ \_ _ _ process ->
    waitForProcess process >>= \code ->
      unless (code == ExitSuccess) (fail "Could not extract hach from the verified archive.")

executableVersion :: FilePath -> IO (Text, ReleaseVersion)
executableVersion executable = do
  result <- timeout 15000000 (readProcessWithExitCode executable ["--version"] "")
  case result of
    Just (ExitSuccess, output, _) | ["hach", raw] <- words output
      , let versionText = T.pack raw
      , Just version <- parseVersion versionText -> pure (versionText, version)
    _ -> fail "Could not verify the executable's Hach version."

archiveChecksum :: Text -> BS.ByteString -> Maybe BS.ByteString
archiveChecksum asset manifest = case
  [ digest | [digest, name] <- map BSC.words (BSC.lines manifest), name == expectedName ] of
  [digest] | BS.length digest == 64 && BSC.all hexadecimal digest -> Just digest
  _ -> Nothing
  where
    expectedName = BSC.pack (T.unpack asset)
    hexadecimal c = isDigit c || (c >= 'a' && c <= 'f')

smallDownload :: HTTP.Manager -> Text -> IO BS.ByteString
smallDownload manager url = withDownload manager url $ \reader ->
  let collect remaining chunks = do
        chunk <- HTTP.brRead reader
        if BS.null chunk
          then pure (BS.concat (reverse chunks))
          else do
            when (BS.length chunk > remaining) (fail "Release metadata is too large.")
            collect (remaining - BS.length chunk) (chunk : chunks)
  in collect (1024 * 1024) []

streamDownload :: Int -> HTTP.BodyReader -> (BS.ByteString -> IO ()) -> IO BS.ByteString
streamDownload limit reader writeChunk = collect limit (hashInit :: Context SHA256)
  where
    collect remaining context = do
      chunk <- HTTP.brRead reader
      if BS.null chunk
        then pure (BSC.pack (show (hashFinalize context :: Digest SHA256)))
        else do
          when (BS.length chunk > remaining) (fail "The release archive is too large.")
          writeChunk chunk
          collect (remaining - BS.length chunk) $! hashUpdate context chunk

withDownload :: HTTP.Manager -> Text -> (HTTP.BodyReader -> IO a) -> IO a
withDownload manager url use = do
  result <- timeout (180 * 1000000) (go (3 :: Int) (T.unpack url))
    `catch` \(_ :: HTTP.HttpException) -> fail "Could not download the Hach release from GitHub."
  maybe (fail "The Hach release download timed out.") pure result
  where
    go remaining next = do
      request <- HTTP.parseRequest next
      unless (HTTP.secure request) (fail "GitHub redirected the Hach download to an insecure URL.")
      let download = request
            { HTTP.requestHeaders = [(hUserAgent, userAgent), (hAccept, "*/*")]
            , HTTP.redirectCount = 0
            , HTTP.responseTimeout = HTTP.responseTimeoutMicro 20000000
            , HTTP.checkResponse = \_ _ -> pure ()
            }
      HTTP.withResponse download manager $ \response ->
        case statusCode (HTTP.responseStatus response) of
          200 -> use (HTTP.responseBody response)
          code | remaining > 0, code `elem` [301, 302, 303, 307, 308]
            , Just location <- lookup hLocation (HTTP.responseHeaders response) ->
                go (remaining - 1) (BSC.unpack location)
          code -> fail ("GitHub returned HTTP " <> show code <> " for the Hach release download.")
