module Hach.CredentialStore (Credential(..), readRecord, writeRecord, accountHome) where

import Control.Exception (IOException, bracket, bracketOnError, onException, try)
import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import Data.Text (Text)
import System.Directory (canonicalizePath, getHomeDirectory, removeFile, renameFile)
import System.FilePath (isAbsolute, (</>))
import System.IO (hClose, openBinaryTempFile)
import System.IO.Error (isDoesNotExistError, tryIOError)
import System.Posix.Files (fileMode, fileOwner, getFdStatus, getFileStatus, isDirectory, intersectFileModes, isRegularFile, linkCount)
import System.Posix.IO (OpenMode(ReadOnly), closeFd, cloexec, defaultFileFlags, fdToHandle, nofollow, nonBlock, openFd)
import System.Posix.User (getEffectiveUserID, getUserEntryForID, homeDirectory)

data Credential = OpenRouterKey | ChatGPTRecord

filename :: Credential -> FilePath
filename OpenRouterKey = ".hach-openrouter-key"
filename ChatGPTRecord = ".hach-chatgpt-session"

-- Sandboxes commonly redirect HOME. Never put a bearer in a checkout, or
-- silently import the real user's credentials into a redirected environment.
credentialHome :: IO (Maybe FilePath)
credentialHome = do
  configured <- getHomeDirectory
  home <- getEffectiveUserID >>= fmap homeDirectory . getUserEntryForID
  actual <- canonicalizePath configured
  expected <- canonicalizePath home
  pure $ if isAbsolute configured && actual == expected then Just home else Nothing

accountHome :: IO FilePath
accountHome = credentialHome >>= maybe (fail "redirected home") validateHome

validateHome :: FilePath -> IO FilePath
validateHome home = do
  uid <- getEffectiveUserID
  st <- getFileStatus home
  unless (isAbsolute home && isDirectory st && fileOwner st == uid && fileMode st `intersectFileModes` 0o022 == 0) $
    fail "unsafe home directory"
  pure home

privateIO :: IO a -> IO (Either Text a)
privateIO op = either (const (Left "Cannot access the private Hach credential file.")) Right <$> try @IOException op

readRecord :: Credential -> IO (Either Text (Maybe BS.ByteString))
readRecord credential = privateIO $ credentialHome >>= maybe (pure Nothing) readFrom
  where readFrom home = validateHome home >>= readPrivateFile . (</> filename credential)

readPrivateFile :: FilePath -> IO (Maybe BS.ByteString)
readPrivateFile path = do
  uid <- getEffectiveUserID
  opened <- tryIOError $ openFd path ReadOnly
    defaultFileFlags { nofollow = True, nonBlock = True, cloexec = True }
  case opened of
    Left e | isDoesNotExistError e -> pure Nothing
           | otherwise -> ioError e
    Right fd -> do
      handle <- (do
        st <- getFdStatus fd
        unless (isRegularFile st && linkCount st == 1 && fileOwner st == uid && fileMode st `intersectFileModes` 0o077 == 0) $
          fail "unsafe credential file"
        fdToHandle fd) `onException` closeFd fd
      bracket (pure handle) hClose $ \h -> do
        bytes <- BS.hGet h 65537
        when (BS.length bytes > 65536) $ fail "oversized credential file"
        pure (Just bytes)

writeRecord :: Credential -> BS.ByteString -> IO (Either Text ())
writeRecord credential bytes = privateIO $ do
  when (BS.length bytes > 65536) $ fail "oversized credential record"
  home <- accountHome
  bracketOnError (openBinaryTempFile home ".hach-credential.tmp")
    (\(tmp,h) -> hClose h >> removeFile tmp) $ \(tmp,h) -> do
      BS.hPut h bytes
      hClose h
      renameFile tmp (home </> filename credential)
