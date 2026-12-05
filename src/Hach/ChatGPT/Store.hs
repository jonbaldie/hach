{-# LANGUAGE ForeignFunctionInterface #-}

module Hach.ChatGPT.Store
  ( withCredentialLock
  , readCredentialRecord
  , writeCredentialRecord
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, try)
import Data.ByteString (ByteString)
import Hach.CredentialStore
import Data.Text (Text)
import Foreign.C.Error (eAGAIN, eINTR, eWOULDBLOCK, getErrno)
import Foreign.C.Types (CInt(..))
import System.FilePath ((</>))
import System.Posix.Files (fileMode, fileOwner, getFdStatus, intersectFileModes, isRegularFile, linkCount, nullFileMode, ownerReadMode, ownerWriteMode, unionFileModes)
import System.Posix.IO (OpenMode(ReadWrite), closeFd, cloexec, creat, defaultFileFlags, nofollow, nonBlock, openFd)
import System.Posix.Types (Fd(..))
import System.Posix.User (getEffectiveUserID)
import System.Timeout (timeout)

withCredentialLock :: IO (Either Text a) -> IO (Either Text a)
withCredentialLock action = safeStorage $ do
  uid <- getEffectiveUserID
  auth <- authDirectory
  let mode = ownerReadMode `unionFileModes` ownerWriteMode
      flags = defaultFileFlags { creat = Just mode, nofollow = True, cloexec = True, nonBlock = True }
  bracket (openFd (auth </> ".hach-chatgpt.lock") ReadWrite flags) closeFd $ \fd -> do
    status <- getFdStatus fd
    if not (isRegularFile status) || fileOwner status /= uid || linkCount status /= 1
      || fileMode status `intersectFileModes` 0o077 /= nullFileMode
      then pure (Left "Hach could not open a private ChatGPT credential lock.")
      else do
        locked <- timeout 20000000 (acquireLock fd)
        case locked of
          Just True -> action
          Just False -> pure (Left "Hach could not lock the ChatGPT credential store.")
          Nothing -> pure (Left "Another Hach process is changing your ChatGPT connection. Try again shortly.")

acquireLock :: Fd -> IO Bool
acquireLock fd@(Fd descriptor) = do
  result <- flock descriptor 6 -- LOCK_EX | LOCK_NB
  if result == 0 then pure True else do
    err <- getErrno
    if err == eINTR then acquireLock fd
      else if err == eWOULDBLOCK || err == eAGAIN
        then threadDelay 100000 >> acquireLock fd
        else pure False

foreign import ccall unsafe "flock" flock :: CInt -> CInt -> IO CInt

safeStorage :: IO (Either Text a) -> IO (Either Text a)
safeStorage action = do
  result <- try @IOException action
  pure (either (const (Left storageError)) id result)

storageError :: Text
storageError = "Hach could not access the private ChatGPT credential lock."

readCredentialRecord :: IO (Either Text (Maybe ByteString))
readCredentialRecord = readRecord ChatGPTRecord

writeCredentialRecord :: ByteString -> IO (Either Text ())
writeCredentialRecord = writeRecord ChatGPTRecord
