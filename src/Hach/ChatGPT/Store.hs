{-# LANGUAGE CPP #-}
{-# LANGUAGE ForeignFunctionInterface #-}

module Hach.ChatGPT.Store
  ( withCredentialLock
  , readCredentialRecord
  , writeCredentialRecord
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Text (Text)
import Foreign.C.Error (eAGAIN, eINTR, eWOULDBLOCK, getErrno)
import Foreign.C.Types (CInt(..))
import System.FilePath ((</>))
import System.Posix.Files (fileMode, fileOwner, getFdStatus, intersectFileModes, isRegularFile, linkCount, nullFileMode, ownerReadMode, ownerWriteMode, unionFileModes)
import System.Posix.IO (OpenMode(ReadWrite), closeFd, cloexec, creat, defaultFileFlags, nofollow, nonBlock, openFd)
import System.Posix.Types (Fd(..))
import System.Posix.User (getEffectiveUserID, getUserEntryForID, homeDirectory)
import System.Timeout (timeout)

#if defined(darwin_HOST_OS)
import Data.Int (Int32)
import Data.Word (Word32)
import Foreign (Ptr, alloca, castPtr, nullPtr, peek, poke)
import Foreign.C.String (CString)
#elif defined(linux_HOST_OS)
import qualified Data.ByteString.Base64.URL as Base64
import qualified Data.ByteString.Char8 as B8
import System.Exit (ExitCode(..))
import System.Process (readProcessWithExitCode)
#endif

withCredentialLock :: IO (Either Text a) -> IO (Either Text a)
withCredentialLock action = safeStorage $ do
  uid <- getEffectiveUserID
  home <- homeDirectory <$> getUserEntryForID uid
  let mode = ownerReadMode `unionFileModes` ownerWriteMode
      flags = defaultFileFlags { creat = Just mode, nofollow = True, cloexec = True, nonBlock = True }
  bracket (openFd (home </> ".hach-chatgpt.lock") ReadWrite flags) closeFd $ \fd -> do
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
storageError = "Hach could not access the OS credential store. Unlock it and try again."

readCredentialRecord :: IO (Either Text (Maybe ByteString))
readCredentialRecord = safeStorage readSecret

writeCredentialRecord :: ByteString -> IO (Either Text ())
writeCredentialRecord value
  | BS.length value > 65536 = pure (Left "The ChatGPT credential record exceeds the supported size.")
  | otherwise = safeStorage (writeSecret value)

#if defined(darwin_HOST_OS)
type Item = Ptr ()

withKeychainName :: (Word32 -> CString -> Word32 -> CString -> IO a) -> IO a
withKeychainName action =
  BS.useAsCStringLen "io.hach.chatgpt-plan" $ \(service, serviceLength) ->
    BS.useAsCStringLen "session-v1" $ \(account, accountLength) ->
      action (fromIntegral serviceLength) service (fromIntegral accountLength) account

readSecret :: IO (Either Text (Maybe ByteString))
readSecret = withKeychainName $ \sl service al account ->
  alloca $ \lengthPtr -> alloca $ \bytesPtr -> do
    result <- findPassword nullPtr sl service al account lengthPtr bytesPtr nullPtr
    case result of
      0 -> do
        len <- fromIntegral <$> peek lengthPtr
        ptr <- peek bytesPtr
        bracket (pure ptr) (freePassword nullPtr) $ \bytes ->
          if len <= 65536
            then Right . Just <$> BS.packCStringLen (castPtr bytes, len)
            else pure (Left storageError)
      -25300 -> pure (Right Nothing)  -- errSecItemNotFound
      _ -> pure (Left storageError)

writeSecret :: ByteString -> IO (Either Text ())
writeSecret value = withKeychainName $ \sl service al account ->
  BS.useAsCStringLen value $ \(bytes, len) -> alloca $ \itemPtr -> do
    poke itemPtr nullPtr
    result <- findPassword nullPtr sl service al account nullPtr nullPtr itemPtr
    status <- case result of
      0 -> bracket (peek itemPtr) releaseItem $ \item ->
        modifyPassword item nullPtr (fromIntegral len) (castPtr bytes)
      -25300 -> addPassword nullPtr sl service al account (fromIntegral len) (castPtr bytes) nullPtr
      _ -> pure result
    pure (if status == 0 then Right () else Left storageError)

foreign import ccall safe "SecKeychainFindGenericPassword"
  findPassword :: Ptr () -> Word32 -> CString -> Word32 -> CString -> Ptr Word32 -> Ptr (Ptr ()) -> Ptr Item -> IO Int32
foreign import ccall safe "SecKeychainAddGenericPassword"
  addPassword :: Ptr () -> Word32 -> CString -> Word32 -> CString -> Word32 -> Ptr () -> Ptr Item -> IO Int32
foreign import ccall safe "SecKeychainItemModifyAttributesAndData"
  modifyPassword :: Item -> Ptr () -> Word32 -> Ptr () -> IO Int32
foreign import ccall unsafe "SecKeychainItemFreeContent"
  freePassword :: Ptr () -> Ptr () -> IO Int32
foreign import ccall unsafe "CFRelease"
  releaseItem :: Item -> IO ()

#elif defined(linux_HOST_OS)
secretTool :: [String] -> String -> IO (Maybe (ExitCode, String, String))
secretTool args input = timeout 20000000 $
  readProcessWithExitCode "/usr/bin/secret-tool" (args ++ ["application", "io.hach.chatgpt-plan", "record", "session-v1"]) input

readSecret :: IO (Either Text (Maybe ByteString))
readSecret = do
  result <- secretTool ["lookup"] ""
  pure $ case result of
    Just (ExitSuccess, output, _) -> case Base64.decodeUnpadded (B8.takeWhile (/= '\n') (B8.pack output)) of
      Right content | BS.length content <= 65536 -> Right (Just content)
      _ -> Left storageError
    Just (ExitFailure 1, "", "") -> Right Nothing
    _ -> Left storageError

writeSecret :: ByteString -> IO (Either Text ())
writeSecret value = do
  result <- secretTool ["store", "--label=Hach ChatGPT plan"] (B8.unpack (Base64.encodeUnpadded value))
  pure $ case result of
    Just (ExitSuccess, _, _) -> Right ()
    _ -> Left storageError
#else
readSecret :: IO (Either Text (Maybe ByteString))
readSecret = pure (Left "ChatGPT plan sign-in requires macOS Keychain or Linux Secret Service.")

writeSecret :: ByteString -> IO (Either Text ())
writeSecret _ = pure (Left "ChatGPT plan sign-in requires macOS Keychain or Linux Secret Service.")
#endif
