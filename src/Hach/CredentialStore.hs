{-# LANGUAGE CPP #-}
{-# LANGUAGE ForeignFunctionInterface #-}

module Hach.CredentialStore
  ( Credential(..), readRecord, writeRecord, removeRecord, authDirectory
  , reservedCredentialName, readContextBytes, readStartupContextBytes, screenContextBytes
  ) where

import Control.Applicative ((<|>))
import Control.Exception (IOException, bracket, bracketOnError, onException, try)
import Control.Monad (foldM, unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Maybe (MaybeT(..))
import qualified Data.ByteString as BS
import Data.Char (toLower)
import Data.List (isPrefixOf)
import Data.Maybe (isJust)
import Data.Text (Text)
import Hach.UserData (accountHomeDirectory, outsideCheckout, privateChild, sessionStoreExclusion)
import System.Directory (canonicalizePath, getHomeDirectory, removeFile, renameFile)
import System.FilePath (isAbsolute, takeFileName, (</>))
import System.IO (hClose, openBinaryTempFile)
import System.IO.Error (isDoesNotExistError, tryIOError)
import System.Posix.Files (fileMode, fileOwner, getFdStatus, getFileStatus, getSymbolicLinkStatus, isDirectory, intersectFileModes, isRegularFile, linkCount)
import System.Posix.IO (OpenMode(ReadOnly), closeFd, cloexec, defaultFileFlags, fdToHandle, handleToFd, noctty, nofollow, nonBlock, openFd)
import System.Posix.Types (Fd(..))
#if defined(darwin_HOST_OS)
import Foreign.C.Types (CInt(..))
#endif
import System.Posix.User (getEffectiveUserID)

data Credential = OpenRouterKey | ChatGPTRecord

filename :: Credential -> FilePath
filename OpenRouterKey = ".hach-openrouter-key"
filename ChatGPTRecord = ".hach-chatgpt-session"

reservedCredentialName :: FilePath -> Bool
reservedCredentialName path = name `elem` map filename [OpenRouterKey, ChatGPTRecord]
  || ".hach-credential" `isPrefixOf` name
  where name = map toLower (takeFileName path)

-- Mark the bytes, not just their path: a link can change after resolution.
recordPrefix :: BS.ByteString
recordPrefix = "\NULHACH-PRIVATE-v1\NUL"

readContextBytes :: FilePath -> IO BS.ByteString
readContextBytes = readContextWith BS.readFile

readStartupContextBytes :: FilePath -> IO BS.ByteString
readStartupContextBytes = readContextWith $ \path ->
  let open = openFd path ReadOnly defaultFileFlags
        { nofollow = True, nonBlock = True, cloexec = True, noctty = True }
      checkedHandle fd = do
        status <- getFdStatus fd
        unless (isRegularFile status) $ ioError (userError "expected a regular file")
        fdToHandle fd
  in bracket (bracketOnError open closeFd checkedHandle) hClose BS.hGetContents

readContextWith :: (FilePath -> IO BS.ByteString) -> FilePath -> IO BS.ByteString
readContextWith readBytes path = do
  resolved <- canonicalizePath path
  inSessionStore <- sessionStoreExclusion
  when (inSessionStore resolved) (fail "Access denied: private Hach session store.")
  readBytes resolved >>= screenContextBytes

screenContextBytes :: BS.ByteString -> IO BS.ByteString
screenContextBytes bytes = do
  when (recordPrefix `BS.isPrefixOf` bytes) (fail "Private Hach credential record.")
  pure bytes

checkACL :: Fd -> IO ()
#if defined(darwin_HOST_OS)
checkACL (Fd fd) = do
  ok <- noExtendedACL fd
  unless (ok == 1) $ fail "extended credential ACL"
foreign import ccall unsafe "hach_no_extended_acl" noExtendedACL :: CInt -> IO CInt
#else
checkACL _ = pure ()
#endif

-- Sandboxes commonly redirect HOME. Never put a bearer in a checkout, or
-- silently import the real user's credentials into a redirected environment.
credentialHome :: IO (Maybe FilePath)
credentialHome = do
  configured <- getHomeDirectory
  home <- accountHomeDirectory
  actual <- canonicalizePath configured
  expected <- canonicalizePath home
  if isAbsolute configured && actual == expected then Just <$> validateHome home else pure Nothing

accountHome :: IO FilePath
accountHome = credentialHome >>= maybe (fail "redirected home") pure

validateHome :: FilePath -> IO FilePath
validateHome home = do
  uid <- getEffectiveUserID
  st <- getFileStatus home
  unless (isAbsolute home && isDirectory st && fileOwner st == uid && fileMode st `intersectFileModes` 0o022 == 0) $
    fail "unsafe home directory"
  pure home

privateIO :: IO a -> IO (Either Text a)
privateIO op = either (const (Left "Cannot access the private Hach credential file.")) Right <$> try @IOException op

authComponents :: [FilePath]
authComponents = [".hach", "auth"]

authDirectory :: IO FilePath
authDirectory = do
  home <- accountHome >>= canonicalizePath
  outsideCheckout home
  foldM privateChild home authComponents

ifPresent :: IO a -> IO (Maybe a)
ifPresent action = tryIOError action >>= \case
  Left err | isDoesNotExistError err -> pure Nothing
           | otherwise -> ioError err
  Right value -> pure (Just value)

existingPrivateChild :: FilePath -> FilePath -> MaybeT IO FilePath
existingPrivateChild parent name = do
  _ <- MaybeT $ ifPresent (getSymbolicLinkStatus (parent </> name))
  liftIO $ privateChild parent name

readRecord :: Credential -> IO (Either Text (Maybe BS.ByteString))
readRecord credential = privateIO $ runMaybeT $ do
  home <- MaybeT credentialHome
  let recordIn directory = MaybeT $ readPrivateFile (directory </> filename credential)
      current = foldM existingPrivateChild home authComponents >>= recordIn
  current <|> recordIn home

removeRecord :: Credential -> IO (Either Text Bool)
removeRecord credential = privateIO $ do
  home <- accountHome
  outsideCheckout home
  current <- runMaybeT (foldM existingPrivateChild home authComponents)
  let removeFrom directory = isJust <$> ifPresent (removeFile (directory </> filename credential))
  legacyRemoved <- removeFrom home
  currentRemoved <- maybe (pure False) removeFrom current
  pure (legacyRemoved || currentRemoved)

readPrivateFile :: FilePath -> IO (Maybe BS.ByteString)
readPrivateFile path = do
  uid <- getEffectiveUserID
  opened <- ifPresent $ openFd path ReadOnly
    defaultFileFlags { nofollow = True, nonBlock = True, cloexec = True }
  case opened of
    Nothing -> pure Nothing
    Just fd -> do
      handle <- (do
        checkACL fd
        st <- getFdStatus fd
        unless (isRegularFile st && linkCount st == 1 && fileOwner st == uid && fileMode st `intersectFileModes` 0o077 == 0) $
          fail "unsafe credential file"
        fdToHandle fd) `onException` closeFd fd
      bracket (pure handle) hClose $ \h -> do
        header <- BS.hGet h (BS.length recordPrefix)
        unless (header == recordPrefix) $ fail "invalid credential file"
        bytes <- BS.hGet h 65537
        when (BS.length bytes > 65536) $ fail "oversized credential file"
        pure (Just bytes)

writeRecord :: Credential -> BS.ByteString -> IO (Either Text ())
writeRecord credential bytes = privateIO $ do
  when (BS.length bytes > 65536) $ fail "oversized credential record"
  auth <- authDirectory
  bracketOnError (openBinaryTempFile auth ".hach-credential.tmp")
    (\(tmp,h) -> hClose h >> removeFile tmp) $ \(tmp,h) -> do
      fd <- handleToFd h
      verified <- (checkACL fd >> fdToHandle fd) `onException` closeFd fd
      bracket (pure verified) hClose (`BS.hPut` (recordPrefix <> bytes))
      renameFile tmp (auth </> filename credential)
