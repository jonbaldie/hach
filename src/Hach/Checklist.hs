{-# LANGUAGE ForeignFunctionInterface #-}

module Hach.Checklist (readChecklist, writeChecklist) where

import Control.Exception (bracket, bracketOnError)
import Control.Monad (unless, when)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Text (Text)
import qualified Data.Text as T
import Foreign.C.Error (throwErrnoIfMinus1_)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt(..))
import Hach.CredentialStore (screenContextBytes)
import Hach.Paths (canonicalizeCandidate)
import Hach.SessionFiles (openSearchDirectory)
import Hach.UserData (sessionStoreExclusion)
import System.FilePath ((</>), dropTrailingPathSeparator)
import System.IO (Handle, hClose, hSetFileSize)
import System.IO.Error (catchIOError, isAlreadyExistsError, isDoesNotExistError, tryIOError)
import System.Posix.Files (getFdStatus, isRegularFile, linkCount)
import System.Posix.Internals (withFilePath)
import System.Posix.IO
  ( OpenFileFlags(..), OpenMode(..), closeFd, defaultFileFlags
  , fdToHandle, openFdAt
  )
import System.Posix.Types (CMode(..), Fd(..))

checklistDir, checklistFile :: FilePath
checklistDir = ".claude"
checklistFile = "todos.json"

noFollow :: OpenFileFlags
noFollow = defaultFileFlags { nofollow = True, nonBlock = True, cloexec = True, noctty = True }

foreign import ccall unsafe "mkdirat" mkdirAt :: Fd -> CString -> CMode -> IO CInt

withChecklistDirectory :: Bool -> FilePath -> (Fd -> IO a) -> IO a
withChecklistDirectory create root use = do
  canonical <- dropTrailingPathSeparator <$> canonicalizeCandidate root
  inSessionStore <- sessionStoreExclusion
  when (inSessionStore (canonical </> checklistDir </> checklistFile)) $
    ioError (userError "Access denied: private Hach session store.")
  bracket (openSearchDirectory Nothing canonical) closeFd $ \workspace ->
    bracket (openChecklistDirectory workspace) closeFd use
  where
    openChecklistDirectory workspace =
      let open = openSearchDirectory (Just workspace) checklistDir
      in open `catchIOError` \err ->
        if create && isDoesNotExistError err then do
          withFilePath checklistDir $ \name ->
            throwErrnoIfMinus1_ "create checklist directory" (mkdirAt workspace name 0o777)
              `catchIOError` \mkdirErr -> unless (isAlreadyExistsError mkdirErr) (ioError mkdirErr)
          open
        else ioError err

withChecklistFile :: Fd -> OpenMode -> OpenFileFlags -> (Handle -> IO a) -> IO a
withChecklistFile dir mode flags = bracket (bracketOnError open closeFd checkedHandle) hClose
  where
    open = openFdAt (Just dir) checklistFile mode flags
    checkedHandle fd = do
      status <- getFdStatus fd
      unless (isRegularFile status && linkCount status == 1) $
        ioError (userError "Expected a regular checklist file with one link.")
      fdToHandle fd

writeChecklist :: FilePath -> [Text] -> IO ()
writeChecklist root items = withChecklistDirectory True root $ \dir ->
  withChecklistFile dir WriteOnly noFollow { creat = Just 0o666 } $ \handle -> do
    hSetFileSize handle 0
    BSL.hPut handle (Aeson.encode items)

readChecklist :: FilePath -> IO (Either Text [Text])
readChecklist root = do
  result <- tryIOError $ withChecklistDirectory False root $ \dir ->
    withChecklistFile dir ReadOnly noFollow BS.hGetContents >>= screenContextBytes
  pure $ case result of
    Left err | isDoesNotExistError err -> Right []
             | otherwise -> Left (T.pack (show err))
    Right bytes -> either (Left . T.pack) Right (Aeson.eitherDecodeStrict' bytes)
