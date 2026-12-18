module Hach.GoalTrust
  ( GoalTrustChange(..)
  , GoalWorkspace
  , canonicalGoalWorkspace
  , goalWorkspacePath
  , changeGoalTrust
  , changeGoalTrustAt
  , hasSavedGoalTrust
  ) where

import Control.Exception (bracket, throwIO)
import Control.Monad (unless, void, when)
import Crypto.Hash (Digest, SHA256, hash)
import qualified Data.ByteString as BS
import Data.List (isPrefixOf)
import Data.Maybe (isJust)
import qualified GHC.Foreign as GHC
import GHC.IO.Encoding (getFileSystemEncoding)
import System.Directory (canonicalizePath, doesDirectoryExist, getCurrentDirectory, getHomeDirectory)
import System.FilePath ((</>), addTrailingPathSeparator, dropTrailingPathSeparator, isAbsolute, normalise, takeDirectory)
import System.IO.Error (isAlreadyExistsError, isDoesNotExistError, tryIOError)
import qualified System.Posix.Directory as Posix
import System.Posix.Files
  ( FileStatus, fileMode, fileOwner, fileSize, getSymbolicLinkStatus
  , intersectFileModes, isDirectory, isRegularFile, isSymbolicLink, linkCount, removeLink
  )
import System.Posix.IO (OpenMode(WriteOnly), closeFd, creat, defaultFileFlags, exclusive, nofollow, openFd)
import System.Posix.Types (UserID)
import System.Posix.User (getEffectiveUserID)

data GoalTrustChange = TrustWorkspace | UntrustWorkspace

newtype GoalWorkspace = GoalWorkspace FilePath
  deriving (Eq, Show)

goalWorkspacePath :: GoalWorkspace -> FilePath
goalWorkspacePath (GoalWorkspace path) = path

canonicalGoalWorkspace :: FilePath -> IO GoalWorkspace
canonicalGoalWorkspace path = do
  canonical <- canonicalizePath path
  present <- doesDirectoryExist canonical
  unless present (ioError (userError ("Workspace is not a directory: " <> show path)))
  pure (GoalWorkspace canonical)

changeGoalTrust :: GoalTrustChange -> IO FilePath
changeGoalTrust change = do
  workspace <- getCurrentDirectory >>= canonicalGoalWorkspace
  changeGoalTrustAt change workspace
  pure (goalWorkspacePath workspace)

changeGoalTrustAt :: GoalTrustChange -> GoalWorkspace -> IO ()
changeGoalTrustAt change (GoalWorkspace workspace) = do
  (uid, store) <- goalTrustStore workspace
  marker <- goalTrustMarker store workspace
  case change of
    TrustWorkspace -> do
      ignoreWhen isAlreadyExistsError (Posix.createDirectory store 0o700)
      present <- privateEntry uid isDirectory "store" store
      unless present (unsafePath "store" store)
      -- Creating an empty file exclusively commits one approval without a shared update.
      let flags = defaultFileFlags { creat = Just 0o600, exclusive = True, nofollow = True }
      ignoreWhen isAlreadyExistsError (bracket (openFd marker WriteOnly flags) closeFd (const (pure ())))
      void (privateEntry uid isMarker "marker" marker)
    UntrustWorkspace -> do
      present <- privateEntry uid isDirectory "store" store
      when present $ do
        approved <- privateEntry uid isMarker "marker" marker
        when approved (ignoreWhen isDoesNotExistError (removeLink marker))

hasSavedGoalTrust :: GoalWorkspace -> IO Bool
hasSavedGoalTrust (GoalWorkspace workspace) = do
  (uid, store) <- goalTrustStore workspace
  present <- privateEntry uid isDirectory "store" store
  if present
    then goalTrustMarker store workspace >>= privateEntry uid isMarker "marker"
    else pure False

goalTrustStore :: FilePath -> IO (UserID, FilePath)
goalTrustStore workspace = do
  home <- dropTrailingPathSeparator . normalise <$> getHomeDirectory
  unless (isAbsolute home) (ioError (userError "The goal trust store requires an absolute HOME."))
  homeEntry <- getSymbolicLinkStatus home
  when (isSymbolicLink homeEntry) (unsafePath "HOME" home)
  canonicalHome <- canonicalizePath home
  uid <- getEffectiveUserID
  checkHomeTree uid canonicalHome
  status <- getSymbolicLinkStatus canonicalHome
  unless (fileOwner status == uid && fileMode status `intersectFileModes` 0o022 == 0) $
    unsafePath "HOME" canonicalHome
  let store = canonicalHome </> ".hach-goal-trust"
  when (workspace == store || addTrailingPathSeparator workspace `isPrefixOf` store) $
    ioError (userError "The goal trust store must be outside the workspace.")
  pure (uid, store)

-- Check from the root down. A sticky shared parent such as /tmp is safe
-- here because the next directory must be owned by this user or root.
checkHomeTree :: UserID -> FilePath -> IO ()
checkHomeTree uid dir = do
  let parent = takeDirectory dir
  unless (parent == dir) (checkHomeTree uid parent)
  status <- getSymbolicLinkStatus dir
  let mode = fileMode status
      safeMode = mode `intersectFileModes` 0o022 == 0 || mode `intersectFileModes` 0o1000 /= 0
  unless (isDirectory status && fileOwner status `elem` [uid, 0] && safeMode) $
    unsafePath "HOME ancestor" dir
  git <- entryAt (dir </> ".git")
  when (isJust git) (ioError (userError "The goal trust store must be outside any Git checkout."))

goalTrustMarker :: FilePath -> FilePath -> IO FilePath
goalTrustMarker store workspace = do
  encoding <- getFileSystemEncoding
  bytes <- GHC.withCStringLen encoding workspace BS.packCStringLen
  pure (store </> show (hash bytes :: Digest SHA256))

isMarker :: FileStatus -> Bool
isMarker status = isRegularFile status && linkCount status == 1 && fileSize status == 0

privateEntry :: UserID -> (FileStatus -> Bool) -> String -> FilePath -> IO Bool
privateEntry uid valid label path = do
  entry <- entryAt path
  case entry of
    Nothing -> pure False
    Just status -> do
      unless (valid status && fileOwner status == uid && fileMode status `intersectFileModes` 0o077 == 0) $
        unsafePath label path
      pure True

entryAt :: FilePath -> IO (Maybe FileStatus)
entryAt path = tryIOError (getSymbolicLinkStatus path) >>= \case
  Right status -> pure (Just status)
  Left err | isDoesNotExistError err -> pure Nothing
           | otherwise -> throwIO err

ignoreWhen :: (IOError -> Bool) -> IO () -> IO ()
ignoreWhen allowed action = tryIOError action >>= either (\err -> unless (allowed err) (throwIO err)) pure

unsafePath :: String -> FilePath -> IO a
unsafePath label path = ioError (userError ("Unsafe goal trust " <> label <> " at " <> show path <> "."))
