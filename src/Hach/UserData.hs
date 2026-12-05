{-# LANGUAGE CPP #-}
{-# LANGUAGE ForeignFunctionInterface #-}

module Hach.UserData (privateChild, sessionStore, sessionStoreExclusion) where

import Control.Exception (bracket)
import Control.Monad (unless, when)
import Data.List (isPrefixOf)
import System.Directory (canonicalizePath, doesPathExist, getHomeDirectory)
import System.FilePath ((</>), isAbsolute, splitDirectories, takeDirectory)
import System.IO.Error (catchIOError, isAlreadyExistsError)
import qualified System.Posix.Directory as Posix
import System.Posix.Files (fileMode, fileOwner, getFdStatus, getSymbolicLinkStatus, intersectFileModes, isDirectory)
import System.Posix.IO (OpenMode(ReadOnly), closeFd, cloexec, defaultFileFlags, nofollow, nonBlock, openFd)
import System.Posix.User (getEffectiveUserID)
#if defined(darwin_HOST_OS)
import Foreign.C.Types (CInt(..))
foreign import ccall unsafe "hach_no_extended_acl" noExtendedACL :: CInt -> IO CInt
#endif

-- Both the store and candidate paths are canonical. Looking up this boundary
-- must not create a session store just because a workspace was searched.
sessionStoreExclusion :: IO (FilePath -> Bool)
sessionStoreExclusion = do
  home <- getHomeDirectory
  store <- canonicalizePath (home </> ".hach" </> "sessions")
  let root = splitDirectories store
  pure (\path -> root `isPrefixOf` splitDirectories path)

-- Parent is trusted; name is a constant component or a workspace digest.
privateChild :: FilePath -> FilePath -> IO FilePath
privateChild parent name = do
  let path = parent </> name
  Posix.createDirectory path 0o700 `catchIOError` \e -> unless (isAlreadyExistsError e) (ioError e)
  uid <- getEffectiveUserID
  bracket (openFd path ReadOnly defaultFileFlags { nofollow = True, nonBlock = True, cloexec = True }) closeFd $ \fd -> do
    st <- getFdStatus fd
    unless (isDirectory st && fileOwner st == uid && fileMode st `intersectFileModes` 0o077 == 0) $
      fail "Unsafe private Hach directory."
#if defined(darwin_HOST_OS)
    acl <- noExtendedACL (fromIntegral fd)
    unless (acl == 1) $ fail "Unsafe ACL on private Hach directory."
#endif
  pure path

sessionStore :: IO FilePath
sessionStore = do
  home <- getHomeDirectory
  uid <- getEffectiveUserID
  st <- getSymbolicLinkStatus home
  unless (isAbsolute home && isDirectory st && fileOwner st == uid && fileMode st `intersectFileModes` 0o022 == 0) $
    fail "Unsafe session HOME."
  canonical <- canonicalizePath home
  outsideCheckout canonical
  privateChild canonical ".hach" >>= (`privateChild` "sessions")
  where
    outsideCheckout dir = do
      git <- doesPathExist (dir </> ".git")
      when git $ fail "Refusing to store private sessions inside a Git checkout."
      let parent = takeDirectory dir
      unless (parent == dir) (outsideCheckout parent)
