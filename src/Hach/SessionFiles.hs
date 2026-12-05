module Hach.SessionFiles
  ( withSessionDirectory
  , withSessionSubdirectory
  , readSessionFile
  , listSessionFiles
  ) where

import Control.Exception (bracket, onException)
import Control.Monad (unless)
import qualified Data.ByteString as BS
import Foreign.C.Error (Errno(..), eNOENT)
import GHC.IO.Exception (ioe_errno)
import System.FilePath (dropTrailingPathSeparator)
import System.IO (hClose)
import System.IO.Error (catchIOError)
import System.Posix.Directory (closeDirStream, readDirStreamMaybe)
import System.Posix.Directory.Fd (unsafeOpenDirStreamFd)
import System.Posix.Files (getFdStatus, isRegularFile, linkCount)
import System.Posix.IO
  ( OpenFileFlags(..), OpenMode(ReadOnly), closeFd, defaultFileFlags
  , fdToHandle, openFdAt
  )
import System.Posix.Types (Fd)

readFlags :: OpenFileFlags
readFlags = defaultFileFlags { nofollow = True, cloexec = True, noctty = True, nonBlock = True }

openExisting :: Maybe Fd -> FilePath -> OpenFileFlags -> IO (Maybe Fd)
openExisting parent path flags =
  (Just <$> openFdAt parent path ReadOnly flags) `catchIOError` \err ->
    if fmap Errno (ioe_errno err) == Just eNOENT then pure Nothing else ioError err

checkComponent :: FilePath -> IO ()
checkComponent name = unless
  (not (null name) && name /= "." && name /= ".." && all (`notElem` ("/\0" :: String)) name) $
    ioError (userError "Invalid session storage filename.")

withSessionDirectory :: FilePath -> [FilePath] -> (Fd -> IO a) -> IO (Maybe a)
withSessionDirectory path components use =
  bracket (openExisting Nothing (dropTrailingPathSeparator path) readFlags { directory = True })
    (mapM_ closeFd) $ maybe (pure Nothing) (\fd -> withSessionSubdirectory fd components use)

withSessionSubdirectory :: Fd -> [FilePath] -> (Fd -> IO a) -> IO (Maybe a)
withSessionSubdirectory fd [] use = Just <$> use fd
withSessionSubdirectory fd (name : rest) use = do
  checkComponent name
  bracket (openExisting (Just fd) name readFlags { directory = True }) (mapM_ closeFd) $
    maybe (pure Nothing) (\child -> withSessionSubdirectory child rest use)

readSessionFile :: Fd -> FilePath -> IO (Maybe BS.ByteString)
readSessionFile dir name = do
  checkComponent name
  let open = openExisting (Just dir) name readFlags >>= traverse checkedHandle
      checkedHandle fd = (do
        status <- getFdStatus fd
        unless (isRegularFile status && linkCount status == 1) $
          ioError (userError "Unsafe saved session file.")
        fdToHandle fd) `onException` closeFd fd
  bracket open (mapM_ hClose) (traverse BS.hGetContents)

listSessionFiles :: Fd -> IO [FilePath]
listSessionFiles dir = bracket open closeDirStream (\stream -> entries stream [])
  where
    -- fdopendir owns its fd and advances its offset. Obtain a new open description.
    open = openFdAt (Just dir) "." ReadOnly readFlags { directory = True } >>= unsafeOpenDirStreamFd
    entries stream acc = readDirStreamMaybe stream >>= \case
      Nothing -> pure (reverse acc)
      Just name | name == "." || name == ".." -> entries stream acc
                | otherwise -> entries stream (name : acc)
