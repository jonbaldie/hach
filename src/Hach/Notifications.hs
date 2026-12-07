{-# LANGUAGE OverloadedStrings #-}

module Hach.Notifications
  ( sendOsNotification
  , sendDesktopNotification
  , notificationCreateProcess
  , escapeAppleScript
  ) where

import Hach.Exception (trySync)
import Data.Text (Text)
import qualified Data.Text as T
import System.Exit (ExitCode(..))
import System.Info (os)
import System.Process (CreateProcess, proc, readCreateProcessWithExitCode)

-- | In AppleScript string literals: backslash and double quotes are escaped with backslash.
-- Backslashes must be escaped before double quotes so that the escape backslashes
-- introduced for quotes are not doubled.
escapeAppleScript :: Text -> Text
escapeAppleScript t =
  T.replace "\"" "\\\"" (T.replace "\\" "\\\\" t)

-- | Construct the process specification for an OS desktop notification.
-- Uses direct executable dispatch (proc) rather than shell execution to prevent
-- command injection.
notificationCreateProcess :: Text -> Text -> CreateProcess
notificationCreateProcess title msg =
  let cleanTitle = escapeAppleScript (T.take 100 title)
      cleanMsg   = escapeAppleScript (T.take 200 msg)
  in if os == "darwin"
       then
         let script = "display notification \"" ++ T.unpack cleanMsg ++ "\" with title \"" ++ T.unpack cleanTitle ++ "\""
         in proc "osascript" ["-e", script]
       else
         proc "notify-send" [T.unpack (T.take 100 title), T.unpack (T.take 200 msg)]

-- | Dispatch an OS desktop notification.
sendOsNotification :: Text -> IO ()
sendOsNotification msg = do
  _ <- sendDesktopNotification "Agent" msg
  pure ()

-- | Dispatch an OS desktop notification with title and message.
sendDesktopNotification :: Text -> Text -> IO (Maybe Text)
sendDesktopNotification title msg
  | T.any (== '\0') title = pure (Just "title must not contain NUL characters.")
  | T.any (== '\0') msg = pure (Just "message must not contain NUL characters.")
  | otherwise = do
      let procSpec = notificationCreateProcess title msg
      res <- trySync (readCreateProcessWithExitCode procSpec "")
      case res of
        Left ex -> pure (Just (T.pack (show ex)))
        Right (ExitSuccess, _, _) -> pure Nothing
        Right (ExitFailure _, _, err) -> pure (Just (if null err then "Notification command failed" else T.pack err))
