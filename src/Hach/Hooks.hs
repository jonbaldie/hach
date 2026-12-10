{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.Hooks
  ( filterMatchingHandlers
  , parseHookOutput
  , runHookHandler
  , executeHooks
  ) where

import Hach.Types
import Hach.Tools (toolNameSpellings)
import Control.Applicative ((<|>))
import Control.Concurrent.Async (async)
import Control.Monad (when)
import Hach.Exception (trySync)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as BSL
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Client
  ( Request(..), RequestBody(..), Response(..), httpLbs, parseRequest, responseTimeoutMicro )
import Network.HTTP.Client.TLS (newTlsManager)
import Network.HTTP.Types.Header (hContentType)
import Network.HTTP.Types.Status (statusCode, statusIsSuccessful)
import System.Exit (ExitCode(..))
import System.Process (CreateProcess(..), readCreateProcessWithExitCode, shell)

-- | Filter hook handlers by checking whether their matcher matches the target tool.
--
-- A matcher names a tool, not one spelling of it. The model chooses freely
-- among a tool's registered aliases, so @run_command@ has to match a call the
-- model made as @Bash@; otherwise a blocking hook is bypassed by renaming.
filterMatchingHandlers :: Maybe Text -> [HookHandler] -> [HookHandler]
filterMatchingHandlers mTool handlers =
  [ h | h <- handlers, matches (hhMatcher h) mTool ]
  where
    matches Nothing _ = True
    matches (Just "*") _ = True
    matches (Just m) (Just t) = any (sameName m) (toolNameSpellings t)
    matches (Just _) Nothing = False

    sameName a b = T.toLower a == T.toLower b

-- | Parse the output of a command hook according to the exit code protocol.
-- Exit code 0: Pass (no effect).
-- Exit code 2: Block or modify (JSON payload parsed for permissionDecision, additionalContext, modifiedToolInput).
-- Other code: Non-blocking error notice.
parseHookOutput :: Int -> Text -> HookResult
parseHookOutput 0 _ = defaultHookResult
parseHookOutput 2 raw =
  case Aeson.decodeStrict (TE.encodeUtf8 raw) of
    Just res -> res
    Nothing  -> defaultHookResult { hrDecision = Just (PermDeny (if T.null (T.strip raw) then "Hook blocked execution" else raw)) }
parseHookOutput _code err =
  defaultHookResult { hrError = Just err }

-- | Execute a single hook handler synchronously.
runHookHandler :: FilePath -> Aeson.Value -> HookHandler -> IO HookResult
runHookHandler root payload HookHandler{..} = case hhType of
  HookCommand cmd -> runCommandHook root payload cmd
  HookHttp url -> runHttpHook payload url

interpretCommandExit :: (ExitCode, String, String) -> HookResult
interpretCommandExit (ExitSuccess, out, _) = parseHookOutput 0 (T.pack out)
interpretCommandExit (ExitFailure code, out, err)
  | code == 2 = parseHookOutput 2 (T.pack (if null out then err else out))
  | otherwise = parseHookOutput code (T.pack (if T.null (T.strip (T.pack err)) then out else err))

runCommandHook :: FilePath -> Aeson.Value -> Text -> IO HookResult
runCommandHook root payload cmd = do
  let inputStr = T.unpack (TE.decodeUtf8 (BSL.toStrict (Aeson.encode payload)))
      procSpec = (shell (T.unpack cmd)) { cwd = Just root }
  res <- trySync (readCreateProcessWithExitCode procSpec inputStr)
  pure $ either
    (\ex -> defaultHookResult { hrError = Just ("Hook execution failed: " <> T.pack (show ex)) })
    interpretCommandExit
    res

-- The payload is POSTed as JSON. A 2xx body may carry the same JSON a
-- command hook prints on exit 2; any other status is a non-blocking error.
runHttpHook :: Aeson.Value -> Text -> IO HookResult
runHttpHook payload url = do
  res <- trySync (postHookPayload url payload)
  pure $ either
    (\ex -> defaultHookResult { hrError = Just ("HTTP hook " <> url <> " failed: " <> T.pack (show ex)) })
    interpretHttpResponse
    res
  where
    interpretHttpResponse resp
      | statusIsSuccessful (responseStatus resp) =
          fromMaybe defaultHookResult (Aeson.decode (responseBody resp))
      | otherwise =
          defaultHookResult
            { hrError = Just ("HTTP hook " <> url <> " returned status "
                                <> T.pack (show (statusCode (responseStatus resp)))) }

postHookPayload :: Text -> Aeson.Value -> IO (Response BSL.ByteString)
postHookPayload url payload = do
  manager <- newTlsManager
  initReq <- parseRequest (T.unpack url)
  httpLbs initReq
    { method          = "POST"
    , requestHeaders  = [(hContentType, "application/json")]
    , requestBody     = RequestBodyLBS (Aeson.encode payload)
    , responseTimeout = responseTimeoutMicro (30 * 1000000)
    } manager

mergeSeparated :: Text -> Maybe Text -> Maybe Text -> Maybe Text
mergeSeparated sep a b = case catMaybes [a, b] of
  [] -> Nothing
  xs -> Just (T.intercalate sep xs)

mergeHookResult :: HookResult -> HookResult -> HookResult
mergeHookResult r1 r2 = HookResult
  { hrDecision          = hrDecision r2 <|> hrDecision r1
  , hrAdditionalContext = mergeSeparated "\n" (hrAdditionalContext r1) (hrAdditionalContext r2)
  , hrModifiedInput     = hrModifiedInput r2 <|> hrModifiedInput r1
  , hrError             = mergeSeparated "; " (hrError r1) (hrError r2)
  }

isDeniedHookResult :: HookResult -> Bool
isDeniedHookResult res = case hrDecision res of
  Just (PermDeny _) -> True
  _                 -> False

spawnAsyncHook :: IO () -> FilePath -> Aeson.Value -> HookHandler -> IO ()
spawnAsyncHook onAsyncFailure root payload handler = do
  _ <- async $ do
    res <- runHookHandler root payload handler
    when (isJust (hrError res)) onAsyncFailure
  pure ()

-- | Execute all configured handlers for an event sequentially, merging results.
-- Async handlers report failure in the background and never merge results.
executeHooks
  :: IO ()
  -> FilePath
  -> Map HookEvent [HookHandler]
  -> HookEvent
  -> Maybe Text
  -> Aeson.Value
  -> IO HookResult
executeHooks onAsyncFailure root allHooks event mTool payload =
  foldHandlers defaultHookResult matching
  where
    matching = filterMatchingHandlers mTool (Map.findWithDefault [] event allHooks)

    foldHandlers acc [] = pure acc
    foldHandlers acc (h : hs)
      | hhAsync h = do
          spawnAsyncHook onAsyncFailure root payload h
          foldHandlers acc hs
      | otherwise = do
          res <- runHookHandler root payload h
          let merged = mergeHookResult acc res
          if isDeniedHookResult merged
            then pure merged
            else foldHandlers merged hs
