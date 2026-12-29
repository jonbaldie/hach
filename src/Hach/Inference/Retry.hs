{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}

module Hach.Inference.Retry
  ( isHostCannotConnect
  , isRetryableHttpException
  , isSocketReset
  , isTlsConnectionInterrupted
  , withInferenceResponse
  , withInferenceResponseCounting
  ) where

import Control.Exception (SomeException(..), displayException, fromException, throwIO, try)
import Control.Monad (unless)
import qualified Data.ByteString as BS
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe)
import Data.Typeable (typeOf)
import Network.Connection (HostCannotConnect)
import Network.HTTP.Client
  ( BodyReader, HttpException(..), HttpExceptionContent(..), Manager, Request
  , Response, responseBody, responseStatus, withResponse )
import Network.HTTP.Types (statusIsSuccessful)
import Network.TLS
  ( TLSException(HandshakeFailed, PostHandshake)
  , TLSError(Error_EOF, Error_Misc, Error_TCP_Terminate) )
import System.Environment (lookupEnv)
import System.IO.Error (ioeGetLocation)
import System.IO (IOMode(AppendMode), hPutStrLn, stderr, withFile)
import System.Timeout (timeout)

data RetryDecision
  = RetryNext !(IO Bool) ![IO Bool]
  | StopRetrying

withInferenceResponse :: [IO Bool] -> Maybe Int -> Request -> Manager
                      -> (Response BodyReader -> IO a) -> IO a
withInferenceResponse retries deadline request manager consume =
  withInferenceResponseCounting retries deadline request manager consume
    >>= either (throwIO . fst) pure

withInferenceResponseCounting
  :: [IO Bool] -> Maybe Int -> Request -> Manager
  -> (Response BodyReader -> IO a)
  -> IO (Either (HttpException, Int) a)
withInferenceResponseCounting retries deadline request manager consume = go 0 retries
  where
    go !retried permits = do
      result <- try (executeInferenceAttempt deadline request manager consume)
      case result of
        Right reply -> pure (Right reply)
        Left err -> do
          debugHttpException err retried
          case decideRetry permits err of
            StopRetrying -> pure (Left (err, retried))
            RetryNext permit remaining -> do
              permitted <- permit
              if permitted then go (retried + 1) remaining else pure (Left (err, retried))

debugHttpException :: HttpException -> Int -> IO ()
debugHttpException (HttpExceptionRequest _ (InternalException (SomeException cause))) retried =
  writeRetryDebug $ "[DEBUG-hach-retry] attempt=" <> show (retried + 1)
    <> " cause-type=" <> show (typeOf cause)
    <> " cause=" <> show (displayException cause)
debugHttpException err retried =
  writeRetryDebug $ "[DEBUG-hach-retry] attempt=" <> show (retried + 1)
    <> " exception=" <> show err

writeRetryDebug :: String -> IO ()
writeRetryDebug line = do
  hPutStrLn stderr line
  lookupEnv "HACH_RETRY_DEBUG_LOG" >>= \case
    Nothing -> pure ()
    Just path -> withFile path AppendMode (`hPutStrLn` line)

decideRetry :: [IO Bool] -> HttpException -> RetryDecision
decideRetry (permit : remaining) err
  | isRetryableHttpException err = RetryNext permit remaining
decideRetry _ _ = StopRetrying

executeInferenceAttempt
  :: Maybe Int -> Request -> Manager -> (Response BodyReader -> IO a) -> IO a
executeInferenceAttempt deadline request manager consume = do
  -- Once error headers arrive, a missing diagnostic body must not replay the POST.
  errorReply <- newIORef Nothing
  let exchange = withResponse request manager $ \response -> do
        unless (statusIsSuccessful (responseStatus response)) $
          writeIORef errorReply (Just (consume response {responseBody = pure BS.empty}))
        consume response
  result <- try (withRequestDeadline request deadline exchange)
  case result of
    Right reply -> pure reply
    Left (err :: HttpException) -> readIORef errorReply >>= fromMaybe (throwIO err)

withRequestDeadline :: Request -> Maybe Int -> IO a -> IO a
withRequestDeadline _ Nothing action = action
withRequestDeadline request (Just micros) action =
  timeout micros action >>= maybe (throwIO (HttpExceptionRequest request ResponseTimeout)) pure

isRetryableHttpException :: HttpException -> Bool
isRetryableHttpException (HttpExceptionRequest _ failure) = isRetryableFailure failure
isRetryableHttpException _ = False

isRetryableFailure :: HttpExceptionContent -> Bool
isRetryableFailure = \case
  ConnectionTimeout -> True
  ResponseTimeout -> True
  ConnectionFailure{} -> True
  NoResponseDataReceived -> True
  ConnectionClosed -> True
  InternalException cause ->
    isSocketReset cause || isTlsConnectionInterrupted cause || isHostCannotConnect cause
  other -> isTruncatedResponseFailure other

isTruncatedResponseFailure :: HttpExceptionContent -> Bool
isTruncatedResponseFailure = \case
  ResponseBodyTooShort{} -> True
  IncompleteHeaders -> True
  -- http-client also reports this for EOF inside a chunk.
  InvalidChunkHeaders -> True
  _ -> False

-- http-client wraps socket errors in InternalException.
isSocketReset :: SomeException -> Bool
isSocketReset cause = case fromException cause of
  Just err -> isSocketLocation (ioeGetLocation err)
  Nothing -> False

isSocketLocation :: String -> Bool
isSocketLocation = isPrefixOf "Network.Socket."

-- http-client-tls wraps crypton-connection's aggregate connect failure in
-- InternalException, unlike failures from non-TLS managers.
isHostCannotConnect :: SomeException -> Bool
isHostCannotConnect cause =
  case (fromException cause :: Maybe HostCannotConnect) of
    Just _ -> True
    Nothing -> False

-- tls erases socket interruptions into typed errors. Match only EOF/reset
-- signals, never certificate, policy, or protocol errors.
isTlsConnectionInterrupted :: SomeException -> Bool
isTlsConnectionInterrupted cause = maybe False isTlsInterruption (fromException cause)

isTlsInterruption :: TLSException -> Bool
isTlsInterruption = \case
  HandshakeFailed err -> isTlsInterruptionError err
  PostHandshake err -> isTlsInterruptionError err
  _ -> False

isTlsInterruptionError :: TLSError -> Bool
isTlsInterruptionError = \case
  Error_Misc message -> isSocketLocation message
  err -> err `elem` [Error_EOF, Error_TCP_Terminate]
