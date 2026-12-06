{-# LANGUAGE BangPatterns #-}

module Hach.Inference.Retry
  ( withInferenceResponse
  , withInferenceResponseCounting
  ) where

import Control.Exception (fromException, throwIO, try)
import Control.Monad (unless)
import qualified Data.ByteString as BS
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe, isJust)
import Network.HTTP.Client
  ( BodyReader, HttpException(..), HttpExceptionContent(..), Manager, Request
  , Response, responseBody, responseStatus, withResponse )
import Network.HTTP.Types (statusIsSuccessful)
import Network.TLS (TLSException(HandshakeFailed), TLSError(Error_Misc))
import System.Timeout (timeout)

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
    go !retried [] = do
      result <- try attempt
      pure $ case result of
        Right reply -> Right reply
        Left err -> Left (err, retried)
    go !retried (permit : remaining) = do
      result <- try attempt
      case result of
        Right reply -> pure (Right reply)
        Left err
          | isJust (interrupted err) -> do
              permitted <- permit
              if permitted then go (retried + 1) remaining else pure (Left (err, retried))
          | otherwise -> pure (Left (err, retried))

    attempt = do
      -- Once error headers arrive, a missing diagnostic body must not replay the POST.
      errorReply <- newIORef Nothing
      let exchange = withResponse request manager $ \response -> do
            unless (statusIsSuccessful (responseStatus response)) $
              writeIORef errorReply (Just (consume response {responseBody = pure BS.empty}))
            consume response
      result <- try $ case deadline of
        Nothing -> exchange
        Just micros -> timeout micros exchange >>=
          maybe (throwIO (HttpExceptionRequest request ResponseTimeout)) pure
      case result of
        Right reply -> pure reply
        Left (err :: HttpException) -> readIORef errorReply >>= fromMaybe (throwIO err)

    interrupted err@(HttpExceptionRequest _ failure) = case failure of
      ConnectionTimeout -> Just err
      ResponseTimeout -> Just err
      ConnectionFailure{} -> Just err
      -- tls erases the socket IOException inside HandshakeFailed. Match only a
      -- reset while receiving the handshake, never a certificate or protocol error.
      InternalException cause
        | Just (HandshakeFailed (Error_Misc "Network.Socket.recvBuf: resource vanished (Connection reset by peer)"))
            <- fromException cause -> Just err
      NoResponseDataReceived -> Just err
      ConnectionClosed -> Just err
      ResponseBodyTooShort{} -> Just err
      IncompleteHeaders -> Just err
      InvalidChunkHeaders -> Just err  -- http-client also reports this for EOF inside a chunk.
      _ -> Nothing
    interrupted _ = Nothing
