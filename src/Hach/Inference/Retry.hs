module Hach.Inference.Retry (withInferenceResponse) where

import Control.Exception (fromException, throwIO, try, tryJust)
import Control.Monad (unless)
import qualified Data.ByteString as BS
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import Network.HTTP.Client
  ( BodyReader, HttpException(..), HttpExceptionContent(..), Manager, Request
  , Response, responseBody, responseStatus, withResponse )
import Network.HTTP.Types (statusIsSuccessful)
import Network.TLS (TLSException(HandshakeFailed), TLSError(Error_Misc))
import System.Timeout (timeout)

withInferenceResponse :: [IO Bool] -> Maybe Int -> Request -> Manager
                      -> (Response BodyReader -> IO a) -> IO a
withInferenceResponse retries deadline request manager consume = go retries
  where
    go [] = attempt
    go (permit : remaining) = do
      result <- tryJust interrupted attempt
      case result of
        Right reply -> pure reply
        Left err -> do
          permitted <- permit
          if permitted then go remaining else throwIO err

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
