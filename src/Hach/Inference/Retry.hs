module Hach.Inference.Retry (withConnectionRetry) where

import Control.Exception (catchJust, throwIO)
import Network.HTTP.Client (HttpException(..), HttpExceptionContent(..))

-- | Only the pending HTTP exchange is replayed, never the surrounding tool turn.
withConnectionRetry :: Maybe (IO Bool) -> IO a -> IO a
withConnectionRetry Nothing attempt = attempt
withConnectionRetry (Just permitRetry) attempt = catchJust interrupted attempt $ \err -> do
  permitted <- permitRetry
  if permitted then attempt else throwIO err
  where
    interrupted err@(HttpExceptionRequest _ failure) = case failure of
      ConnectionTimeout -> Just err
      ResponseTimeout -> Just err
      ConnectionFailure{} -> Just err
      NoResponseDataReceived -> Just err
      ConnectionClosed -> Just err
      _ -> Nothing
    interrupted _ = Nothing
