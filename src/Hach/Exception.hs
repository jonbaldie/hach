module Hach.Exception (trySync) where

import Control.Exception (SomeAsyncException(..), SomeException, fromException, tryJust)

-- | Worker cancellation must reach the owner, not become a recoverable error.
trySync :: IO a -> IO (Either SomeException a)
trySync = tryJust $ \e -> case fromException e of
  Just (SomeAsyncException _) -> Nothing
  Nothing -> Just e
