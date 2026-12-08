module Hach.HTTP (tryNewHTTPManager, httpClientInitializationError) where

import Data.Bifunctor (first)
import Data.Text (Text)
import Hach.Exception (trySync)
import Network.HTTP.Client (Manager, ManagerSettings, newManager)

tryNewHTTPManager :: ManagerSettings -> IO (Either Text Manager)
tryNewHTTPManager settings =
  first (const httpClientInitializationError) <$> trySync (newManager settings)

httpClientInitializationError :: Text
httpClientInitializationError =
  "Configuration error: Could not initialize the HTTP client. Check your proxy settings."
