module Hach.Logout
  ( LogoutProvider(..)
  , parseLogoutProvider
  , logoutInterface
  , logoutLabel
  , availableLogouts
  , logoutProvider
  ) where

import Control.Monad (forM)
import Data.Either (partitionEithers)
import Data.List (find)
import qualified Data.List.NonEmpty as NonEmpty
import Data.Maybe (catMaybes, isJust)
import Data.Text (Text)
import Hach.Antigravity.ACP (antigravityAvailable, antigravityLogout, grokLogout, grokSignedIn)
import Hach.ChatGPT.Auth (chatGPTLogout, chatGPTSignedIn)
import Hach.CredentialStore (Credential(OpenRouterKey), removeRecord)
import Hach.Inference (InferenceInterface(..), interfaceLabel, interfaceName)
import Hach.OpenRouterAuth (savedOpenRouterKey)

data LogoutProvider = LogoutOpenRouter | LogoutChatGPT | LogoutGrok | LogoutAntigravity
  deriving (Bounded, Enum, Eq, Show)

parseLogoutProvider :: Text -> Maybe LogoutProvider
parseLogoutProvider name = find ((== name) . interfaceName . logoutInterface) [minBound .. maxBound]

logoutInterface :: LogoutProvider -> InferenceInterface
logoutInterface LogoutOpenRouter = InterfaceOpenRouter
logoutInterface LogoutChatGPT = InterfaceChatGPT
logoutInterface LogoutGrok = InterfaceXAI
logoutInterface LogoutAntigravity = InterfaceAntigravity

logoutLabel :: LogoutProvider -> Text
logoutLabel LogoutAntigravity = "Antigravity (opens agy)"
logoutLabel provider = interfaceLabel (logoutInterface provider)

availableLogouts :: IO (Maybe (NonEmpty.NonEmpty LogoutProvider), [Text])
availableLogouts = do
  availability <- forM [minBound .. maxBound] $ \provider ->
    fmap (fmap (\available -> if available then Just provider else Nothing)) $ case provider of
      LogoutOpenRouter -> fmap (fmap isJust) savedOpenRouterKey
      LogoutChatGPT -> chatGPTSignedIn
      LogoutGrok -> grokSignedIn
      LogoutAntigravity -> Right <$> antigravityAvailable
  let (errors, available) = partitionEithers availability
  pure (NonEmpty.nonEmpty (catMaybes available), errors)

logoutProvider :: LogoutProvider -> IO (Either Text (Maybe Text))
logoutProvider provider = case provider of
  LogoutOpenRouter -> report <$> removeRecord OpenRouterKey
  LogoutChatGPT -> report <$> chatGPTLogout
  LogoutGrok -> fmap (const (Just signedOut)) <$> grokLogout
  LogoutAntigravity -> fmap (const Nothing) <$> antigravityLogout
  where
    label = interfaceLabel (logoutInterface provider)
    signedOut = "Signed out of " <> label <> "."
    report = fmap (\removed -> Just (if removed then signedOut else "No saved " <> label <> " sign-in."))
