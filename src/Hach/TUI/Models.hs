{-# LANGUAGE OverloadedStrings #-}

module Hach.TUI.Models
  ( ModelTarget(..)
  , ProviderModels(..)
  , SessionPicker(..)
  , ModelChoice(..)
  , modelTarget
  , targetLabel
  , modelChoices
  , validModelId
  , loadFavorites
  , toggleFavorite
  ) where

import Hach.Inference
import Hach.Logout (LogoutProvider)
import Hach.SessionFiles (readSessionFile, withSessionDirectory)
import Hach.UserData (privateHachDirectory)
import Control.Exception (bracket, bracketOnError)
import qualified Data.Aeson as Aeson
import Data.Aeson ((.:), (.=))
import qualified Data.ByteString.Lazy as LBS
import Control.Monad (join)
import Data.Char (GeneralCategory(Format), generalCategory, isControl, isSpace)
import Data.Containers.ListUtils (nubOrd)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (getHomeDirectory, removeFile, renameFile)
import System.FilePath ((</>), takeDirectory, takeFileName)
import System.IO (SeekMode(AbsoluteSeek), hClose, openBinaryTempFile)
import System.Posix.IO (LockRequest(WriteLock), OpenMode(WriteOnly), closeFd, creat, defaultFileFlags, nofollow, openFd, waitToSetLock)

data ModelTarget = ModelTarget
  { targetProvider :: !InferenceInterface
  , targetModel :: !Text
  } deriving (Show, Eq, Ord)

instance Aeson.ToJSON ModelTarget where
  toJSON target = Aeson.object
    ["provider" .= interfaceName (targetProvider target), "model" .= targetModel target]

instance Aeson.FromJSON ModelTarget where
  parseJSON = Aeson.withObject "favorite model" $ \o -> do
    provider <- o .: "provider" >>= either fail pure . parseInferenceInterface
    model <- o .: "model"
    if validModelId model then pure (ModelTarget provider model) else fail "Invalid model ID."

data ProviderModels = ProviderModels
  { providerModels :: ![ModelInfo]
  , providerAllowsManual :: !Bool
  } deriving (Show, Eq)

data SessionPicker
  = PickModel !Text !Int
  | PickEffort !Int
  | PickLogout !(NonEmpty LogoutProvider) !Int
  deriving (Show, Eq)

data ModelChoice = ListedModel !ModelTarget !(Maybe Text) | ManualModel !InferenceInterface
  deriving (Show, Eq)

validModelId :: Text -> Bool
validModelId model = not (T.null model) && T.length model <= 200
  && not (T.any (\c -> isSpace c || isControl c || generalCategory c == Format) model)

modelTarget :: InferenceInterface -> Text -> Maybe ModelTarget
modelTarget current input = case T.words input of
  [provider, model] -> qualified provider model
  [raw]
    | let (provider, suffix) = T.breakOn ":" raw
    , not (T.null suffix)
    , Right _ <- parseInferenceInterface provider -> qualified provider (T.drop 1 suffix)
    | validModelId raw -> Just (ModelTarget current raw)
  _ -> Nothing
  where
    qualified provider model = case parseInferenceInterface provider of
      Right iface | validModelId model -> Just (ModelTarget iface model)
      _ -> Nothing

targetLabel :: ModelTarget -> Text
targetLabel (ModelTarget iface model) = interfaceName iface <> ":" <>
  if T.null model then "(provider default)" else model

modelChoices :: ModelTarget -> [ModelTarget] -> Map InferenceInterface ProviderModels -> Text -> [ModelChoice]
modelChoices active favorites catalogs query =
  listed ++ exact ++ manual
  where
    listed = [ListedModel target (Map.lookup target labels >>= id)
      | target <- targets, matches (targetLabel target <> " " <> fromMaybe "" (Map.lookup target labels >>= id))]
    manual = [ManualModel iface
      | (iface, catalog) <- Map.toList catalogs, providerAllowsManual catalog
      , matches (interfaceName iface <> " enter model id")]
    exact = [ListedModel target Nothing
      | Just target <- [modelTarget (targetProvider active) query]
      , (interfaceName (targetProvider target) <> ":") `T.isPrefixOf` T.strip query
      , target `notElem` targets
      , maybe False providerAllowsManual (Map.lookup (targetProvider target) catalogs)]
    matches label = all (`T.isInfixOf` T.toCaseFold label) (T.words (T.toCaseFold query))
    labels = Map.fromList [(ModelTarget iface (miId model), miLabel model)
       | (iface, catalog) <- Map.toList catalogs, model <- providerModels catalog]
    targets = nubOrd (favorites ++ [active | validModelId (targetModel active)] ++ Map.keys labels)

loadFavorites :: IO [ModelTarget]
loadFavorites = do
  dir <- getHomeDirectory >>= privateHachDirectory
  readFavorites (dir </> "model-favorites.json")

toggleFavorite :: ModelTarget -> IO [ModelTarget]
toggleFavorite target = do
  dir <- getHomeDirectory >>= privateHachDirectory
  let path = dir </> "model-favorites.json"
      lock = dir </> "model-favorites.lock"
  bracket (openFd lock WriteOnly defaultFileFlags { nofollow = True, creat = Just 0o600 }) closeFd $ \fd -> do
    waitToSetLock fd (WriteLock, AbsoluteSeek, 0, 0)
    saved <- readFavorites path
    let changed = if target `elem` saved then filter (/= target) saved else saved ++ [target]
    bracketOnError (openBinaryTempFile dir "model-favorites.tmp")
      (\(tmp, h) -> hClose h >> removeFile tmp) $ \(tmp, h) -> do
        LBS.hPut h (Aeson.encode changed)
        hClose h
        renameFile tmp path
    pure changed

readFavorites :: FilePath -> IO [ModelTarget]
readFavorites path = do
  content <- join <$> withSessionDirectory (takeDirectory path) []
    (\dir -> readSessionFile dir (takeFileName path))
  maybe (pure []) (either (const (fail "Invalid model favorites.")) (pure . nubOrd) . Aeson.eitherDecodeStrict') content
