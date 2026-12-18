{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.UsageTelemetry
  ( RequestCategory(..)
  , CompactionSource(..)
  , TelemetryState(..)
  , initialTelemetryState
  , UsageTelemetryRecord(..)
  , stepTelemetryEvent
  , stepManualCompaction
  , UsageTelemetrySink
  , newUsageTelemetrySink
  , currentTelemetryEpoch
  , recordTelemetryEvent
  , recordTelemetryEventForEpoch
  , recordManualCompaction
  , resetPendingCompaction
  ) where

import Hach.Types (AgentEvent(..), GoalEvent(..), TokenUsage(..), parseJsonUsdPico)
import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar, readMVar)
import Control.Exception (IOException, bracket, bracketOnError, catch)
import Control.Monad (unless)
import Data.Aeson
  ( FromJSON(..)
  , ToJSON(..)
  , (.:)
  , (.=)
  , object
  , withObject
  , withText
  )
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as LBS
import Data.Fixed (Pico)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)
import System.IO (Handle, hClose, hFlush)
import System.Posix.Files (fileMode, fileOwner, getFdStatus, intersectFileModes, isRegularFile)
import System.Posix.IO
  ( OpenFileFlags(..)
  , OpenMode(WriteOnly)
  , closeFd
  , defaultFileFlags
  , fdToHandle
  , openFd
  )
import System.Posix.User (getEffectiveUserID)

data RequestCategory
  = CategoryMain
  | CategoryGoalEvaluator
  | CategoryCritic
  deriving (Show, Eq)

instance ToJSON RequestCategory where
  toJSON = \case
    CategoryMain          -> Aeson.String "main"
    CategoryGoalEvaluator -> Aeson.String "goal_evaluator"
    CategoryCritic        -> Aeson.String "critic"

instance FromJSON RequestCategory where
  parseJSON = withText "RequestCategory" $ \case
    "main"           -> pure CategoryMain
    "goal_evaluator" -> pure CategoryGoalEvaluator
    "critic"         -> pure CategoryCritic
    other            -> fail ("Unknown RequestCategory: " <> show other)

data CompactionSource
  = CompactionAuto
  | CompactionManual
  deriving (Show, Eq)

instance ToJSON CompactionSource where
  toJSON = \case
    CompactionAuto   -> Aeson.String "auto"
    CompactionManual -> Aeson.String "manual"

instance FromJSON CompactionSource where
  parseJSON = withText "CompactionSource" $ \case
    "auto"   -> pure CompactionAuto
    "manual" -> pure CompactionManual
    other    -> fail ("Unknown CompactionSource: " <> show other)

data TelemetryState = TelemetryState
  { tsNextSeq           :: !Int
  , tsPendingCompaction :: !Bool
  } deriving (Show, Eq)

initialTelemetryState :: TelemetryState
initialTelemetryState = TelemetryState
  { tsNextSeq           = 1
  , tsPendingCompaction = False
  }

data UsageTelemetryRecord
  = TelemetryRequest
      { utrTimestampUtc     :: !Text
      , utrSequence         :: !Int
      , utrCategory         :: !RequestCategory
      , utrProvider         :: !Text
      , utrModel            :: !Text
      , utrPromptTokens     :: !Int
      , utrCachedTokens     :: !Int
      , utrUncachedInput    :: !Int
      , utrCompletionTokens :: !Int
      , utrTotalTokens      :: !Int
      , utrCostUsd          :: !(Maybe Pico)
      , utrAfterCompaction  :: !Bool
      }
  | TelemetryCompaction
      { utcTimestampUtc :: !Text
      , utcSequence     :: !Int
      , utcSource       :: !CompactionSource
      , utcProvider     :: !Text
      , utcModel        :: !Text
      }
  deriving (Show, Eq)

instance ToJSON UsageTelemetryRecord where
  toJSON = \case
    TelemetryRequest{..} -> object
      [ "type"                  .= ("request" :: Text)
      , "timestamp_utc"         .= utrTimestampUtc
      , "seq"                   .= utrSequence
      , "category"              .= utrCategory
      , "provider"              .= utrProvider
      , "model"                 .= utrModel
      , "input_tokens"          .= utrPromptTokens
      , "cached_tokens"         .= utrCachedTokens
      , "uncached_input_tokens" .= utrUncachedInput
      , "output_tokens"         .= utrCompletionTokens
      , "total_tokens"          .= utrTotalTokens
      , "cost_usd"              .= utrCostUsd
      , "after_compaction"      .= utrAfterCompaction
      ]
    TelemetryCompaction{..} -> object
      [ "type"          .= ("compaction" :: Text)
      , "timestamp_utc" .= utcTimestampUtc
      , "seq"           .= utcSequence
      , "source"        .= utcSource
      , "provider"      .= utcProvider
      , "model"         .= utcModel
      ]

instance FromJSON UsageTelemetryRecord where
  parseJSON = withObject "UsageTelemetryRecord" $ \o -> do
    recType <- o .: "type"
    case (recType :: Text) of
      "request" ->
        TelemetryRequest
          <$> o .: "timestamp_utc"
          <*> o .: "seq"
          <*> o .: "category"
          <*> o .: "provider"
          <*> o .: "model"
          <*> o .: "input_tokens"
          <*> o .: "cached_tokens"
          <*> o .: "uncached_input_tokens"
          <*> o .: "output_tokens"
          <*> o .: "total_tokens"
          <*> parseOptionalCostUsd o
          <*> o .: "after_compaction"
      "compaction" ->
        TelemetryCompaction
          <$> o .: "timestamp_utc"
          <*> o .: "seq"
          <*> o .: "source"
          <*> o .: "provider"
          <*> o .: "model"
      other -> fail ("Unknown UsageTelemetryRecord type: " <> show other)
    where
      parseOptionalCostUsd o = case KM.lookup "cost_usd" o of
        Nothing -> pure Nothing
        Just Aeson.Null -> pure Nothing
        Just val -> maybe (fail "Invalid cost_usd") (pure . Just) (parseJsonUsdPico val)

mkRequestRecord
  :: Text
  -> Int
  -> RequestCategory
  -> Text
  -> Text
  -> TokenUsage
  -> Bool
  -> UsageTelemetryRecord
mkRequestRecord timestampUtc seqNum category provider model TokenUsage{..} afterCompaction =
  TelemetryRequest
    { utrTimestampUtc     = timestampUtc
    , utrSequence         = seqNum
    , utrCategory         = category
    , utrProvider         = provider
    , utrModel            = model
    , utrPromptTokens     = tuPromptTokens
    , utrCachedTokens     = tuCachedTokens
    , utrUncachedInput    = max 0 (tuPromptTokens - tuCachedTokens)
    , utrCompletionTokens = tuCompletionTokens
    , utrTotalTokens      = tuTotalTokens
    , utrCostUsd          = tuCost
    , utrAfterCompaction  = afterCompaction
    }

stepTelemetryEvent
  :: Text
  -> Text
  -> Text
  -> TelemetryState
  -> AgentEvent
  -> (TelemetryState, Maybe UsageTelemetryRecord)
stepTelemetryEvent timestampUtc provider model st = \case
  EvLLMResponse _ _ (Just usage) ->
    let rec = mkRequestRecord timestampUtc (tsNextSeq st) CategoryMain provider model usage (tsPendingCompaction st)
        next = TelemetryState (tsNextSeq st + 1) False
    in (next, Just rec)
  EvLLMResponse _ _ Nothing ->
    (st { tsPendingCompaction = False }, Nothing)
  EvPrimaryErrorUsage usage ->
    let rec = mkRequestRecord timestampUtc (tsNextSeq st) CategoryMain provider model usage (tsPendingCompaction st)
        next = TelemetryState (tsNextSeq st + 1) False
    in (next, Just rec)
  GoalEv (GoalEvaluationUsageEv mTarget usage) ->
    let (effProvider, effModel) = fromMaybe (provider, model) mTarget
        rec = mkRequestRecord timestampUtc (tsNextSeq st) CategoryGoalEvaluator effProvider effModel usage False
        next = st { tsNextSeq = tsNextSeq st + 1 }
    in (next, Just rec)
  EvCriticUsage criticProvider criticModel usage ->
    let rec = mkRequestRecord timestampUtc (tsNextSeq st) CategoryCritic criticProvider criticModel usage False
        next = st { tsNextSeq = tsNextSeq st + 1 }
    in (next, Just rec)
  EvContextCompacted ->
    let rec = TelemetryCompaction
          { utcTimestampUtc = timestampUtc
          , utcSequence     = tsNextSeq st
          , utcSource       = CompactionAuto
          , utcProvider     = provider
          , utcModel        = model
          }
        next = TelemetryState (tsNextSeq st + 1) True
    in (next, Just rec)
  _ -> (st, Nothing)

stepManualCompaction
  :: Text
  -> Text
  -> Text
  -> TelemetryState
  -> (TelemetryState, UsageTelemetryRecord)
stepManualCompaction timestampUtc provider model st =
  let rec = TelemetryCompaction
        { utcTimestampUtc = timestampUtc
        , utcSequence     = tsNextSeq st
        , utcSource       = CompactionManual
        , utcProvider     = provider
        , utcModel        = model
        }
      next = TelemetryState (tsNextSeq st + 1) True
  in (next, rec)

data UsageTelemetrySink = UsageTelemetrySink
  { utsPath  :: !FilePath
  , utsState :: !(MVar (Int, TelemetryState))
  }

newUsageTelemetrySink :: FilePath -> IO UsageTelemetrySink
newUsageTelemetrySink path = UsageTelemetrySink path <$> newMVar (0, initialTelemetryState)

currentTelemetryEpoch :: UsageTelemetrySink -> IO Int
currentTelemetryEpoch sink = fst <$> readMVar (utsState sink)

recordTelemetryEvent :: UsageTelemetrySink -> Text -> Text -> AgentEvent -> IO ()
recordTelemetryEvent sink = recordTelemetryEventIf sink (const True)

recordTelemetryEventForEpoch :: UsageTelemetrySink -> Int -> Text -> Text -> AgentEvent -> IO ()
recordTelemetryEventForEpoch sink expectedEpoch =
  recordTelemetryEventIf sink (== expectedEpoch)

recordTelemetryEventIf :: UsageTelemetrySink -> (Int -> Bool) -> Text -> Text -> AgentEvent -> IO ()
recordTelemetryEventIf sink acceptEpoch provider model ev =
  case ev of
    EvLLMResponse{}         -> writeStep
    EvPrimaryErrorUsage{}   -> writeStep
    EvGoalEvaluationUsage _ -> writeStep
    EvCriticUsage{}         -> writeStep
    EvContextCompacted      -> writeStep
    _                       -> pure ()
  where
    writeStep =
      modifyMVar_ (utsState sink) $ \(ep, st) ->
        if not (acceptEpoch ep)
          then pure (ep, st)
          else do
            ts <- currentUtcTimestamp
            let (next, mRec) = stepTelemetryEvent ts provider model st ev
            mapM_ (appendTelemetryRecord (utsPath sink)) mRec
            pure (ep, next)

recordManualCompaction :: UsageTelemetrySink -> Text -> Text -> IO ()
recordManualCompaction sink provider model =
  modifyMVar_ (utsState sink) $ \(ep, st) -> do
    ts <- currentUtcTimestamp
    let (next, rec) = stepManualCompaction ts provider model st
    appendTelemetryRecord (utsPath sink) rec
    pure (ep, next)

resetPendingCompaction :: UsageTelemetrySink -> IO ()
resetPendingCompaction sink =
  modifyMVar_ (utsState sink) $ \(ep, st) ->
    pure (ep + 1, st { tsPendingCompaction = False })

currentUtcTimestamp :: IO Text
currentUtcTimestamp =
  T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" <$> getCurrentTime

appendTelemetryRecord :: FilePath -> UsageTelemetryRecord -> IO ()
appendTelemetryRecord path rec =
  writeLine `catch` (\(_ :: IOException) -> pure ())
  where
    flags = defaultFileFlags
      { append   = True
      , nofollow = True
      , nonBlock = True
      , cloexec  = True
      , creat    = Just 0o600
      }

    openRegularHandle :: IO Handle
    openRegularHandle =
      bracketOnError (openFd path WriteOnly flags) closeFd $ \fd -> do
        uid <- getEffectiveUserID
        st <- getFdStatus fd
        unless (isRegularFile st && fileOwner st == uid && fileMode st `intersectFileModes` 0o7777 == 0o600) $
          ioError (userError "usage_log target must be a 0600 regular file owned by the current user")
        fdToHandle fd

    writeLine = do
      let dir = takeDirectory path
      unless (null dir || dir == ".") (createDirectoryIfMissing True dir)
      bracket openRegularHandle hClose $ \h -> do
        LBS.hPut h (Aeson.encode rec <> "\n")
        hFlush h
