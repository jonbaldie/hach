{-# LANGUAGE OverloadedStrings #-}

module Hach.UsageTelemetrySpec (spec) where

import Hach.CLI
  ( CliOptions(..)
  , defaultCliOptions
  , parseCliArgs
  , validateProviderOptions
  )
import Hach.Env (resolveUsageLog)
import Hach.Inference (InferenceInterface(..), providerCapabilities)
import Hach.Settings (Settings(..), defaultSettings, mergeSettings)
import Hach.Types (AgentEvent(..), TokenUsage(..))
import Hach.UsageTelemetry
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Char8 as BS8
import Data.Either (isLeft)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removePathForcibly)
import System.FilePath ((</>))
import System.Posix.Process (getProcessID)
import Test.Hspec

spec :: Spec
spec = do
  describe "Hach.UsageTelemetry pure transitions" $ do
    let usage1 = TokenUsage 1000 200 1200 750 (Just 0.012)
        usage2 = TokenUsage 500 50 550 100 (Just 0.004)
        usage3 = TokenUsage 300 40 340 400 Nothing

    it "records main requests, goal evaluator checks, and auto compaction flags in order" $ do
      let (st1, mRec1) = stepTelemetryEvent "2026-01-01T00:00:01Z" "openrouter" "m1" initialTelemetryState
            (EvLLMResponse (Just "assistant reply") [] (Just usage1))
      mRec1 `shouldBe` Just TelemetryRequest
        { utrTimestampUtc     = "2026-01-01T00:00:01Z"
        , utrSequence         = 1
        , utrCategory         = CategoryMain
        , utrProvider         = "openrouter"
        , utrModel            = "m1"
        , utrPromptTokens     = 1000
        , utrCachedTokens     = 750
        , utrUncachedInput    = 250
        , utrCompletionTokens = 200
        , utrTotalTokens      = 1200
        , utrCostUsd          = Just 0.012
        , utrAfterCompaction  = False
        }
      st1 `shouldBe` TelemetryState 2 False

      let (st2, mRec2) = stepTelemetryEvent "2026-01-01T00:00:02Z" "openrouter" "m1" st1 EvContextCompacted
      mRec2 `shouldBe` Just TelemetryCompaction
        { utcTimestampUtc = "2026-01-01T00:00:02Z"
        , utcSequence     = 2
        , utcSource       = CompactionAuto
        , utcProvider     = "openrouter"
        , utcModel        = "m1"
        }
      st2 `shouldBe` TelemetryState 3 True

      let (st3, mRec3) = stepTelemetryEvent "2026-01-01T00:00:03Z" "openrouter" "m1" st2
            (EvGoalEvaluationUsage usage2)
      mRec3 `shouldBe` Just TelemetryRequest
        { utrTimestampUtc     = "2026-01-01T00:00:03Z"
        , utrSequence         = 3
        , utrCategory         = CategoryGoalEvaluator
        , utrProvider         = "openrouter"
        , utrModel            = "m1"
        , utrPromptTokens     = 500
        , utrCachedTokens     = 100
        , utrUncachedInput    = 400
        , utrCompletionTokens = 50
        , utrTotalTokens      = 550
        , utrCostUsd          = Just 0.004
        , utrAfterCompaction  = False
        }
      st3 `shouldBe` TelemetryState 4 True

      let (st4, mRec4) = stepTelemetryEvent "2026-01-01T00:00:04Z" "openrouter" "m1" st3
            (EvLLMResponse Nothing [] (Just usage3))
      mRec4 `shouldBe` Just TelemetryRequest
        { utrTimestampUtc     = "2026-01-01T00:00:04Z"
        , utrSequence         = 4
        , utrCategory         = CategoryMain
        , utrProvider         = "openrouter"
        , utrModel            = "m1"
        , utrPromptTokens     = 300
        , utrCachedTokens     = 400
        , utrUncachedInput    = 0
        , utrCompletionTokens = 40
        , utrTotalTokens      = 340
        , utrCostUsd          = Nothing
        , utrAfterCompaction  = True
        }
      st4 `shouldBe` TelemetryState 5 False

      let (st5, mRec5) = stepTelemetryEvent "2026-01-01T00:00:05Z" "openrouter" "m1" st4
            (EvLLMResponse Nothing [] (Just usage2))
      fmap utrAfterCompaction mRec5 `shouldBe` Just False
      st5 `shouldBe` TelemetryState 6 False

    it "records manual compaction and ignores non-usage events" $ do
      let (st0, mIgnored) = stepTelemetryEvent "2026-01-01T00:00:00Z" "openrouter" "m1" initialTelemetryState
            (EvLLMResponse (Just "no usage") [] Nothing)
      mIgnored `shouldBe` Nothing
      st0 `shouldBe` initialTelemetryState

      let (st1, rec) = stepManualCompaction "2026-01-01T00:00:01Z" "openrouter" "m1" st0
      rec `shouldBe` TelemetryCompaction
        { utcTimestampUtc = "2026-01-01T00:00:01Z"
        , utcSequence     = 1
        , utcSource       = CompactionManual
        , utcProvider     = "openrouter"
        , utcModel        = "m1"
        }
      st1 `shouldBe` TelemetryState 2 True

  describe "UsageTelemetrySink JSONL output" $ do
    it "writes valid JSONL without leaking message bodies or secrets" $ do
      tmp <- getTemporaryDirectory
      pid <- getProcessID
      let dir = tmp </> ("hach-telemetry-spec-" <> show pid)
          logPath = dir </> "nested" </> "usage.jsonl"
      removePathForcibly dir
      sink <- newUsageTelemetrySink logPath

      let secretBody = "TOP_SECRET_PROMPT_AND_API_KEY_12345"
          u1 = TokenUsage 1200 150 1350 900 (Just 0.02)
          u2 = TokenUsage 400 30 430 500 Nothing
      recordTelemetryEvent sink "openrouter" "model-a" (EvLLMResponse (Just secretBody) [] (Just u1))
      recordManualCompaction sink "openrouter" "model-a"
      recordTelemetryEvent sink "openrouter" "model-a" (EvGoalEvaluationUsage u2)
      recordTelemetryEvent sink "openrouter" "model-a" (EvLLMResponse (Just secretBody) [] (Just u2))

      rawText <- TIO.readFile logPath
      rawText `shouldNotSatisfy` T.isInfixOf secretBody

      rawBytes <- BS8.readFile logPath
      let ls = filter (not . BS8.null) (BS8.lines rawBytes)
      length ls `shouldBe` 4
      decoded <- traverse (either (\err -> fail ("decode failed: " <> err)) pure . Aeson.eitherDecodeStrict) ls :: IO [UsageTelemetryRecord]
      case decoded of
        [r1@TelemetryRequest{}, r2@TelemetryCompaction{}, r3@TelemetryRequest{}, r4@TelemetryRequest{}] -> do
          utrSequence r1 `shouldBe` 1
          utrCategory r1 `shouldBe` CategoryMain
          utrUncachedInput r1 `shouldBe` 300
          utrAfterCompaction r1 `shouldBe` False

          utcSequence r2 `shouldBe` 2
          utcSource r2 `shouldBe` CompactionManual

          utrSequence r3 `shouldBe` 3
          utrCategory r3 `shouldBe` CategoryGoalEvaluator
          utrUncachedInput r3 `shouldBe` 0
          utrAfterCompaction r3 `shouldBe` False

          utrSequence r4 `shouldBe` 4
          utrCategory r4 `shouldBe` CategoryMain
          utrUncachedInput r4 `shouldBe` 0
          utrAfterCompaction r4 `shouldBe` True
        other -> expectationFailure ("Unexpected telemetry records: " <> show other)

      removePathForcibly dir

    it "swallows IO write failures so telemetry never crashes a run" $ do
      tmp <- getTemporaryDirectory
      pid <- getProcessID
      let dir = tmp </> ("hach-telemetry-dir-clash-" <> show pid)
      createDirectoryIfMissing True dir
      sink <- newUsageTelemetrySink dir
      recordTelemetryEvent sink "openrouter" "model-a"
        (EvLLMResponse Nothing [] (Just (TokenUsage 10 5 15 0 Nothing)))
      removePathForcibly dir

  describe "CLI, Settings, and Env wiring" $ do
    it "keeps existing autocompact defaults untouched" $ do
      optAutoCompactLimit defaultCliOptions `shouldBe` Nothing
      setAutoCompactLimit defaultSettings `shouldBe` Nothing

    it "parses --usage-log and --usage-log= and rejects blank values" $ do
      parseCliArgs ["--usage-log", "/tmp/hach-usage.jsonl"]
        `shouldBe` Right defaultCliOptions { optUsageLog = Just "/tmp/hach-usage.jsonl" }
      parseCliArgs ["--usage-log=/tmp/hach-usage.jsonl"]
        `shouldBe` Right defaultCliOptions { optUsageLog = Just "/tmp/hach-usage.jsonl" }
      parseCliArgs ["--usage-log", "   "] `shouldSatisfy` isLeft
      parseCliArgs ["--usage-log=   "] `shouldSatisfy` isLeft
      parseCliArgs ["--usage-log"] `shouldSatisfy` isLeft
      parseCliArgs ["--usage-log", "--no-tui"] `shouldSatisfy` isLeft

    it "rejects --usage-log and settings usage_log for external tool runners" $ do
      let agyCaps = providerCapabilities InterfaceAntigravity
          orCaps = providerCapabilities InterfaceOpenRouter
      validateProviderOptions agyCaps defaultCliOptions { optUsageLog = Just "/tmp/u.jsonl" } defaultSettings
        `shouldSatisfy` isLeft
      validateProviderOptions agyCaps defaultCliOptions defaultSettings { setUsageLog = Just "/tmp/u.jsonl" }
        `shouldSatisfy` isLeft
      validateProviderOptions orCaps defaultCliOptions { optUsageLog = Just "/tmp/u.jsonl" } defaultSettings
        `shouldBe` Right ()

    it "round-trips usage_log in Settings and applies flag > settings precedence" $ do
      let s = defaultSettings { setUsageLog = Just "/tmp/from-settings.jsonl" }
      Aeson.eitherDecode (Aeson.encode s) `shouldBe` Right s
      let merged = mergeSettings s (defaultSettings { setUsageLog = Just "/tmp/override.jsonl" })
      setUsageLog merged `shouldBe` Just "/tmp/override.jsonl"

      resolveUsageLog (Just " /tmp/from-flag.jsonl ") s `shouldBe` Just "/tmp/from-flag.jsonl"
      resolveUsageLog Nothing s `shouldBe` Just "/tmp/from-settings.jsonl"
      resolveUsageLog (Just "   ") s `shouldBe` Just "/tmp/from-settings.jsonl"
      resolveUsageLog Nothing (defaultSettings { setUsageLog = Just "  " }) `shouldBe` Nothing
