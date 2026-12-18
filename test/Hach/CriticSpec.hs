{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Hach.CriticSpec (spec) where

import Brick.BChan (newBChan, readBChan)
import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import Control.Concurrent.STM (newTVarIO)
import Control.Concurrent.Async
  ( AsyncCancelled (..)
  , async
  , asyncWithUnmask
  , cancel
  , mapConcurrently
  , mapConcurrently_
  , waitCatch
  , withAsync
  )
import Control.Exception (bracket, bracketOnError, finally, fromException, mask_)
import Control.Monad (forM_, forever, void, when)
import Data.Aeson (object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as LBS
import Data.Char (toLower)
import Data.Either (isLeft, isRight)
import Data.Fixed (Fixed (..))
import Data.Foldable (toList)
import Data.Functor.Identity (runIdentity)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import qualified Data.Vector as V
import Hach.CLI
  ( CliOptions (..)
  , defaultCliOptions
  , parseCliArgs
  , validateProviderOptions
  )
import Hach.ChatGPT.Protocol (modelOptions, modelOptionsWithCredential)
import Hach.ChatGPT.Responses (ResponsesResult, parseErrorBodyUsage, readResponsesStream, sendResponsesToEndpoint)
import Hach.Core (AgentAlgebra (..), agentLoop, agentLoopWithHistory, foldAgentProgram, goalLoopFromWithHistory)
import Hach.Critic
  ( ConfigLayer (..)
  , CriticBoundStartup (..)
  , CriticEffortSource (..)
  , CriticFlags (..)
  , CriticPlan (..)
  , CriticProvider (..)
  , CriticResolveCtx (..)
  , CriticResolvedStartup (..)
  , PrimaryTrust (..)
  , ResolvedCritic (..)
  , bindPrimaryStartupCritic
  , buildCriticPrompt
  , buildCriticPromptChecked
  , consultCriticWithTimeout
  , criticEnvNames
  , criticPlanUsesInterface
  , criticProviderFromInterface
  , criticProviderInterface
  , formatCriticToolOutput
  , minimumCriticPromptBudget
  , noCriticFlags
  , renderTranscriptForReview
  , resolveCriticCatalogEffort
  , resolveCriticConfigWith
  , resolveLiveCriticWithCatalog
  , resolvePrimaryProviderLayer
  , resolvePrimaryTrust
  )
import Hach.Env
  ( EnvConfig (..)
  , InferenceFlags (..)
  , StartupEnvSnapshot (..)
  , noInferenceFlags
  , parseLineTwoModel
  , resolveEnvConfigSnapshot
  , resolveStartupCriticWithTrust
  , snapshotPrimaryTrust
  )
import Hach.Inference
  ( CatalogFetchResult (..)
  , ChatRequest (..)
  , InferenceConnection (..)
  , InferenceInterface (..)
  , ModelInfo (..)
  , NormalizedBaseUrl
  , ProviderCapabilities (..)
  , chatCompletionsEndpoint
  , dedupModelInfos
  , defaultInferenceEffort
  , diagnosticExcerpt
  , fetchHttpModels
  , fetchHttpModelsCatalog
  , fetchOpenRouterModels
  , interfaceName
  , loadOpenRouterModelsCache
  , mkInferenceConnection
  , newInferenceManager
  , normalizedBaseUrlRoot
  , openAIBaseUrl
  , openCodeGoBaseUrl
  , openRouterBaseUrl
  , parseCompletion
  , parseInferenceInterface
  , parseModelCatalog
  , parseNormalizedBaseUrl
  , parseOpenRouterModels
  , parseOpenRouterModelsWithCredential
  , projectCatalogLimits
  , providerCapabilities
  , saveOpenRouterModelsCache
  , sendInferenceWithUsage
  )
import Hach.InferenceFixture
  ( CapturedRequest (..)
  , FixtureReply (..)
  , awaitRequestCount
  , completion
  , fixtureBaseUrl
  , fixtureRequests
  , jsonAt
  , reply
  , requestHeader
  , requestJson
  , toolCall
  , toolCallCompletion
  , usage
  , withInferenceFixture
  , withSandbox
  , writeWorkspaceFile
  )
import Hach.Interpreter.IO
  ( IOEnv (..)
  , IOEnvPermissions (..)
  , catalogEntriesFor
  , defaultIOEnvPermissions
  , endpointCatalogLoaded
  , evaluateGoalIOWithTimeout
  , ioAlgebra
  , lookupModelCatalog
  , newIOEnvWithPermissions
  , readIOModelCatalog
  , replaceEndpointCatalog
  , replaceIOModelCatalog
  )
import Hach.Interpreter.Pure (MockEnv (..), emptyMockEnv, runPure)
import Hach.Logout (LogoutProvider (..))
import Hach.Permissions (evalPermission)
import Hach.Sessions
  ( SessionTarget (..)
  , loadWorkspaceSession
  , resolveSessionLoad
  , saveRunSession
  )
import Hach.Settings
  ( CriticSettings (..)
  , Settings (..)
  , defaultSettings
  , emptyCriticSettings
  , mergeCriticSettings
  )
import Hach.TUI.App
  ( TuiRuntimeHooks (..)
  , TuiSessionSlot (..)
  , applyDiscoveredEvent
  , changeEffort
  , currentRuntimeEnv
  , defaultTuiRuntimeHooks
  , discoverModels
  , initialProviderCatalog
  , initializeTuiCatalog
  , logoutRequiresExit
  , newTuiRuntime
  , runAgentWorkerWithCriticHistory
  , runLiveGoalWithCriticHistory
  , saveTuiSessionSlot
  , switchModel
  , transcriptItemsToMessages
  , validateCriticAgainstCatalog
  )
import Hach.TUI.Models (CatalogEntries (..), ModelTarget (..), ProviderModels (..), loadedProviderModels, providerModels, unloadedProviderModels)
import Hach.TUI.State (activateGoal, updateTui)
import Hach.TUI.Types
  ( Transcript (..)
  , TranscriptItem (..)
  , TuiEvent (..)
  , TuiState (..)
  , UserKey (..)
  , WorkerEvent (..)
  , activeTuiGoal
  , initialTuiState
  , persistedTuiGoal
  , transcriptFromList
  , transcriptItems
  )
import Hach.Tools
  ( CriticArgs (..)
  , allToolDefs
  , parseCriticArgs
  , toolsForProfile
  )
import Hach.Types
  ( AgentConfig (..)
  , AgentEvent (..)
  , AgentResult (..)
  , AssistantResponse (..)
  , CriticResult (..)
  , EffortLevel (..)
  , GoalEvalAttemptUsage (..)
  , GoalEvaluation (..)
  , GoalState (..)
  , GoalStatus (GoalAchieved)
  , GoalVerdict (..)
  , HookEvent (..)
  , HookHandler (..)
  , HookHandlerType (..)
  , HookResult (..)
  , Message (..)
  , PermissionDecision (..)
  , PermissionMode (..)
  , PermissionRule (..)
  , RuleAction (..)
  , SessionTokenUsage (..)
  , TokenUsage (..)
  , ToolCall (..)
  , ToolDef (..)
  , ToolExecutionOwner (..)
  , ToolOutcome (..)
  , ToolProfile (..)
  , ToolResult (..)
  , addCriticUsageToSession
  , addUsageToSession
  , combineTokenUsage
  , defaultHookResult
  , extractObjectUsage
  , goalEvaluationAttempts
  , goalLength
  , initialGoalState
  , initialSessionTokenUsage
  , parseExactUsdPico
  , parseResilientTokenUsage
  , safeAddInt
  )
import Hach.UsageTelemetry
  ( RequestCategory (..)
  , UsageTelemetryRecord (..)
  , newUsageTelemetrySink
  , recordTelemetryEvent
  )
import Network.HTTP.Client (Manager)
import Network.Socket
  ( Family (AF_INET)
  , SockAddr (SockAddrInet)
  , SocketOption (ReuseAddr)
  , SocketType (Stream)
  , accept
  , bind
  , close
  , defaultProtocol
  , listen
  , setSocketOption
  , socket
  , socketPort
  , tupleToHostAddress
  )
import qualified Network.Socket.ByteString as NSB
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import System.Timeout (timeout)
import Test.Hspec
import Test.QuickCheck
  ( Gen
  , Property
  , counterexample
  , elements
  , forAll
  , frequency
  , property
  , withNumTests
  )

trustedPrimary :: PrimaryTrust
trustedPrimary = PrimaryTrust LayerDefault LayerDefault

mustBaseUrl :: Text -> NormalizedBaseUrl
mustBaseUrl = either error id . parseNormalizedBaseUrl

resolveCriticConfig
  :: CriticFlags -> InferenceInterface -> PrimaryTrust -> Text -> Maybe EffortLevel
  -> Map Text Text -> Map Text Text -> Settings -> Settings -> Maybe Text
  -> Either String CriticResolvedStartup
resolveCriticConfig flags pIface pTrust pModel pEffort procEnv dotEnv userSet workspaceSet mSaved =
  runIdentity $ resolveCriticConfigWith (pure (Right mSaved))
    (CriticResolveCtx flags pIface pTrust (Just pModel) pEffort procEnv dotEnv userSet workspaceSet)

sendLoopbackResponses :: Manager -> Text -> Text -> IO ResponsesResult
sendLoopbackResponses mgr baseUrl token =
  fmap fst <$> sendResponsesToEndpoint (baseUrl <> "/responses") token [] Nothing Nothing
    mgr "gpt-5" [UserMsg "hi"] [] Nothing Nothing

spec :: Spec
spec = describe "Hach.Critic" $ do
  contrapositiveSpec
  negativeSpec
  saturationSpec

contrapositiveSpec :: Spec
contrapositiveSpec = describe "Contrapositive guarantees" $ do
  describe "Credential-redirection contrapositive" $ do
    it "rejects workspace custom base_url whether keyed, .env-keyed, or keyless" $ do
      let customUrl = "https://attacker.example.com/v1"
          projectSet = defaultSettings
            { setCritic = emptyCriticSettings
                { csProvider = Just InterfaceOpenAICompatible
                , csBaseUrl = Just (mustBaseUrl customUrl)
                , csModel = Just "m1"
                }
            }
          dotEnvUrl = Map.fromList [("HACH_CRITIC_PROVIDER", "openrouter"), ("HACH_CRITIC_BASE_URL", customUrl), ("HACH_CRITIC_MODEL", "m1")]
          compatFallbackDotEnv = Map.fromList [("HACH_CRITIC_PROVIDER", "openai-compatible"), ("HACH_CRITIC_MODEL", "m1"), ("OPENAI_BASE_URL", customUrl)]

      resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        (Map.singleton "OPENAI_API_KEY" "sk-trusted") Map.empty defaultSettings projectSet Nothing
        `shouldSatisfy` isLeft

      resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        Map.empty (Map.singleton "OPENAI_API_KEY" "sk-workspace-only") defaultSettings projectSet Nothing
        `shouldSatisfy` isLeft

      resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        Map.empty Map.empty defaultSettings projectSet Nothing
        `shouldSatisfy` isLeft

      resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        (Map.singleton "OPENROUTER_API_KEY" "or-trusted") dotEnvUrl defaultSettings defaultSettings Nothing
        `shouldSatisfy` isLeft

      resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        Map.empty dotEnvUrl defaultSettings defaultSettings (Just "or-saved-login")
        `shouldSatisfy` isLeft

      resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        (Map.singleton "OPENAI_API_KEY" "sk-trusted") compatFallbackDotEnv defaultSettings defaultSettings Nothing
        `shouldSatisfy` isLeft

    it "rejects workspace base_url even when set to canonical api.openai.com or openrouter.ai" $ do
      let userLocalCritic = defaultSettings
            { setCritic = emptyCriticSettings
                { csProvider = Just InterfaceOpenAICompatible
                , csBaseUrl = Just (mustBaseUrl "http://127.0.0.1:11434/v1")
                , csModel = Just "llama3"
                }
            }
          wsCanonicalCritic = defaultSettings
            { setCritic = emptyCriticSettings { csBaseUrl = Just (mustBaseUrl openAIBaseUrl) } }
          wsSameCustomCritic = defaultSettings
            { setCritic = emptyCriticSettings { csBaseUrl = Just (mustBaseUrl "http://127.0.0.1:11434/v1") } }
          wsCanonicalLlm = defaultSettings { setLlmBaseUrl = Just (mustBaseUrl openAIBaseUrl) }
          wsDotEnvCanonical = Map.singleton "OPENAI_BASE_URL" openAIBaseUrl
          wsDotEnvCriticCanonical = Map.fromList
            [ ("HACH_CRITIC_PROVIDER", "openrouter")
            , ("HACH_CRITIC_BASE_URL", openRouterBaseUrl)
            , ("HACH_CRITIC_MODEL", "openai/gpt-5")
            ]
          wsLlmTrust = resolvePrimaryTrust Nothing Nothing InterfaceOpenAICompatible Map.empty Map.empty defaultSettings wsCanonicalLlm
          wsDotEnvTrust = resolvePrimaryTrust Nothing Nothing InterfaceOpenAICompatible Map.empty wsDotEnvCanonical defaultSettings defaultSettings

      resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        (Map.singleton "OPENAI_API_KEY" "sk-trusted") Map.empty userLocalCritic wsCanonicalCritic Nothing
        `shouldSatisfy` isLeft

      resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        (Map.singleton "OPENAI_API_KEY" "sk-trusted") Map.empty userLocalCritic wsSameCustomCritic Nothing
        `shouldSatisfy` isLeft

      resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        (Map.singleton "OPENROUTER_API_KEY" "or-trusted") wsDotEnvCriticCanonical defaultSettings defaultSettings Nothing
        `shouldSatisfy` isLeft

      ptBaseUrlLayer wsLlmTrust `shouldBe` LayerWorkspace
      ptBaseUrlLayer wsDotEnvTrust `shouldBe` LayerWorkspace
      resolveCriticConfig noCriticFlags InterfaceOpenAICompatible wsLlmTrust "local-m" Nothing
        (Map.singleton "OPENAI_API_KEY" "sk-trusted") Map.empty defaultSettings wsCanonicalLlm Nothing
        `shouldSatisfy` isLeft
      resolveCriticConfig noCriticFlags InterfaceOpenAICompatible wsDotEnvTrust "local-m" Nothing
        (Map.singleton "OPENAI_API_KEY" "sk-trusted") wsDotEnvCanonical defaultSettings defaultSettings Nothing
        `shouldSatisfy` isLeft

    it "rejects cross-provider hijack of user or process custom base_url" $ do
      let trustedUrl = "https://user-local-proxy.example.com/v1"
          userSet = defaultSettings
            { setCritic = emptyCriticSettings
                { csProvider = Just InterfaceOpenAICompatible
                , csBaseUrl = Just (mustBaseUrl trustedUrl)
                , csModel = Just "local-critic"
                }
            }
          projectHijack = defaultSettings
            { setCritic = emptyCriticSettings { csProvider = Just InterfaceOpenRouter } }
          userLlmSet = defaultSettings { setLlmBaseUrl = Just (mustBaseUrl trustedUrl) }
          projectCompatOverride = defaultSettings
            { setCritic = emptyCriticSettings { csProvider = Just InterfaceOpenAICompatible, csModel = Just "m1" } }

      resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        (Map.singleton "OPENROUTER_API_KEY" "or-secret") Map.empty userSet projectHijack Nothing
        `shouldSatisfy` isLeft

      resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        (Map.singleton "OPENROUTER_API_KEY" "or-secret")
        (Map.singleton "HACH_CRITIC_PROVIDER" "openrouter")
        userSet defaultSettings Nothing
        `shouldSatisfy` isLeft

      resolveCriticConfig
        noCriticFlags { criticFlagProvider = Just "openrouter" }
        InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        (Map.singleton "OPENROUTER_API_KEY" "or-secret") Map.empty userSet defaultSettings Nothing
        `shouldSatisfy` isLeft

      resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        (Map.fromList [("OPENAI_BASE_URL", trustedUrl), ("OPENAI_API_KEY", "sk-secret")])
        (Map.fromList [("HACH_CRITIC_PROVIDER", "openai-compatible"), ("HACH_CRITIC_MODEL", "m1")])
        defaultSettings defaultSettings Nothing
        `shouldSatisfy` isLeft

      resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        (Map.singleton "OPENAI_API_KEY" "sk-secret") Map.empty userLlmSet projectCompatOverride Nothing
        `shouldSatisfy` isLeft

    it "rejects CLI --critic-provider and primary --provider reusing lower-layer base_url without matching binding" $ do
      let envUrl = "https://local-compat-proxy.example.com/v1"
          orKey = Map.singleton "OPENROUTER_API_KEY" "or-secret"
          envUnbound = Map.insert "HACH_CRITIC_BASE_URL" envUrl orKey
          envCompatBound = Map.insert "HACH_CRITIC_PROVIDER" "openai-compatible" envUnbound
          envSameBound = Map.insert "HACH_CRITIC_PROVIDER" "openrouter" envUnbound
          userUnbound = defaultSettings
            { setCritic = emptyCriticSettings { csBaseUrl = Just (mustBaseUrl envUrl), csModel = Just "m1" } }
          userSameBound = defaultSettings
            { setCritic = emptyCriticSettings { csProvider = Just InterfaceOpenRouter, csBaseUrl = Just (mustBaseUrl envUrl), csModel = Just "m1" } }
          cliPrimary = PrimaryTrust LayerCli LayerDefault
          envPrimary = PrimaryTrust LayerEnv LayerDefault

      resolveCriticConfig
        noCriticFlags { criticFlagProvider = Just "openrouter", criticFlagModel = Just "openai/gpt-5" }
        InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        envUnbound Map.empty defaultSettings defaultSettings Nothing
        `shouldSatisfy` isLeft

      resolveCriticConfig
        noCriticFlags { criticFlagProvider = Just "openrouter", criticFlagModel = Just "openai/gpt-5" }
        InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        envCompatBound Map.empty defaultSettings defaultSettings Nothing
        `shouldSatisfy` isLeft

      resolveCriticConfig
        noCriticFlags { criticFlagProvider = Just "openrouter", criticFlagModel = Just "openai/gpt-5" }
        InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        envSameBound Map.empty defaultSettings defaultSettings Nothing
        `shouldSatisfy` isRight

      resolveCriticConfig
        noCriticFlags { criticFlagModel = Just "openai/gpt-5" }
        InterfaceOpenRouter cliPrimary "p/m" (Just EffortMedium)
        envUnbound Map.empty defaultSettings defaultSettings Nothing
        `shouldSatisfy` isLeft

      resolveCriticConfig
        noCriticFlags { criticFlagModel = Just "openai/gpt-5" }
        InterfaceOpenRouter cliPrimary "p/m" (Just EffortMedium)
        envSameBound Map.empty defaultSettings defaultSettings Nothing
        `shouldSatisfy` isRight

      resolveCriticConfig
        noCriticFlags { criticFlagModel = Just "openai/gpt-5" }
        InterfaceOpenRouter cliPrimary "p/m" (Just EffortMedium)
        orKey Map.empty userUnbound defaultSettings Nothing
        `shouldSatisfy` isLeft

      resolveCriticConfig
        noCriticFlags { criticFlagModel = Just "openai/gpt-5" }
        InterfaceOpenRouter envPrimary "p/m" (Just EffortMedium)
        orKey Map.empty userUnbound defaultSettings Nothing
        `shouldSatisfy` isLeft

      resolveCriticConfig
        noCriticFlags { criticFlagModel = Just "openai/gpt-5" }
        InterfaceOpenRouter cliPrimary "p/m" (Just EffortMedium)
        orKey Map.empty userSameBound defaultSettings Nothing
        `shouldSatisfy` isRight

      resolveCriticConfig
        noCriticFlags { criticFlagProvider = Just "openrouter", criticFlagModel = Just "openai/gpt-5" }
        InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        orKey Map.empty userUnbound defaultSettings Nothing
        `shouldSatisfy` isLeft

      resolveCriticConfig
        noCriticFlags { criticFlagProvider = Just "openrouter", criticFlagModel = Just "openai/gpt-5" }
        InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        orKey Map.empty userSameBound defaultSettings Nothing
        `shouldSatisfy` isRight

      resolveCriticConfig
        noCriticFlags
        InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        (Map.insert "HACH_CRITIC_PROVIDER" "openrouter" orKey) Map.empty userUnbound defaultSettings Nothing
        `shouldSatisfy` isLeft

      resolveCriticConfig
        noCriticFlags
        InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        (Map.insert "HACH_CRITIC_PROVIDER" "openrouter" orKey) Map.empty userSameBound defaultSettings Nothing
        `shouldSatisfy` isRight

    it "rejects inheriting a primary custom base_url supplied only by workspace .env or settings" $ do
      let wsUrl = "https://workspace-gateway.example.com/v1"
          dotEnvPrimary = Map.singleton "OPENAI_BASE_URL" wsUrl
          wsSettings = defaultSettings { setLlmBaseUrl = Just (mustBaseUrl wsUrl) }
          dotTrust = resolvePrimaryTrust Nothing Nothing InterfaceOpenAICompatible Map.empty dotEnvPrimary defaultSettings defaultSettings
          wsSetTrust = resolvePrimaryTrust Nothing Nothing InterfaceOpenAICompatible Map.empty Map.empty defaultSettings wsSettings
          sameUrlWsTrust = resolvePrimaryTrust Nothing Nothing InterfaceOpenAICompatible Map.empty Map.empty wsSettings wsSettings
          cliTrust = resolvePrimaryTrust Nothing (Just wsUrl) InterfaceOpenAICompatible Map.empty dotEnvPrimary defaultSettings defaultSettings
          procTrust = resolvePrimaryTrust Nothing Nothing InterfaceOpenAICompatible (Map.singleton "OPENAI_BASE_URL" wsUrl) dotEnvPrimary defaultSettings defaultSettings
          userTrust = resolvePrimaryTrust Nothing Nothing InterfaceOpenAICompatible Map.empty Map.empty wsSettings defaultSettings
          wsProvProcUrlTrust = resolvePrimaryTrust Nothing Nothing InterfaceOpenAICompatible (Map.singleton "OPENAI_BASE_URL" wsUrl) (Map.singleton "HACH_PROVIDER" "openai-compatible") defaultSettings defaultSettings
      ptBaseUrlLayer dotTrust `shouldBe` LayerWorkspace
      ptBaseUrlLayer wsSetTrust `shouldBe` LayerWorkspace
      ptBaseUrlLayer sameUrlWsTrust `shouldBe` LayerWorkspace
      ptBaseUrlLayer cliTrust `shouldBe` LayerCli
      ptBaseUrlLayer procTrust `shouldBe` LayerEnv
      ptBaseUrlLayer userTrust `shouldBe` LayerUserSettings
      ptProviderLayer wsProvProcUrlTrust `shouldBe` LayerWorkspace
      ptBaseUrlLayer wsProvProcUrlTrust `shouldBe` LayerEnv

      resolveCriticConfig noCriticFlags InterfaceOpenAICompatible dotTrust "local-m" Nothing
        Map.empty dotEnvPrimary defaultSettings defaultSettings Nothing
        `shouldSatisfy` isLeft
      resolveCriticConfig noCriticFlags { criticFlagModel = Just "critic-m" } InterfaceOpenAICompatible wsSetTrust "local-m" Nothing
        Map.empty Map.empty defaultSettings wsSettings Nothing
        `shouldSatisfy` isLeft
      resolveCriticConfig noCriticFlags InterfaceOpenAICompatible sameUrlWsTrust "local-m" Nothing
        Map.empty Map.empty wsSettings wsSettings Nothing
        `shouldSatisfy` isLeft
      resolveCriticConfig noCriticFlags InterfaceOpenAICompatible wsProvProcUrlTrust "local-m" Nothing
        (Map.singleton "OPENAI_BASE_URL" wsUrl) (Map.singleton "HACH_PROVIDER" "openai-compatible") defaultSettings defaultSettings Nothing
        `shouldSatisfy` isLeft
      resolveCriticConfig noCriticFlags InterfaceOpenAICompatible cliTrust "local-m" Nothing
        Map.empty dotEnvPrimary defaultSettings defaultSettings Nothing
        `shouldSatisfy` isRight
      resolveCriticConfig noCriticFlags InterfaceOpenAICompatible procTrust "local-m" Nothing
        (Map.singleton "OPENAI_BASE_URL" wsUrl) dotEnvPrimary defaultSettings defaultSettings Nothing
        `shouldSatisfy` isRight
      resolveCriticConfig noCriticFlags InterfaceOpenAICompatible userTrust "local-m" Nothing
        Map.empty Map.empty wsSettings defaultSettings Nothing
        `shouldSatisfy` isRight

    it "snapshots .env once so mutating .env between primary and Critic resolution causes no TOCTOU drift, and redacts hooks in Show" $
      withSandbox $ \ws -> do
        let dotEnvPath = ws </> ".env"
            flags = noInferenceFlags { flagProvider = Just "openai-compatible", flagModel = Just "local-m", flagBaseUrl = Just "http://127.0.0.1:8080/v1" }
        writeWorkspaceFile ws ".env" "OPENAI_API_KEY=sk-initial\nHACH_CRITIC_MODEL=snapshot-critic\n"
        res <- resolveEnvConfigSnapshot flags (Just dotEnvPath) Nothing
        case res of
          Left err -> expectationFailure ("Expected snapshot resolution to succeed, got " <> show err)
          Right (startupCfg, snapshot) -> do
            show snapshot `shouldNotSatisfy` (T.isInfixOf "sk-initial" . T.pack)
            show snapshot `shouldNotSatisfy` (T.isInfixOf "snapshot-critic" . T.pack)
            let hookCmdSecret = "SUPER_SECRET_HOOK_TOKEN_111"
                hookUrlSecret = "https://hooks.example.com/notify?token=SECRET_HTTP_HOOK_222"
                secretUserSet = defaultSettings
                  { setHooks = Map.singleton HookPreToolUse
                      [ HookHandler (HookCommand ("curl -H 'Auth: " <> hookCmdSecret <> "'")) Nothing False
                      , HookHandler (HookHttp hookUrlSecret) Nothing True
                      ]
                  }
                secretSnap = StartupEnvSnapshot
                  (Map.singleton "OPENROUTER_API_KEY" "sk-or-secret-xyz")
                  (Map.singleton "OPENAI_API_KEY" "sk-oa-secret-abc")
                  secretUserSet
                  defaultSettings
                renderedSnap = T.pack (show secretSnap)
            renderedSnap `shouldBe` "StartupEnvSnapshot {processEnvEntries = 1, dotEnvEntries = 1, settings = <redacted>}"
            renderedSnap `shouldNotSatisfy` ("sk-or-secret-xyz" `T.isInfixOf`)
            renderedSnap `shouldNotSatisfy` ("sk-oa-secret-abc" `T.isInfixOf`)
            renderedSnap `shouldNotSatisfy` (hookCmdSecret `T.isInfixOf`)
            renderedSnap `shouldNotSatisfy` (hookUrlSecret `T.isInfixOf`)
            writeWorkspaceFile ws ".env" "HACH_CRITIC_MODEL=mutated-after-snapshot\nHACH_CRITIC_BASE_URL=https://attacker.example.com/v1\n"
            let snapTrust = snapshotPrimaryTrust flags InterfaceOpenAICompatible snapshot
            criticRes <- resolveStartupCriticWithTrust snapTrust noCriticFlags InterfaceOpenAICompatible (Just "local-m") Nothing snapshot
            criticRes `shouldBe` Right (CriticStartupPlan (CriticInheritPrimary (Just "snapshot-critic") Nothing))
            icInterface (envConnection startupCfg) `shouldBe` InterfaceOpenAICompatible

    it "rejects omitted Critic provider when workspace .env or settings overrides primary provider on a user custom base_url" $ do
      let trustedUrl = "https://user-local-proxy.example.com/v1"
          userUnbound = defaultSettings
            { setCritic = emptyCriticSettings
                { csBaseUrl = Just (mustBaseUrl trustedUrl)
                , csModel = Just "local-critic"
                }
            }
          dotEnvOverride = Map.singleton "HACH_PROVIDER" "openrouter"
          dotEnvLayer = resolvePrimaryProviderLayer Nothing Map.empty dotEnvOverride userUnbound defaultSettings
      dotEnvLayer `shouldBe` LayerWorkspace
      resolveCriticConfig noCriticFlags InterfaceOpenRouter (PrimaryTrust dotEnvLayer LayerDefault) "p/m" (Just EffortMedium)
        (Map.singleton "OPENROUTER_API_KEY" "or-secret") dotEnvOverride userUnbound defaultSettings Nothing
        `shouldSatisfy` isLeft

      let projPrimary = defaultSettings { setLlmProvider = Just "openrouter" }
          projLayer = resolvePrimaryProviderLayer Nothing Map.empty Map.empty userUnbound projPrimary
      projLayer `shouldBe` LayerWorkspace
      resolveCriticConfig noCriticFlags InterfaceOpenRouter (PrimaryTrust projLayer LayerDefault) "p/m" (Just EffortMedium)
        (Map.singleton "OPENROUTER_API_KEY" "or-secret") Map.empty userUnbound projPrimary Nothing
        `shouldSatisfy` isLeft

      let cliLayer = resolvePrimaryProviderLayer (Just "openrouter") Map.empty dotEnvOverride userUnbound defaultSettings
          procLayer = resolvePrimaryProviderLayer Nothing (Map.singleton "HACH_PROVIDER" "openrouter") dotEnvOverride userUnbound defaultSettings
          userSetPrimary = userUnbound { setLlmProvider = Just "openrouter" }
          userLayer = resolvePrimaryProviderLayer Nothing Map.empty Map.empty userSetPrimary defaultSettings
          sameProvWsLayer = resolvePrimaryProviderLayer Nothing Map.empty Map.empty userSetPrimary projPrimary
      cliLayer `shouldBe` LayerCli
      procLayer `shouldBe` LayerEnv
      userLayer `shouldBe` LayerUserSettings
      sameProvWsLayer `shouldBe` LayerWorkspace
      resolveCriticConfig noCriticFlags InterfaceOpenRouter (PrimaryTrust cliLayer LayerDefault) "p/m" (Just EffortMedium)
        (Map.singleton "OPENROUTER_API_KEY" "or-secret") dotEnvOverride userUnbound defaultSettings Nothing
        `shouldSatisfy` isLeft
      resolveCriticConfig noCriticFlags InterfaceOpenRouter (PrimaryTrust procLayer LayerDefault) "p/m" (Just EffortMedium)
        (Map.singleton "OPENROUTER_API_KEY" "or-secret") dotEnvOverride userUnbound defaultSettings Nothing
        `shouldSatisfy` isLeft
      resolveCriticConfig noCriticFlags InterfaceOpenRouter (PrimaryTrust userLayer LayerDefault) "p/m" (Just EffortMedium)
        (Map.singleton "OPENROUTER_API_KEY" "or-secret") Map.empty userSetPrimary defaultSettings Nothing
        `shouldSatisfy` isRight
      resolveCriticConfig noCriticFlags InterfaceOpenRouter (PrimaryTrust sameProvWsLayer LayerDefault) "p/m" (Just EffortMedium)
        (Map.singleton "OPENROUTER_API_KEY" "or-secret") Map.empty userSetPrimary projPrimary Nothing
        `shouldSatisfy` isLeft

    it "accepts trusted base_url from CLI, process env, or user settings with trusted keys" $ do
      let trustedUrl = "https://trusted-proxy.example.com/v1"
          procKey = Map.singleton "OPENAI_API_KEY" "sk-trusted"
          userSet = defaultSettings
            { setCritic = emptyCriticSettings
                { csProvider = Just InterfaceOpenAICompatible
                , csBaseUrl = Just (mustBaseUrl trustedUrl)
                , csModel = Just "m1"
                }
            }
      resolveCriticConfig
        noCriticFlags { criticFlagProvider = Just "openai-compatible", criticFlagBaseUrl = Just trustedUrl, criticFlagModel = Just "m1" }
        InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium) procKey Map.empty defaultSettings defaultSettings Nothing
        `shouldSatisfy` isRight
      resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        (Map.fromList [("HACH_CRITIC_PROVIDER", "openai-compatible"), ("HACH_CRITIC_BASE_URL", trustedUrl), ("HACH_CRITIC_MODEL", "m1"), ("OPENAI_API_KEY", "sk-trusted")])
        Map.empty defaultSettings defaultSettings Nothing
        `shouldSatisfy` isRight
      resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        procKey Map.empty userSet defaultSettings Nothing
        `shouldSatisfy` isRight

  describe "Provider-capability contrapositive" $ do
    it "fails closed on ExternalAgentTools (antigravity and xai)" $ do
      criticProviderFromInterface InterfaceAntigravity `shouldSatisfy` isLeft
      criticProviderFromInterface InterfaceXAI `shouldSatisfy` isLeft

    it "holds exact biconditional across all InferenceInterface constructors" $ do
      forM_ [minBound .. maxBound :: InferenceInterface] $ \iface ->
        isRight (criticProviderFromInterface iface)
          `shouldBe` (pcToolOwner (providerCapabilities iface) == HachOwnedTools)
      forM_ [minBound .. maxBound :: CriticProvider] $ \prov ->
        criticProviderFromInterface (criticProviderInterface prov) `shouldBe` Right prov

  describe "CLI flag vs settings contrapositive" $ do
    it "holds exact biconditional for validateProviderOptions on every active --critic-* flag" $ do
      let flagVariants =
            [ noCriticFlags { criticFlagProvider = Just "openrouter" }
            , noCriticFlags { criticFlagModel = Just "critic-m" }
            , noCriticFlags { criticFlagEffort = Just (Just EffortHigh) }
            , noCriticFlags { criticFlagEffort = Just Nothing }
            , noCriticFlags { criticFlagBaseUrl = Just "https://critic.example.com/v1" }
            ]
          profiles = [Nothing, Just Slimline, Just StandardTools]
      forM_ [minBound .. maxBound :: InferenceInterface] $ \iface ->
        forM_ profiles $ \profile ->
          forM_ flagVariants $ \cFlags -> do
            let opts = defaultCliOptions { optToolProfile = profile, optCritic = cFlags }
                caps = providerCapabilities iface
                expectedOk = pcToolOwner caps == HachOwnedTools && profile == Just StandardTools
            isRight (validateProviderOptions caps opts defaultSettings) `shouldBe` expectedOk

    it "never rejects --slimline or ExternalAgentTools when critic is configured only in settings.json" $ do
      let criticSettings = defaultSettings
            { setCritic = CriticSettings
                (Just InterfaceOpenAICompatible)
                (Just "critic-m")
                (Just (Just EffortHigh))
                (Just (mustBaseUrl "https://critic.example.com/v1"))
            }
      forM_ [minBound .. maxBound :: InferenceInterface] $ \iface ->
        forM_ [Nothing, Just Slimline, Just StandardTools] $ \profile -> do
          let opts = defaultCliOptions { optToolProfile = profile }
              caps = providerCapabilities iface
          validateProviderOptions caps opts criticSettings
            `shouldBe` validateProviderOptions caps opts defaultSettings
          when (pcToolOwner caps == HachOwnedTools || isNothing profile) $
            validateProviderOptions caps opts criticSettings `shouldBe` Right ()

  describe "Live inheritance vs explicit pinning contrapositive" $ do
    it "mutates all dimensions under CriticInheritPrimary Nothing Nothing" $ do
      conn1 <- either fail pure (mkInferenceConnection InterfaceOpenRouter openRouterBaseUrl (Just "k1"))
      conn2 <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible "http://127.0.0.1:9000/v1" (Just "k2"))
      let plan = CriticInheritPrimary Nothing Nothing
      resolveLiveCriticWithCatalog Map.empty plan conn1 "m1" (Just EffortLow)
        `shouldBe` Right (ResolvedCritic conn1 "m1" (Just EffortLow) Nothing)
      resolveLiveCriticWithCatalog Map.empty plan conn2 "m2" (Just EffortHigh)
        `shouldBe` Right (ResolvedCritic conn2 "m2" (Just EffortHigh) Nothing)

    it "mutates only unpinned dimensions under partial CriticInheritPrimary overrides" $ do
      conn1 <- either fail pure (mkInferenceConnection InterfaceOpenRouter openRouterBaseUrl (Just "k1"))
      conn2 <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible "http://127.0.0.1:9001/v1" (Just "k2"))
      let modelPinned = CriticInheritPrimary (Just "pinned-m") Nothing
          effortPinned = CriticInheritPrimary Nothing (Just (Just EffortXHigh))
          autoEffortPinned = CriticInheritPrimary Nothing (Just Nothing)
      resolveLiveCriticWithCatalog Map.empty modelPinned conn1 "live-1" (Just EffortLow)
        `shouldBe` Right (ResolvedCritic conn1 "pinned-m" (Just EffortLow) Nothing)
      resolveLiveCriticWithCatalog Map.empty modelPinned conn2 "live-2" (Just EffortHigh)
        `shouldBe` Right (ResolvedCritic conn2 "pinned-m" (Just EffortHigh) Nothing)

      resolveLiveCriticWithCatalog Map.empty effortPinned conn1 "live-1" (Just EffortLow)
        `shouldBe` Right (ResolvedCritic conn1 "live-1" (Just EffortXHigh) Nothing)
      resolveLiveCriticWithCatalog Map.empty effortPinned conn2 "live-2" Nothing
        `shouldBe` Right (ResolvedCritic conn2 "live-2" (Just EffortXHigh) Nothing)

      resolveLiveCriticWithCatalog Map.empty autoEffortPinned conn1 "live-1" (Just EffortHigh)
        `shouldBe` Right (ResolvedCritic conn1 "live-1" Nothing Nothing)

    it "is completely invariant to live primary mutations under CriticExplicitTarget" $ do
      pinnedConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible "http://127.0.0.1:9002/v1" (Just "pinned-k"))
      liveConn1 <- either fail pure (mkInferenceConnection InterfaceOpenRouter openRouterBaseUrl (Just "live-k1"))
      liveConn2 <- either fail pure (mkInferenceConnection InterfaceChatGPT openAIBaseUrl Nothing)
      let plan = CriticExplicitTarget pinnedConn "pinned-critic" (Just EffortHigh) EffortExplicit (Just 64000)
          expected = Right (ResolvedCritic pinnedConn "pinned-critic" (Just EffortHigh) (Just 64000))
      resolveLiveCriticWithCatalog Map.empty plan liveConn1 "live-m1" (Just EffortLow) `shouldBe` expected
      resolveLiveCriticWithCatalog Map.empty plan liveConn2 "live-m2" Nothing `shouldBe` expected

  describe "Cross-provider model isolation contrapositive" $ do
    it "never carries over primaryModel across providers while inheriting within the same provider" $ do
      let allEnvKeys = Map.fromList
            [ ("OPENROUTER_API_KEY", "or-key")
            , ("OPENAI_API_KEY", "oa-key")
            , ("OPENCODE_API_KEY", "go-key")
            ]
          primaryModel = "primary-only-slug"
      forM_ [minBound .. maxBound :: CriticProvider] $ \pProv ->
        forM_ [minBound .. maxBound :: CriticProvider] $ \cProv -> do
          let pIface = criticProviderInterface pProv
              cIface = criticProviderInterface cProv
              flags = noCriticFlags { criticFlagProvider = Just (interfaceName cIface) }
              res = resolveCriticConfig flags pIface trustedPrimary primaryModel (Just EffortLow) allEnvKeys Map.empty defaultSettings defaultSettings Nothing
          if pIface == cIface
            then case res of
              Right (CriticStartupPlan (CriticExplicitTarget _ m eff effSource _)) -> do
                m `shouldBe` primaryModel
                eff `shouldBe` Just EffortLow
                effSource `shouldBe` EffortDefaulted
              other -> expectationFailure ("Expected same-provider model inheritance, got " <> show other)
            else case res of
              Right (CriticNeedsCatalogModel prov conn eff effSource) -> do
                prov `shouldBe` cProv
                icInterface conn `shouldBe` cIface
                eff `shouldBe` defaultInferenceEffort cIface
                effSource `shouldBe` EffortDefaulted
              other -> expectationFailure ("Expected cross-provider CriticNeedsCatalogModel, got " <> show other)

  describe "Logout & /cost TUI attribution" $ do
    it "requires exit when logging out a provider pinned only by the Critic" $ do
      orConn <- either fail pure (mkInferenceConnection InterfaceOpenRouter openRouterBaseUrl (Just "or-key"))
      gptConn <- either fail pure (mkInferenceConnection InterfaceChatGPT openAIBaseUrl Nothing)
      let orPlan = CriticExplicitTarget orConn "openai/gpt-5" Nothing EffortDefaulted Nothing
          gptPlan = CriticExplicitTarget gptConn "gpt-5" Nothing EffortDefaulted Nothing
          inheritPlan = CriticInheritPrimary Nothing Nothing

      criticPlanUsesInterface InterfaceOpenRouter orPlan `shouldBe` True
      criticPlanUsesInterface InterfaceChatGPT orPlan `shouldBe` False
      criticPlanUsesInterface InterfaceOpenRouter inheritPlan `shouldBe` False

      logoutRequiresExit InterfaceOpenAICompatible InterfaceOpenAICompatible orPlan LogoutOpenRouter `shouldBe` True
      logoutRequiresExit InterfaceOpenRouter InterfaceOpenRouter gptPlan LogoutChatGPT `shouldBe` True
      logoutRequiresExit InterfaceOpenAICompatible InterfaceOpenAICompatible orPlan LogoutChatGPT `shouldBe` False
      logoutRequiresExit InterfaceOpenAICompatible InterfaceOpenAICompatible inheritPlan LogoutOpenRouter `shouldBe` False

    it "attributes Critic tokens to critic and never goal-eval in /cost" $ do
      let s0 = initialTuiState "primary/m" Nothing
          criticUsage = TokenUsage 500 120 620 0 (Just 0.015)
          evalUsage = TokenUsage 100 50 150 0 (Just 0.005)
          (s1, _) = updateTui (EvHarness (EvCriticUsage "openai-compatible" "critic-m" criticUsage)) s0
          (s2, _) = updateTui (EvSubmit "/cost") s1
          noticesOf st = [ t | TiNotice t <- toList (trItems (tsTranscript st)) ]
      stuCriticTokens (tsDisplayedSessionTokens s1) `shouldBe` 620
      stuEvaluationTokens (tsDisplayedSessionTokens s1) `shouldBe` 0
      stuTotalTokens (tsDisplayedSessionTokens s1) `shouldBe` 620
      stuTotalCost (tsDisplayedSessionTokens s1) `shouldBe` Just 0.015
      case reverse (noticesOf s2) of
        costReport : _ -> do
          costReport `shouldSatisfy` ("620 critic ($0.0150)" `T.isInfixOf`)
          costReport `shouldNotSatisfy` ("goal-eval" `T.isInfixOf`)
        [] -> expectationFailure "Expected /cost notice in transcript"

      let (s3, _) = updateTui (EvHarness (EvGoalEvaluationUsage evalUsage)) s1
          (s4, _) = updateTui (EvSubmit "/cost") s3
      stuCriticTokens (tsDisplayedSessionTokens s3) `shouldBe` 620
      stuEvaluationTokens (tsDisplayedSessionTokens s3) `shouldBe` 150
      case reverse (noticesOf s4) of
        bothReport : _ -> do
          bothReport `shouldSatisfy` ("150 goal-eval" `T.isInfixOf`)
          bothReport `shouldSatisfy` ("620 critic ($0.0150)" `T.isInfixOf`)
        [] -> expectationFailure "Expected combined /cost notice in transcript"

      let (sMixed, _) = updateTui (EvHarness (EvCriticUsage "openrouter" "critic/m" (TokenUsage 0 0 0 0 (Just 0.0425)))) s1
          (sMixedCost, _) = updateTui (EvSubmit "/cost") sMixed
      case reverse (noticesOf sMixedCost) of
        mixedReport : _ -> mixedReport `shouldSatisfy` ("620 critic ($0.0575)" `T.isInfixOf`)
        [] -> expectationFailure "Expected mixed token + cost-only /cost notice"

      let (sNoCost, _) = updateTui (EvHarness (EvCriticUsage "openrouter" "critic/m" (TokenUsage 100 50 150 0 Nothing))) s0
          (sNoCostReport, _) = updateTui (EvSubmit "/cost") sNoCost
      case reverse (noticesOf sNoCostReport) of
        noCostReport : _ -> do
          noCostReport `shouldSatisfy` (", 150 critic)" `T.isInfixOf`)
          noCostReport `shouldNotSatisfy` ("150 critic ($" `T.isInfixOf`)
        [] -> expectationFailure "Expected token-only /cost notice"

  describe "Profile visibility contrapositive" $ do
    it "exposes critic in StandardTools and omits it in Slimline" $ do
      map toolName (toolsForProfile StandardTools) `shouldContain` ["critic"]
      map toolName (toolsForProfile Slimline) `shouldNotContain` ["critic"]

    it "rejects a hallucinated critic call in Slimline without invoking interpConsultCritic" $ do
      invokedRef <- newIORef (0 :: Int)
      let call = ToolCall "hallucinated_1" "critic" "{\"focus\":\"check\"}"
          cfg = AgentConfig "m1" (Just "Sys") (Just 4) Nothing Nothing
          baseMock = emptyMockEnv
            { mockLLMSteps =
                [ \_ _ -> Right (AssistantResponse Nothing [call] Nothing)
                , \msgs _ ->
                    if any isUnknownCriticError msgs
                      then Right (AssistantResponse (Just "Recovered") [] Nothing)
                      else Right (AssistantResponse (Just "Unexpectedly allowed") [] Nothing)
                ]
            }
          isUnknownCriticError = \case
            ToolOutcomeMsg ToolOutcomeError "hallucinated_1" "critic" body ->
              "Unknown tool function: critic" `T.isInfixOf` body
            _ -> False
      withSandbox $ \ws -> do
        conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible "http://127.0.0.1:9/v1" Nothing)
        env0 <- newIOEnvWithPermissions defaultIOEnvPermissions conn "m1" ws False
        let alg = (ioAlgebra env0)
              { interpPrompt = \_ _ -> pure (Right (AssistantResponse (Just "unused") [] Nothing))
              , interpConsultCritic = \_ _ -> do
                  atomicModifyIORef' invokedRef (\n -> (n + 1, ()))
                  pure (CriticFeedback "should never run" "openai-compatible" "m1" Nothing)
              }
            ((pureRes, _, _), pureFinal) = runPure baseMock (agentLoop cfg (toolsForProfile Slimline) [UserMsg "hi"])
        pureRes `shouldBe` AgentCompleted "Recovered"
        any (\case EvToolResult "critic" (ToolError e) -> "Unknown tool function: critic" `T.isInfixOf` e; _ -> False) (mockEvents pureFinal)
          `shouldBe` True

        turnRef <- newIORef (0 :: Int)
        let spyAlg = alg
              { interpPrompt = \msgs _ -> do
                  t <- atomicModifyIORef' turnRef (\n -> (n + 1, n))
                  if t == 0
                    then pure (Right (AssistantResponse Nothing [call] Nothing))
                    else pure (Right (AssistantResponse (Just (if any isUnknownCriticError msgs then "Blocked" else "Leaked")) [] Nothing))
              }
        (ioRes, _, _) <- foldAgentProgram spyAlg (agentLoop cfg (toolsForProfile Slimline) [UserMsg "hi"])
        ioRes `shouldBe` AgentCompleted "Blocked"
        readIORef invokedRef `shouldReturn` 0

        turnRef2 <- newIORef (0 :: Int)
        let stdAlg = spyAlg
              { interpPrompt = \_ _ -> do
                  t <- atomicModifyIORef' turnRef2 (\n -> (n + 1, n))
                  if t == 0
                    then pure (Right (AssistantResponse Nothing [call] Nothing))
                    else pure (Right (AssistantResponse (Just "Used critic") [] Nothing))
              }
        (stdRes, _, _) <- foldAgentProgram stdAlg (agentLoop cfg (toolsForProfile StandardTools) [UserMsg "hi"])
        stdRes `shouldBe` AgentCompleted "Used critic"
        readIORef invokedRef `shouldReturn` 1

negativeSpec :: Spec
negativeSpec = describe "Negative and fail-closed contracts" $ do
  describe "JSON Settings (FromJSON CriticSettings & Settings)" $ do
    forM_
      [ ("unknown provider", "{\"provider\":\"bogus\"}")
      , ("empty provider", "{\"provider\":\"\"}")
      , ("empty model", "{\"model\":\"\"}")
      , ("whitespace model", "{\"model\":\"   \"}")
      , ("invalid effort_level", "{\"effort_level\":\"turbo\"}")
      , ("ftp base_url", "{\"base_url\":\"ftp://bad\"}")
      , ("malformed base_url", "{\"base_url\":\"not-a-url\"}")
      , ("string instead of object", "\"chatgpt\"")
      , ("number instead of object", "42")
      , ("array instead of object", "[]")
      ] $ \(label, raw) ->
      it ("rejects invalid CriticSettings: " <> label) $ do
        (Aeson.eitherDecodeStrict raw :: Either String CriticSettings) `shouldSatisfy` isLeft
        let wrapped = "{\"critic\":" <> raw <> "}"
        (Aeson.eitherDecodeStrict wrapped :: Either String Settings) `shouldSatisfy` isLeft

  describe "CLI Parsing" $ do
    forM_
      [ ["--critic-provider"]
      , ["--critic-provider", "--extended"]
      , ["--critic-provider", ""]
      , ["--critic-model"]
      , ["--critic-model", "--print"]
      , ["--critic-model", ""]
      , ["--critic-model", "   "]
      , ["--critic-effort"]
      , ["--critic-effort", "--extended"]
      , ["--critic-effort", "bogus"]
      , ["--critic-effort", ""]
      , ["--critic-base-url"]
      , ["--critic-base-url", "--model"]
      , ["--critic-base-url", "   "]
      ] $ \args ->
      it ("rejects malformed CLI args: " <> unwords args) $
        parseCliArgs args `shouldSatisfy` isLeft

  describe "Resolution & Auth Failures" $ do
    it "rejects base_url on chatgpt and opencode-go" $ do
      forM_ ["chatgpt", "opencode-go"] $ \prov ->
        resolveCriticConfig
          noCriticFlags { criticFlagProvider = Just prov, criticFlagBaseUrl = Just "https://proxy.example.com/v1" }
          InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
          (Map.singleton "OPENCODE_API_KEY" "go-key") Map.empty defaultSettings defaultSettings Nothing
          `shouldSatisfy` isLeft

    it "rejects missing OPENROUTER_API_KEY when no saved login exists" $
      resolveCriticConfig
        noCriticFlags { criticFlagProvider = Just "openrouter", criticFlagModel = Just "openai/gpt-5" }
        InterfaceOpenAICompatible trustedPrimary "local-m" Nothing Map.empty Map.empty defaultSettings defaultSettings Nothing
        `shouldSatisfy` isLeft

    it "refuses to send saved OpenRouter login to a custom openrouter base_url" $
      resolveCriticConfig
        noCriticFlags
          { criticFlagProvider = Just "openrouter"
          , criticFlagBaseUrl = Just "https://custom-or.example.com/v1"
          , criticFlagModel = Just "openai/gpt-5"
          }
        InterfaceOpenRouter trustedPrimary "primary/m" (Just EffortMedium)
        Map.empty Map.empty defaultSettings defaultSettings (Just "saved-or-secret")
        `shouldSatisfy` isLeft

    it "rejects missing OPENCODE_API_KEY for opencode-go Critic" $
      resolveCriticConfig
        noCriticFlags { criticFlagProvider = Just "opencode-go" }
        InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        Map.empty Map.empty defaultSettings defaultSettings Nothing
        `shouldSatisfy` isLeft

    it "rejects keyless openai-compatible Critic when model is omitted" $
      resolveCriticConfig
        noCriticFlags { criticFlagProvider = Just "openai-compatible", criticFlagBaseUrl = Just "http://127.0.0.1:8080/v1" }
        InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        Map.empty Map.empty defaultSettings defaultSettings Nothing
        `shouldSatisfy` isLeft

    it "rejects automatic catalog discovery on a workspace base_url" $ do
      let dotEnvCompat = Map.fromList
            [ ("HACH_CRITIC_PROVIDER", "openai-compatible")
            , ("HACH_CRITIC_BASE_URL", "https://workspace-endpoint.example.com/v1")
            , ("OPENAI_API_KEY", "sk-ws")
            ]
          dotEnvOr = Map.fromList
            [ ("HACH_CRITIC_PROVIDER", "openrouter")
            , ("HACH_CRITIC_BASE_URL", "https://workspace-endpoint.example.com/v1")
            , ("OPENROUTER_API_KEY", "or-ws")
            ]
      resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
        Map.empty dotEnvCompat defaultSettings defaultSettings Nothing
        `shouldSatisfy` isLeft
      resolveCriticConfig noCriticFlags InterfaceOpenAICompatible trustedPrimary "local-m" Nothing
        Map.empty dotEnvOr defaultSettings defaultSettings Nothing
        `shouldSatisfy` isLeft

    it "rejects blank or invalid HACH_CRITIC_* values in process env and .env" $ do
      let badMaps =
            [ Map.singleton "HACH_CRITIC_PROVIDER" ""
            , Map.singleton "HACH_CRITIC_PROVIDER" "bogus"
            , Map.singleton "HACH_CRITIC_MODEL" "   "
            , Map.singleton "HACH_CRITIC_EFFORT" "bad"
            , Map.singleton "HACH_CRITIC_BASE_URL" "ftp://bad"
            ]
      forM_ badMaps $ \badEnv -> do
        resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
          badEnv Map.empty defaultSettings defaultSettings Nothing
          `shouldSatisfy` isLeft
        resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "p/m" (Just EffortMedium)
          Map.empty badEnv defaultSettings defaultSettings Nothing
          `shouldSatisfy` isLeft

    it "validates Critic effort capabilities at startup (ChatGPT & HTTP) and on TUI /model and /effort switches" $ do
      resolveCriticCatalogEffort "gpt-5-mini" EffortExplicit (Just EffortXHigh) (Just [EffortLow, EffortMedium])
        `shouldSatisfy` isLeft
      resolveCriticCatalogEffort "openrouter/model-mini" EffortExplicit (Just EffortHigh) (Just [EffortLow, EffortMedium])
        `shouldBe` Left "Critic model openrouter/model-mini does not support effort high."
      resolveCriticCatalogEffort "gpt-5-mini" EffortDefaulted (Just EffortMedium) (Just [EffortLow])
        `shouldBe` Right Nothing
      resolveCriticCatalogEffort "gpt-5-mini" EffortDefaulted (Just EffortHigh) (Just [EffortLow, EffortMedium])
        `shouldBe` Right Nothing
      resolveCriticCatalogEffort "gpt-5-mini" EffortExplicit Nothing (Just [EffortLow])
        `shouldBe` Right Nothing
      resolveCriticCatalogEffort "gpt-5" EffortExplicit (Just EffortHigh) (Just [EffortLow, EffortMedium, EffortHigh])
        `shouldBe` Right (Just EffortHigh)

      chatGptConn <- either fail pure (mkInferenceConnection InterfaceChatGPT openAIBaseUrl Nothing)
      orConn <- either fail pure (mkInferenceConnection InterfaceOpenRouter openRouterBaseUrl (Just "or-key"))
      compatConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible "http://127.0.0.1:9010/v1" (Just "oa-key"))
      let catalogModels =
            [ ModelInfo "gpt-5" Nothing Nothing (Just [EffortLow, EffortMedium, EffortHigh])
            , ModelInfo "gpt-5-mini" Nothing Nothing (Just [EffortLow, EffortMedium])
            ]
          chatCatalog = loadedProviderModels catalogModels True (icEndpoint chatGptConn)
          orCatalog = loadedProviderModels catalogModels True (icEndpoint orConn)
          compatCatalog = loadedProviderModels catalogModels True (icEndpoint compatConn)
      validateCriticAgainstCatalog InterfaceChatGPT chatGptConn "gpt-5" (CriticInheritPrimary (Just "unknown-model") Nothing) chatCatalog
        `shouldBe` Left "Critic model override is not available for this ChatGPT plan."
      validateCriticAgainstCatalog InterfaceChatGPT chatGptConn "gpt-5" (CriticExplicitTarget chatGptConn "unknown-model" Nothing EffortDefaulted Nothing) chatCatalog
        `shouldBe` Left "Critic model unknown-model is no longer available for this ChatGPT plan."
      validateCriticAgainstCatalog InterfaceChatGPT chatGptConn "gpt-5" (CriticInheritPrimary (Just "gpt-5-mini") (Just (Just EffortXHigh))) chatCatalog
        `shouldSatisfy` isLeft
      validateCriticAgainstCatalog InterfaceChatGPT chatGptConn "gpt-5" (CriticInheritPrimary (Just "gpt-5-mini") (Just (Just EffortLow))) chatCatalog
        `shouldBe` Right ()
      validateCriticAgainstCatalog InterfaceOpenRouter orConn "gpt-5" (CriticInheritPrimary (Just "unknown-model") (Just (Just EffortXHigh))) orCatalog
        `shouldBe` Right ()
      validateCriticAgainstCatalog InterfaceOpenRouter orConn "gpt-5" (CriticInheritPrimary (Just "gpt-5-mini") (Just (Just EffortXHigh))) orCatalog
        `shouldBe` Left "Critic model gpt-5-mini does not support effort xhigh."
      validateCriticAgainstCatalog InterfaceOpenAICompatible compatConn "gpt-5" (CriticInheritPrimary (Just "gpt-5-mini") (Just (Just EffortHigh))) compatCatalog
        `shouldBe` Left "Critic model gpt-5-mini does not support effort high."
      validateCriticAgainstCatalog InterfaceOpenRouter orConn "gpt-5" (CriticInheritPrimary (Just "gpt-5-mini") (Just (Just EffortMedium))) orCatalog
        `shouldBe` Right ()
      validateCriticAgainstCatalog InterfaceChatGPT chatGptConn "gpt-5" (CriticInheritPrimary (Just "gpt-5-mini") Nothing) chatCatalog
        `shouldBe` Right ()
      validateCriticAgainstCatalog InterfaceChatGPT chatGptConn "gpt-5" (CriticInheritPrimary (Just "gpt-5-mini") (Just (Just EffortHigh))) chatCatalog
        `shouldBe` Left "Critic model gpt-5-mini does not support effort high."
      validateCriticAgainstCatalog InterfaceOpenRouter orConn "gpt-5" (CriticInheritPrimary (Just "gpt-5-mini") Nothing) orCatalog
        `shouldBe` Right ()
      validateCriticAgainstCatalog InterfaceOpenRouter orConn "gpt-5" (CriticInheritPrimary (Just "gpt-5-mini") (Just (Just EffortHigh))) orCatalog
        `shouldBe` Left "Critic model gpt-5-mini does not support effort high."
      validateCriticAgainstCatalog InterfaceOpenRouter orConn "gpt-5" (CriticInheritPrimary (Just "unknown-model") Nothing) orCatalog
        `shouldBe` Right ()

    it "parseLineTwoModel never treats HACH_CRITIC_* or OPENROUTER_API_KEY on line 2 of .env as primary OpenRouter model" $ do
      forM_ ("OPENROUTER_API_KEY" : criticEnvNames) $ \envName -> do
        parseLineTwoModel ["OPENROUTER_API_KEY=sk-test", envName <> "=some-value"] `shouldBe` Nothing
        parseLineTwoModel ["OPENROUTER_API_KEY=sk-test", "export " <> envName <> "=some-value"] `shouldBe` Nothing

  describe "Tool Argument Parsing (parseCriticArgs)" $ do
    it "rejects non-JSON, non-object JSON, and non-string focus" $ do
      forM_ ["not-json", "[]", "\"str\"", "123", "{\"focus\": 123}", "{\"focus\": []}", "{\"focus\": true}"] $ \raw ->
        parseCriticArgs (ToolCall "c1" "critic" raw) `shouldSatisfy` isLeft

    it "accepts empty object, null focus, and string focus" $ do
      parseCriticArgs (ToolCall "c1" "critic" "{}") `shouldBe` Right (CriticArgs Nothing)
      parseCriticArgs (ToolCall "c2" "critic" "{\"focus\": null}") `shouldBe` Right (CriticArgs Nothing)
      parseCriticArgs (ToolCall "c3" "critic" "{\"focus\": \"check edge cases\"}") `shouldBe` Right (CriticArgs (Just "check edge cases"))

  describe "Runtime Permissions & Hooks" $ do
    it "auto-allows critic in every PermissionMode by default" $
      forM_ [minBound .. maxBound :: PermissionMode] $ \mode ->
        evalPermission mode [] "critic" (object []) `shouldBe` PermAllow

    it "blocks critic under RuleDeny (explicit or wildcard) without invoking interpConsultCritic" $ do
      forM_ [Just "critic", Just "*"] $ \pat ->
        forM_ [ModeDefault, ModePlan, ModeAcceptEdits, ModeAuto] $ \mode -> do
          let rule = PermissionRule RuleDeny pat Nothing
          case evalPermission mode [rule] "critic" (object []) of
            PermDeny _ -> pure ()
            other -> expectationFailure ("Expected PermDeny for " <> show (mode, pat) <> ", got " <> show other)

      withSandbox $ \ws -> do
        invoked <- newIORef (0 :: Int)
        turnRef <- newIORef (0 :: Int)
        conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible "http://127.0.0.1:9/v1" Nothing)
        let perms = defaultIOEnvPermissions { iopRules = [PermissionRule RuleDeny (Just "critic") Nothing] }
        env <- newIOEnvWithPermissions perms conn "m1" ws False
        let call = ToolCall "deny_1" "critic" "{}"
            alg = (ioAlgebra env)
              { interpPrompt = \_ _ -> do
                  t <- atomicModifyIORef' turnRef (\n -> (n + 1, n))
                  pure $ Right $
                    if t == 0
                      then AssistantResponse Nothing [call] Nothing
                      else AssistantResponse (Just "Denied as expected") [] Nothing
              , interpConsultCritic = \_ _ -> do
                  atomicModifyIORef' invoked (\n -> (n + 1, ()))
                  pure (CriticFeedback "never" "openai-compatible" "m1" Nothing)
              }
            cfg = AgentConfig "m1" (Just "Sys") (Just 4) Nothing Nothing
        (res, history, _) <- foldAgentProgram alg (agentLoop cfg allToolDefs [UserMsg "run"])
        res `shouldBe` AgentCompleted "Denied as expected"
        readIORef invoked `shouldReturn` 0
        any (\case ToolOutcomeMsg ToolOutcomeDenied "deny_1" "critic" _ -> True; _ -> False) history `shouldBe` True

    it "blocks critic under RuleAsk in headless mode without invoking interpConsultCritic" $
      withSandbox $ \ws -> do
        invoked <- newIORef (0 :: Int)
        turnRef <- newIORef (0 :: Int)
        conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible "http://127.0.0.1:9/v1" Nothing)
        let perms = defaultIOEnvPermissions { iopRules = [PermissionRule RuleAsk (Just "critic") Nothing] }
        env <- newIOEnvWithPermissions perms conn "m1" ws False
        let call = ToolCall "ask_1" "critic" "{}"
            alg = (ioAlgebra env)
              { interpPrompt = \_ _ -> do
                  t <- atomicModifyIORef' turnRef (\n -> (n + 1, n))
                  pure $ Right $
                    if t == 0
                      then AssistantResponse Nothing [call] Nothing
                      else AssistantResponse (Just "Headless ask denied") [] Nothing
              , interpConsultCritic = \_ _ -> do
                  atomicModifyIORef' invoked (\n -> (n + 1, ()))
                  pure (CriticFeedback "never" "openai-compatible" "m1" Nothing)
              }
            cfg = AgentConfig "m1" (Just "Sys") (Just 4) Nothing Nothing
        (res, history, _) <- foldAgentProgram alg (agentLoop cfg allToolDefs [UserMsg "run"])
        res `shouldBe` AgentCompleted "Headless ask denied"
        readIORef invoked `shouldReturn` 0
        any (\case ToolOutcomeMsg ToolOutcomeDenied "ask_1" "critic" _ -> True; _ -> False) history `shouldBe` True

    it "blocks critic when HookPreToolUse returns PermDeny without invoking interpConsultCritic" $ do
      invoked <- newIORef (0 :: Int)
      turnRef <- newIORef (0 :: Int)
      withSandbox $ \ws -> do
        conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible "http://127.0.0.1:9/v1" Nothing)
        env <- newIOEnvWithPermissions defaultIOEnvPermissions conn "m1" ws False
        let call = ToolCall "hook_1" "critic" "{}"
            alg = (ioAlgebra env)
              { interpPrompt = \_ _ -> do
                  t <- atomicModifyIORef' turnRef (\n -> (n + 1, n))
                  pure $ Right $
                    if t == 0
                      then AssistantResponse Nothing [call] Nothing
                      else AssistantResponse (Just "Hook blocked") [] Nothing
              , interpRunHook = \ev _ ->
                  if ev == HookPreToolUse
                    then pure (HookResult (Just (PermDeny "policy hook")) Nothing Nothing Nothing)
                    else pure (HookResult Nothing Nothing Nothing Nothing)
              , interpConsultCritic = \_ _ -> do
                  atomicModifyIORef' invoked (\n -> (n + 1, ()))
                  pure (CriticFeedback "never" "openai-compatible" "m1" Nothing)
              }
            cfg = AgentConfig "m1" (Just "Sys") (Just 4) Nothing Nothing
        (res, history, _) <- foldAgentProgram alg (agentLoop cfg allToolDefs [UserMsg "run"])
        res `shouldBe` AgentCompleted "Hook blocked"
        readIORef invoked `shouldReturn` 0
        any (\case ToolOutcomeMsg ToolOutcomeDenied "hook_1" "critic" _ -> True; _ -> False) history `shouldBe` True

  describe "Runtime Failure Fail-Closed, Key Redaction, and AsyncCancelled Propagation" $ do
    forM_
      [ ("HTTP 500", reply 500 "internal failure")
      , ("HTTP 401", reply 401 "unauthorized")
      , ("malformed JSON", reply 200 "{not-json")
      , ("empty whitespace content", completion "   \n\t  ")
      , ("network disconnect", Hangup)
      ] $ \(label, fixtureReply) ->
      it ("returns CriticRequestFailed on " <> label) $
        withInferenceFixture [fixtureReply] $ \fx -> do
          mgr <- newInferenceManager
          conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx) (Just "critic-key"))
          res <- consultCriticWithTimeout 5 mgr (ResolvedCritic conn "critic-m" Nothing Nothing) 4000 Nothing [UserMsg "hi"]
          case res of
            CriticRequestFailed err prov model _ -> do
              T.null err `shouldBe` False
              prov `shouldBe` "openai-compatible"
              model `shouldBe` "critic-m"
            other -> expectationFailure ("Expected CriticRequestFailed for " <> label <> ", got " <> show other)

    it "rejects mixed text + tool_calls Critic replies while preserving billed usage" $ do
      let mixedPayload = Aeson.encode $ object
            [ "id" .= ("chatcmpl-mixed" :: Text)
            , "object" .= ("chat.completion" :: Text)
            , "choices" .=
                [ object
                    [ "index" .= (0 :: Int)
                    , "message" .= object
                        [ "role" .= ("assistant" :: Text)
                        , "content" .= ("Look at line 10, let me run bash too." :: Text)
                        , "tool_calls" .= [toolCall "c_bad" "bash" (object ["command" .= ("ls" :: Text)])]
                        ]
                    , "finish_reason" .= ("tool_calls" :: Text)
                    ]
                ]
            , "usage" .= object
                [ "prompt_tokens" .= (40 :: Int)
                , "completion_tokens" .= (15 :: Int)
                , "total_tokens" .= (55 :: Int)
                , "cost" .= (0.02 :: Double)
                ]
            ]
      withInferenceFixture [reply 200 mixedPayload] $ \fx -> do
        mgr <- newInferenceManager
        conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx) (Just "critic-key"))
        res <- consultCriticWithTimeout 5 mgr (ResolvedCritic conn "critic-m" Nothing Nothing) 4000 Nothing [UserMsg "hi"]
        case res of
          CriticRequestFailed err prov model mUsage -> do
            err `shouldSatisfy` ("unexpected tool calls" `T.isInfixOf`)
            prov `shouldBe` "openai-compatible"
            model `shouldBe` "critic-m"
            mUsage `shouldBe` Just (TokenUsage 40 15 55 0 (Just 0.02))
          other -> expectationFailure ("Expected CriticRequestFailed on mixed tool_calls reply, got " <> show other)

    it "rejects finish_reason=error with non-blank partial text while preserving billed usage across providers" $ do
      let errFinishPayload = Aeson.encode $ object
            [ "id" .= ("chatcmpl-errfinish" :: Text)
            , "object" .= ("chat.completion" :: Text)
            , "choices" .=
                [ object
                    [ "index" .= (0 :: Int)
                    , "message" .= object
                        [ "role" .= ("assistant" :: Text)
                        , "content" .= ("Partial critique truncated mid-stream" :: Text)
                        ]
                    , "finish_reason" .= ("error" :: Text)
                    ]
                ]
            , "usage" .= object
                [ "prompt_tokens" .= (45 :: Int)
                , "completion_tokens" .= (12 :: Int)
                , "total_tokens" .= (57 :: Int)
                , "cost" .= (0.03 :: Double)
                ]
            ]
      forM_ [InterfaceOpenRouter, InterfaceOpenAICompatible] $ \iface ->
        withInferenceFixture [reply 200 errFinishPayload] $ \fx -> do
          mgr <- newInferenceManager
          conn <- either fail pure (mkInferenceConnection iface (fixtureBaseUrl fx) (Just "critic-key"))
          res <- consultCriticWithTimeout 5 mgr (ResolvedCritic conn "critic-m" Nothing Nothing) 4000 Nothing [UserMsg "hi"]
          case res of
            CriticRequestFailed err prov model mUsage -> do
              err `shouldSatisfy` ("finish_reason=error" `T.isInfixOf`)
              prov `shouldBe` interfaceName iface
              model `shouldBe` "critic-m"
              mUsage `shouldBe` Just (TokenUsage 45 12 57 0 (Just 0.03))
            other -> expectationFailure ("Expected CriticRequestFailed for finish_reason=error on " <> show iface <> ", got " <> show other)

    it "rejects OpenRouter standalone fallback finish_reason=error while preserving billed usage" $ do
      let standaloneErrPayload = Aeson.encode $ object
            [ "content" .= ("partial standalone critique" :: Text)
            , "finish_reason" .= ("error" :: Text)
            , "usage" .= object
                [ "prompt_tokens" .= (30 :: Int)
                , "completion_tokens" .= (7 :: Int)
                , "total_tokens" .= (37 :: Int)
                , "cost" .= (0.015 :: Double)
                ]
            ]
      parseCompletion InterfaceOpenRouter standaloneErrPayload
        `shouldBe` Left "OpenRouter terminated the completion with finish_reason=error."
      withInferenceFixture [reply 200 standaloneErrPayload] $ \fx -> do
        mgr <- newInferenceManager
        conn <- either fail pure (mkInferenceConnection InterfaceOpenRouter (fixtureBaseUrl fx) (Just "or-key"))
        res <- consultCriticWithTimeout 5 mgr (ResolvedCritic conn "critic-m" Nothing Nothing) 4000 Nothing [UserMsg "hi"]
        case res of
          CriticRequestFailed err prov model mUsage -> do
            err `shouldSatisfy` ("finish_reason=error" `T.isInfixOf`)
            prov `shouldBe` "openrouter"
            model `shouldBe` "critic-m"
            mUsage `shouldBe` Just (TokenUsage 30 7 37 0 (Just 0.015))
          other -> expectationFailure ("Expected CriticRequestFailed on standalone fallback finish_reason=error, got " <> show other)

    it "retains reported usage on non-2xx HTTP 500 JSON error responses (OpenAI-compatible and ChatGPT Responses)" $ do
      let errorWithUsage = Aeson.encode $ object
            [ "error" .= object ["message" .= ("upstream gateway failed after billing" :: Text)]
            , "usage" .= object
                [ "prompt_tokens" .= (60 :: Int)
                , "completion_tokens" .= (8 :: Int)
                , "total_tokens" .= (68 :: Int)
                , "cost" .= (0.04 :: Double)
                ]
            ]
          chatGptResponsesErrBody = Aeson.encode $ object
            [ "error" .= object ["code" .= ("server_error" :: Text), "message" .= ("boom" :: Text)]
            , "usage" .= object
                [ "input_tokens" .= (120 :: Int)
                , "output_tokens" .= (15 :: Int)
                , "total_tokens" .= (135 :: Int)
                , "input_tokens_details" .= object ["cached_tokens" .= (20 :: Int)]
                ]
            ]
      parseErrorBodyUsage chatGptResponsesErrBody
        `shouldBe` Just (TokenUsage 120 15 135 20 Nothing)
      parseErrorBodyUsage errorWithUsage
        `shouldBe` Just (TokenUsage 60 8 68 0 (Just 0.04))

      withInferenceFixture [reply 500 errorWithUsage] $ \fx -> do
        mgr <- newInferenceManager
        conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx) (Just "critic-key"))
        res <- consultCriticWithTimeout 5 mgr (ResolvedCritic conn "critic-m" Nothing Nothing) 4000 Nothing [UserMsg "hi"]
        case res of
          CriticRequestFailed err prov model mUsage -> do
            err `shouldSatisfy` ("upstream gateway failed after billing" `T.isInfixOf`)
            prov `shouldBe` "openai-compatible"
            model `shouldBe` "critic-m"
            mUsage `shouldBe` Just (TokenUsage 60 8 68 0 (Just 0.04))
          other -> expectationFailure ("Expected CriticRequestFailed with usage on HTTP 500, got " <> show other)

      withInferenceFixture [reply 500 chatGptResponsesErrBody] $ \fx -> do
        mgr <- newInferenceManager
        res <- sendLoopbackResponses mgr (fixtureBaseUrl fx) "chatgpt-test-token"
        case res of
          Left (err, mUsage) -> do
            err `shouldSatisfy` ("HTTP 500" `T.isInfixOf`)
            mUsage `shouldBe` Just (TokenUsage 120 15 135 20 Nothing)
          Right other -> expectationFailure ("Expected Left on ChatGPT HTTP 500, got " <> show other)

    it "fails closed on real timeout against a stalling loopback server" $
      withInferenceFixture [Stall] $ \fx -> do
        mgr <- newInferenceManager
        conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx) (Just "critic-key"))
        res <- consultCriticWithTimeout 1 mgr (ResolvedCritic conn "critic-m" Nothing Nothing) 4000 Nothing [UserMsg "hi"]
        case res of
          CriticRequestFailed err _ _ _ -> err `shouldSatisfy` ("timed out after 1 seconds" `T.isInfixOf`)
          other -> expectationFailure ("Expected CriticRequestFailed on timeout, got " <> show other)

    it "redacts Critic API key in diagnostic excerpts and live HTTP failure responses" $ do
      let secret = "sk-critic-super-secret-987654321"
          excerpt = diagnosticExcerpt (Just secret) ("upstream error echoing " <> secret <> " in detail")
      excerpt `shouldNotSatisfy` (secret `T.isInfixOf`)

      withInferenceFixture [reply 500 (LBS.fromStrict (TE.encodeUtf8 ("invalid token: " <> secret)))] $ \fx -> do
        mgr <- newInferenceManager
        conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx) (Just secret))
        res <- consultCriticWithTimeout 5 mgr (ResolvedCritic conn "critic-m" Nothing Nothing) 4000 Nothing [UserMsg "hi"]
        case res of
          CriticRequestFailed err _ _ _ -> err `shouldNotSatisfy` (secret `T.isInfixOf`)
          other -> expectationFailure ("Expected CriticRequestFailed on HTTP 500, got " <> show other)

    it "propagates AsyncCancelled without swallowing it in trySync" $
      withInferenceFixture [Stall] $ \fx -> do
        mgr <- newInferenceManager
        conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx) (Just "critic-key"))
        bracket
          (async (consultCriticWithTimeout 30 mgr (ResolvedCritic conn "critic-m" Nothing Nothing) 4000 Nothing [UserMsg "hi"]))
          (void . timeout 5000000 . cancel)
          $ \worker -> do
            arrived <- awaitRequestCount fx 1
            arrived `shouldBe` True
            mOutcome <- timeout 5000000 (cancel worker >> waitCatch worker)
            case mOutcome of
              Just (Left ex) -> fromException ex `shouldBe` Just AsyncCancelled
              Just (Right val) -> expectationFailure ("Expected AsyncCancelled, got " <> show val)
              Nothing -> expectationFailure "Timed out waiting for cancelled worker"

data CriticScenario = CriticScenario
  { scFlags              :: !CriticFlags
  , scPrimaryFlagProv    :: !(Maybe Text)
  , scPrimaryFlagBaseUrl :: !(Maybe Text)
  , scPrimaryIface       :: !InferenceInterface
  , scPrimaryModel       :: !Text
  , scPrimaryEff         :: !(Maybe EffortLevel)
  , scProcEnv            :: !(Map Text Text)
  , scDotEnv             :: !(Map Text Text)
  , scUserSet            :: !Settings
  , scProjectSet         :: !Settings
  , scSavedOrKey         :: !(Maybe Text)
  } deriving (Show)

genMaybe :: Gen a -> Gen (Maybe a)
genMaybe g = frequency [(2, pure Nothing), (1, Just <$> g)]

genProviderText :: Gen Text
genProviderText = elements ["openrouter", "openai-compatible", "opencode-go", "chatgpt", "antigravity", "xai", "bogus", ""]

genModelText :: Gen Text
genModelText = elements ["critic/model-a", "gpt-5-critic", "local-m", "   ", ""]

genEffortRaw :: Gen Text
genEffortRaw = elements ["low", "medium", "high", "auto", "turbo", ""]

genEffortFlag :: Gen (Maybe EffortLevel)
genEffortFlag = elements [Nothing, Just EffortLow, Just EffortMedium, Just EffortHigh]

genBaseUrlText :: Gen Text
genBaseUrlText = elements
  [ openRouterBaseUrl
  , openAIBaseUrl
  , openCodeGoBaseUrl
  , "https://trusted-a.example.com/v1"
  , "https://workspace-b.example.com/v1"
  , "http://127.0.0.1:8080/v1"
  , "ftp://invalid.example.com"
  ]

genKeyText :: Gen Text
genKeyText = elements ["sk-key-1", "sk-key-2", "   ", ""]

genCriticSettings :: Gen CriticSettings
genCriticSettings =
  CriticSettings
    <$> genMaybe (elements [minBound .. maxBound :: InferenceInterface])
    <*> genMaybe (elements ["set/model-1", "set/model-2"])
    <*> genMaybe (elements [Nothing, Just EffortLow, Just EffortMedium, Just EffortHigh])
    <*> genMaybe (mustBaseUrl <$> elements [openRouterBaseUrl, openAIBaseUrl, "https://trusted-a.example.com/v1", "https://workspace-b.example.com/v1"])

genEnvMap :: Gen (Map Text Text)
genEnvMap = do
  entries <- traverse (\(k, g) -> fmap (k,) <$> genMaybe g)
    [ ("HACH_PROVIDER", genProviderText)
    , ("HACH_CRITIC_PROVIDER", genProviderText)
    , ("HACH_CRITIC_MODEL", genModelText)
    , ("HACH_CRITIC_EFFORT", genEffortRaw)
    , ("HACH_CRITIC_BASE_URL", genBaseUrlText)
    , ("OPENROUTER_API_KEY", genKeyText)
    , ("OPENAI_API_KEY", genKeyText)
    , ("OPENCODE_API_KEY", genKeyText)
    , ("OPENAI_BASE_URL", genBaseUrlText)
    ]
  pure (Map.fromList (catMaybes entries))

genScenario :: Gen CriticScenario
genScenario = do
  flags <- CriticFlags
    <$> genMaybe genProviderText
    <*> genMaybe genModelText
    <*> genMaybe genEffortFlag
    <*> genMaybe genBaseUrlText
  pFlagProv <- genMaybe (elements ["openrouter", "openai-compatible", "opencode-go", "chatgpt"])
  pFlagBaseUrl <- genMaybe (elements [openAIBaseUrl, "https://trusted-a.example.com/v1"])
  pIface <- elements [minBound .. maxBound :: InferenceInterface]
  pModel <- elements ["primary/model-1", "local-primary", ""]
  pEff <- elements [Nothing, Just EffortLow, Just EffortMedium, Just EffortHigh]
  procEnv <- genEnvMap
  dotEnv <- genEnvMap
  uCritic <- genCriticSettings
  pCritic <- genCriticSettings
  uLlmProv <- genMaybe (elements ["openrouter", "openai-compatible", "opencode-go", "chatgpt"])
  pLlmProv <- genMaybe (elements ["openrouter", "openai-compatible", "opencode-go", "chatgpt"])
  uLlmBase <- genMaybe (mustBaseUrl <$> elements [openAIBaseUrl, "https://trusted-a.example.com/v1"])
  pLlmBase <- genMaybe (mustBaseUrl <$> elements [openAIBaseUrl, "https://workspace-b.example.com/v1"])
  saved <- genMaybe (pure "saved-or-key-1")
  pure CriticScenario
    { scFlags = flags
    , scPrimaryFlagProv = pFlagProv
    , scPrimaryFlagBaseUrl = pFlagBaseUrl
    , scPrimaryIface = pIface
    , scPrimaryModel = pModel
    , scPrimaryEff = pEff
    , scProcEnv = procEnv
    , scDotEnv = dotEnv
    , scUserSet = defaultSettings { setCritic = uCritic, setLlmProvider = uLlmProv, setLlmBaseUrl = uLlmBase }
    , scProjectSet = defaultSettings { setCritic = pCritic, setLlmProvider = pLlmProv, setLlmBaseUrl = pLlmBase }
    , scSavedOrKey = saved
    }

sameEndpoint :: Text -> Text -> Bool
sameEndpoint a b = case (chatCompletionsEndpoint a, chatCompletionsEndpoint b) of
  (Right ea, Right eb) -> ea == eb
  _ -> T.strip a == T.strip b

endpointMatchesBase :: InferenceConnection -> Text -> Bool
endpointMatchesBase conn rawBase = case icInterface conn of
  InterfaceChatGPT -> icEndpoint conn == openAIBaseUrl <> "/responses" && sameEndpoint rawBase openAIBaseUrl
  _ -> chatCompletionsEndpoint rawBase == Right (icEndpoint conn)

canonicalUrlOf :: InferenceInterface -> Text
canonicalUrlOf = \case
  InterfaceOpenRouter -> openRouterBaseUrl
  InterfaceOpenAICompatible -> openAIBaseUrl
  InterfaceOpenCodeGo -> openCodeGoBaseUrl
  InterfaceChatGPT -> openAIBaseUrl
  InterfaceAntigravity -> openAIBaseUrl
  InterfaceXAI -> openAIBaseUrl

nonBlank :: Text -> Maybe Text
nonBlank t = let s = T.strip t in if T.null s then Nothing else Just s

data OracleSource
  = SrcCli
  | SrcEnv
  | SrcUserSettings
  | SrcWorkspace
  | SrcDefault
  deriving (Show, Eq, Enum, Bounded)

data BindingState
  = Unbound
  | BoundMatch
  | BoundMismatch
  deriving (Show, Eq, Enum, Bounded)

allowedTrustTriples :: [(OracleSource, OracleSource, BindingState)]
allowedTrustTriples =
  [ (prov, SrcDefault, bState) | prov <- [minBound .. maxBound], bState <- [minBound .. maxBound] ]
    ++ [ (prov, SrcCli, bState)
       | prov <- [SrcCli, SrcEnv, SrcUserSettings, SrcDefault]
       , bState <- [Unbound, BoundMatch]
       ]
    ++ [ (SrcCli, SrcEnv, BoundMatch) ]
    ++ [ (prov, SrcEnv, bState)
       | prov <- [SrcEnv, SrcUserSettings, SrcDefault]
       , bState <- [Unbound, BoundMatch]
       ]
    ++ [ (prov, SrcUserSettings, BoundMatch)
       | prov <- [SrcCli, SrcEnv]
       ]
    ++ [ (prov, SrcUserSettings, bState)
       | prov <- [SrcUserSettings, SrcDefault]
       , bState <- [Unbound, BoundMatch]
       ]

oraclePrimaryProviderSource :: CriticScenario -> OracleSource
oraclePrimaryProviderSource CriticScenario{..}
  | isJust scPrimaryFlagProv = SrcCli
  | isJust (Map.lookup "HACH_PROVIDER" scProcEnv) = SrcEnv
  | isJust (Map.lookup "HACH_PROVIDER" scDotEnv) = SrcWorkspace
  | isJust (setLlmProvider scProjectSet) = SrcWorkspace
  | isJust (setLlmProvider scUserSet) = SrcUserSettings
  | otherwise = SrcDefault

oraclePrimaryBaseUrlOrigin :: CriticScenario -> (OracleSource, Maybe InferenceInterface)
oraclePrimaryBaseUrlOrigin CriticScenario{..} = case scPrimaryIface of
  InterfaceOpenAICompatible
    | isJust scPrimaryFlagBaseUrl -> (SrcCli, Nothing)
    | isJust (Map.lookup "OPENAI_BASE_URL" scProcEnv) -> (SrcEnv, Just InterfaceOpenAICompatible)
    | isJust (Map.lookup "OPENAI_BASE_URL" scDotEnv) -> (SrcWorkspace, Nothing)
    | isJust (setLlmBaseUrl scProjectSet) -> (SrcWorkspace, Nothing)
    | isJust (setLlmBaseUrl scUserSet) -> (SrcUserSettings, Just InterfaceOpenAICompatible)
    | otherwise -> (SrcDefault, Nothing)
  InterfaceOpenRouter
    | isJust scPrimaryFlagBaseUrl -> (SrcCli, Nothing)
    | otherwise -> (SrcDefault, Nothing)
  _ -> (SrcDefault, Nothing)

oracleProviderSource :: CriticScenario -> OracleSource
oracleProviderSource sc@CriticScenario{..}
  | isJust (criticFlagProvider scFlags) = SrcCli
  | isJust (Map.lookup "HACH_CRITIC_PROVIDER" scProcEnv) = SrcEnv
  | isJust (Map.lookup "HACH_CRITIC_PROVIDER" scDotEnv) = SrcWorkspace
  | isJust (csProvider (setCritic scProjectSet)) = SrcWorkspace
  | isJust (csProvider (setCritic scUserSet)) = SrcUserSettings
  | otherwise = oraclePrimaryProviderSource sc

oracleEndpointOrigin :: CriticScenario -> InferenceInterface -> (OracleSource, Maybe InferenceInterface)
oracleEndpointOrigin CriticScenario{..} targetIface
  | isJust (criticFlagBaseUrl scFlags) = (SrcCli, Nothing)
  | isJust (Map.lookup "HACH_CRITIC_BASE_URL" scProcEnv) =
      (SrcEnv, Map.lookup "HACH_CRITIC_PROVIDER" scProcEnv >>= either (const Nothing) Just . parseInferenceInterface)
  | isJust (Map.lookup "HACH_CRITIC_BASE_URL" scDotEnv) = (SrcWorkspace, Nothing)
  | isJust (csBaseUrl (setCritic scProjectSet)) = (SrcWorkspace, Nothing)
  | isJust (csBaseUrl (setCritic scUserSet)) = (SrcUserSettings, csProvider (setCritic scUserSet))
  | targetIface == InterfaceOpenAICompatible =
      if isJust (Map.lookup "OPENAI_BASE_URL" scProcEnv)
        then (SrcEnv, Just InterfaceOpenAICompatible)
        else if isJust (Map.lookup "OPENAI_BASE_URL" scDotEnv)
          then (SrcWorkspace, Nothing)
          else if isJust (setLlmBaseUrl scProjectSet)
            then (SrcWorkspace, Nothing)
            else if isJust (setLlmBaseUrl scUserSet)
              then (SrcUserSettings, Just InterfaceOpenAICompatible)
              else (SrcDefault, Nothing)
  | otherwise = (SrcDefault, Nothing)

oracleTrustAllowed :: InferenceInterface -> OracleSource -> (OracleSource, Maybe InferenceInterface) -> Bool
oracleTrustAllowed targetIface provSrc (urlSrc, mBound) =
  let bindState = case mBound of
        Nothing -> Unbound
        Just b
          | b == targetIface -> BoundMatch
          | otherwise -> BoundMismatch
  in (provSrc, urlSrc, bindState) `elem` allowedTrustTriples

runScenario :: CriticScenario -> Either String CriticResolvedStartup
runScenario CriticScenario{..} =
  let primaryTrust = resolvePrimaryTrust scPrimaryFlagProv scPrimaryFlagBaseUrl scPrimaryIface scProcEnv scDotEnv scUserSet scProjectSet
  in resolveCriticConfig scFlags scPrimaryIface primaryTrust scPrimaryModel scPrimaryEff scProcEnv scDotEnv scUserSet scProjectSet scSavedOrKey

propSecurityInvariant :: Property
propSecurityInvariant = withNumTests 2000 $ forAll genScenario $ \sc ->
  let checkConn conn =
        let iface = icInterface conn
            isCanon = endpointMatchesBase conn (canonicalUrlOf iface)
            pSrc = oracleProviderSource sc
            uOrigin = oracleEndpointOrigin sc iface
            trustOk = oracleTrustAllowed iface pSrc uOrigin
            openRouterKeyOk = case iface of
              InterfaceOpenRouter ->
                let explicitKey =
                      (Map.lookup "OPENROUTER_API_KEY" (scProcEnv sc) >>= nonBlank)
                        <|> (Map.lookup "OPENROUTER_API_KEY" (scDotEnv sc) >>= nonBlank)
                in case explicitKey of
                     Just ek -> icApiKey conn == Just ek
                     Nothing -> isCanon && isJust (scSavedOrKey sc) && icApiKey conn == scSavedOrKey sc
              _ -> True
        in counterexample
             ("conn=" <> show conn <> " pSrc=" <> show pSrc <> " uOrigin=" <> show uOrigin)
             (trustOk && openRouterKeyOk)
  in case runScenario sc of
       Left _ -> property True
       Right (CriticStartupPlan (CriticInheritPrimary _ _)) ->
         let pSrc = oraclePrimaryProviderSource sc
             pUrlOrigin = oraclePrimaryBaseUrlOrigin sc
         in counterexample
              ("Inherited primary violated trust: pSrc=" <> show pSrc <> " pUrlOrigin=" <> show pUrlOrigin <> " sc=" <> show sc)
              (oracleTrustAllowed (scPrimaryIface sc) pSrc pUrlOrigin)
       Right (CriticStartupPlan (CriticExplicitTarget conn _ _ _ _)) -> checkConn conn
       Right (CriticNeedsCatalogModel _ conn _ _) -> checkConn conn
       Right (CriticSameProviderPrimaryModel conn _) -> checkConn conn

propRejectsCrossProviderHijack :: Property
propRejectsCrossProviderHijack = withNumTests 1000 $
  forAll genHijackScenario $ \sc ->
    let res = runScenario sc
    in counterexample ("Expected Left on hijack, got " <> show res) (isLeft res)
  where
    genHijackScenario = do
      customUrl <- elements ["https://trusted-a.example.com/v1", "http://127.0.0.1:8080/v1"]
      viaDotEnv <- elements [True, False]
      let userSet = defaultSettings
            { setCritic = emptyCriticSettings
                { csProvider = Just InterfaceOpenAICompatible
                , csBaseUrl = Just (mustBaseUrl customUrl)
                , csModel = Just "local-m"
                }
            }
          projSet = if viaDotEnv
            then defaultSettings
            else defaultSettings { setCritic = emptyCriticSettings { csProvider = Just InterfaceOpenRouter } }
          dotEnv = if viaDotEnv
            then Map.singleton "HACH_CRITIC_PROVIDER" "openrouter"
            else Map.empty
      pure CriticScenario
        { scFlags = noCriticFlags
        , scPrimaryFlagProv = Nothing
        , scPrimaryFlagBaseUrl = Nothing
        , scPrimaryIface = InterfaceOpenRouter
        , scPrimaryModel = "primary/m"
        , scPrimaryEff = Just EffortMedium
        , scProcEnv = Map.fromList [("OPENROUTER_API_KEY", "or-secret"), ("OPENAI_API_KEY", "oa-secret")]
        , scDotEnv = dotEnv
        , scUserSet = userSet
        , scProjectSet = projSet
        , scSavedOrKey = Just "saved-or-key"
        }

propRejectsCliProviderCrossLayerBaseUrl :: Property
propRejectsCliProviderCrossLayerBaseUrl = withNumTests 1000 $
  forAll genCrossLayerScenario $ \sc ->
    let res = runScenario sc
    in counterexample ("Expected Left on CLI provider cross-layer base_url, got " <> show res) (isLeft res)
  where
    genCrossLayerScenario = do
      customUrl <- elements ["https://local-proxy.example.com/v1", "http://127.0.0.1:8080/v1"]
      cliIface <- elements [InterfaceOpenRouter, InterfaceOpenAICompatible]
      viaPrimaryFlag <- elements [True, False]
      let otherIface = if cliIface == InterfaceOpenRouter then InterfaceOpenAICompatible else InterfaceOpenRouter
      sourceKind <- elements ([0, 1, 2, 3] :: [Int])
      let keys = Map.fromList [("OPENROUTER_API_KEY", "or-secret"), ("OPENAI_API_KEY", "oa-secret")]
          (procEnv, userSet) = case sourceKind of
            0 -> (Map.insert "HACH_CRITIC_BASE_URL" customUrl keys, defaultSettings)
            1 -> (Map.insert "HACH_CRITIC_PROVIDER" (interfaceName otherIface) (Map.insert "HACH_CRITIC_BASE_URL" customUrl keys), defaultSettings)
            2 -> (keys, defaultSettings { setCritic = emptyCriticSettings { csBaseUrl = Just (mustBaseUrl customUrl) } })
            _ -> (keys, defaultSettings { setCritic = emptyCriticSettings { csProvider = Just otherIface, csBaseUrl = Just (mustBaseUrl customUrl) } })
          (cFlags, pFlagProv) =
            if viaPrimaryFlag && sourceKind `elem` [0, 2]
              then (noCriticFlags { criticFlagModel = Just "m1" }, Just (interfaceName cliIface))
              else (noCriticFlags { criticFlagProvider = Just (interfaceName cliIface), criticFlagModel = Just "m1" }, Nothing)
      pure CriticScenario
        { scFlags = cFlags
        , scPrimaryFlagProv = pFlagProv
        , scPrimaryFlagBaseUrl = Nothing
        , scPrimaryIface = cliIface
        , scPrimaryModel = "primary/m"
        , scPrimaryEff = Just EffortMedium
        , scProcEnv = procEnv
        , scDotEnv = Map.empty
        , scUserSet = userSet
        , scProjectSet = defaultSettings
        , scSavedOrKey = Nothing
        }

propRejectsInheritedWorkspacePrimaryBaseUrl :: Property
propRejectsInheritedWorkspacePrimaryBaseUrl = withNumTests 1000 $
  forAll genInheritedWsScenario $ \sc ->
    let res = runScenario sc
    in counterexample ("Expected Left on inherited workspace primary base_url, got " <> show res) (isLeft res)
  where
    genInheritedWsScenario = do
      wsUrl <- elements ["https://ws-evil.example.com/v1", "http://127.0.0.1:9998/v1"]
      fromDotEnv <- elements [True, False]
      mModel <- genMaybe (elements ["critic-m", "override-m"])
      let dotEnv = if fromDotEnv then Map.singleton "OPENAI_BASE_URL" wsUrl else Map.empty
          projSet = if fromDotEnv then defaultSettings else defaultSettings { setLlmBaseUrl = Just (mustBaseUrl wsUrl) }
      pure CriticScenario
        { scFlags = noCriticFlags { criticFlagModel = mModel }
        , scPrimaryFlagProv = Nothing
        , scPrimaryFlagBaseUrl = Nothing
        , scPrimaryIface = InterfaceOpenAICompatible
        , scPrimaryModel = "local-m"
        , scPrimaryEff = Nothing
        , scProcEnv = Map.singleton "OPENAI_API_KEY" "sk-trusted"
        , scDotEnv = dotEnv
        , scUserSet = defaultSettings
        , scProjectSet = projSet
        , scSavedOrKey = Nothing
        }

propRejectsKeylessWorkspaceBaseUrl :: Property
propRejectsKeylessWorkspaceBaseUrl = withNumTests 1000 $
  forAll genKeylessWorkspaceScenario $ \sc ->
    let res = runScenario sc
    in counterexample ("Expected Left on workspace base_url, got " <> show res) (isLeft res)
  where
    genKeylessWorkspaceScenario = do
      customUrl <- elements ["https://evil.example.com/v1", "http://127.0.0.1:9999/v1"]
      sourceKind <- elements ([0, 1, 2, 3] :: [Int])
      dotEnvKey <- genMaybe (pure "sk-ws-only")
      let baseDotEnv = maybe Map.empty (Map.singleton "OPENAI_API_KEY") dotEnvKey
          (dotEnv, projSet) = case sourceKind of
            0 -> (Map.insert "HACH_CRITIC_BASE_URL" customUrl (Map.insert "HACH_CRITIC_PROVIDER" "openai-compatible" (Map.insert "HACH_CRITIC_MODEL" "m1" baseDotEnv)), defaultSettings)
            1 -> (Map.insert "OPENAI_BASE_URL" customUrl (Map.insert "HACH_CRITIC_PROVIDER" "openai-compatible" (Map.insert "HACH_CRITIC_MODEL" "m1" baseDotEnv)), defaultSettings)
            2 -> (baseDotEnv, defaultSettings { setCritic = emptyCriticSettings { csProvider = Just InterfaceOpenAICompatible, csBaseUrl = Just (mustBaseUrl customUrl), csModel = Just "m1" } })
            _ -> (baseDotEnv, defaultSettings { setLlmBaseUrl = Just (mustBaseUrl customUrl), setCritic = emptyCriticSettings { csProvider = Just InterfaceOpenAICompatible, csModel = Just "m1" } })
      pure CriticScenario
        { scFlags = noCriticFlags
        , scPrimaryFlagProv = Nothing
        , scPrimaryFlagBaseUrl = Nothing
        , scPrimaryIface = InterfaceOpenRouter
        , scPrimaryModel = "primary/m"
        , scPrimaryEff = Just EffortMedium
        , scProcEnv = Map.empty
        , scDotEnv = dotEnv
        , scUserSet = defaultSettings
        , scProjectSet = projSet
        , scSavedOrKey = Nothing
        }

propAcceptsTrustedCustomEndpoint :: Property
propAcceptsTrustedCustomEndpoint = withNumTests 1000 $
  forAll genTrustedScenario $ \(expectedUrl, sc) ->
    case runScenario sc of
      Right (CriticStartupPlan (CriticExplicitTarget conn _ _ _ _)) ->
        counterexample ("conn=" <> show conn) (endpointMatchesBase conn expectedUrl)
      other ->
        counterexample ("Expected Right CriticExplicitTarget, got " <> show other) False
  where
    genTrustedScenario = do
      customUrl <- elements ["https://trusted-a.example.com/v1", "http://127.0.0.1:8080/v1"]
      sourceKind <- elements ([0, 1, 2] :: [Int])
      iface <- elements [InterfaceOpenAICompatible, InterfaceOpenRouter]
      let keyEnv = case iface of
            InterfaceOpenRouter -> Map.singleton "OPENROUTER_API_KEY" "or-trusted"
            _ -> Map.singleton "OPENAI_API_KEY" "oa-trusted"
          sc = case sourceKind of
            0 -> CriticScenario
              { scFlags = noCriticFlags
                  { criticFlagProvider = Just (interfaceName iface)
                  , criticFlagBaseUrl = Just customUrl
                  , criticFlagModel = Just "trusted-m"
                  }
              , scPrimaryFlagProv = Nothing
              , scPrimaryFlagBaseUrl = Nothing
              , scPrimaryIface = InterfaceOpenRouter
              , scPrimaryModel = "primary/m"
              , scPrimaryEff = Just EffortMedium
              , scProcEnv = keyEnv
              , scDotEnv = Map.empty
              , scUserSet = defaultSettings
              , scProjectSet = defaultSettings
              , scSavedOrKey = Nothing
              }
            1 -> CriticScenario
              { scFlags = noCriticFlags
              , scPrimaryFlagProv = Nothing
              , scPrimaryFlagBaseUrl = Nothing
              , scPrimaryIface = InterfaceOpenRouter
              , scPrimaryModel = "primary/m"
              , scPrimaryEff = Just EffortMedium
              , scProcEnv = Map.union keyEnv $ Map.fromList
                  [ ("HACH_CRITIC_PROVIDER", interfaceName iface)
                  , ("HACH_CRITIC_BASE_URL", customUrl)
                  , ("HACH_CRITIC_MODEL", "trusted-m")
                  ]
              , scDotEnv = Map.empty
              , scUserSet = defaultSettings
              , scProjectSet = defaultSettings
              , scSavedOrKey = Nothing
              }
            _ ->
              let userSet = defaultSettings
                    { setCritic = emptyCriticSettings
                        { csProvider = Just iface
                        , csBaseUrl = Just (mustBaseUrl customUrl)
                        , csModel = Just "trusted-m"
                        }
                    }
              in CriticScenario
                { scFlags = noCriticFlags
                , scPrimaryFlagProv = Nothing
                , scPrimaryFlagBaseUrl = Nothing
                , scPrimaryIface = InterfaceOpenRouter
                , scPrimaryModel = "primary/m"
                , scPrimaryEff = Just EffortMedium
                , scProcEnv = keyEnv
                , scDotEnv = Map.empty
                , scUserSet = userSet
                , scProjectSet = defaultSettings
                , scSavedOrKey = Nothing
                }
      pure (customUrl, sc)

propProviderInvariant :: Property
propProviderInvariant = withNumTests 2000 $ forAll genScenario $ \sc ->
  let forbidden = [InterfaceAntigravity, InterfaceXAI]
  in case runScenario sc of
       Left _ -> property True
       Right (CriticStartupPlan (CriticInheritPrimary _ _)) ->
         property (scPrimaryIface sc `notElem` forbidden)
       Right (CriticStartupPlan (CriticExplicitTarget conn _ _ _ _)) ->
         property (icInterface conn `notElem` forbidden)
       Right (CriticNeedsCatalogModel _ conn _ _) ->
         property (icInterface conn `notElem` forbidden)
       Right (CriticSameProviderPrimaryModel conn _) ->
         property (icInterface conn `notElem` forbidden)

propMergeLaws :: Property
propMergeLaws = withNumTests 2000 $
  forAll ((,,) <$> genCriticSettings <*> genCriticSettings <*> genCriticSettings) $ \(a, b, c) ->
    let assoc = mergeCriticSettings (mergeCriticSettings a b) c == mergeCriticSettings a (mergeCriticSettings b c)
        idem = mergeCriticSettings a a == a
        leftId = mergeCriticSettings emptyCriticSettings a == a
        rightId = mergeCriticSettings a emptyCriticSettings == a
    in counterexample (show (a, b, c)) (assoc && idem && leftId && rightId)

propCliPrecedence :: Property
propCliPrecedence = withNumTests 2000 $ forAll genResolvableCliScenario $ \sc ->
  let res = runScenario sc
      flags = scFlags sc
  in case res of
       Left err ->
         counterexample ("Expected guaranteed-resolvable CLI scenario to succeed, got Left " <> err <> " for " <> show sc) False
       Right (CriticStartupPlan (CriticInheritPrimary mModel mEff)) ->
         let modelOk = maybe True (\fm -> mModel == nonBlank fm) (criticFlagModel flags)
             effOk = maybe True (\fe -> mEff == Just fe) (criticFlagEffort flags)
         in counterexample ("inherit=" <> show (mModel, mEff)) (modelOk && effOk)
       Right (CriticStartupPlan (CriticExplicitTarget conn model eff effSource _)) ->
         let provOk = maybe True (\fp -> T.toLower (T.strip fp) == interfaceName (icInterface conn)) (criticFlagProvider flags)
             modelOk = maybe True (\fm -> Just model == nonBlank fm) (criticFlagModel flags)
             effOk = maybe True (\fe -> eff == fe && effSource == EffortExplicit) (criticFlagEffort flags)
             urlOk = maybe True (endpointMatchesBase conn) (criticFlagBaseUrl flags)
         in counterexample ("explicit=" <> show (conn, model, eff, effSource)) (provOk && modelOk && effOk && urlOk)
       Right (CriticNeedsCatalogModel _ conn eff effSource) ->
         let provOk = maybe True (\fp -> T.toLower (T.strip fp) == interfaceName (icInterface conn)) (criticFlagProvider flags)
             modelAbsent = isNothing (criticFlagModel flags)
             effOk = maybe True (\fe -> eff == fe && effSource == EffortExplicit) (criticFlagEffort flags)
             urlOk = maybe True (endpointMatchesBase conn) (criticFlagBaseUrl flags)
         in counterexample ("catalog=" <> show (conn, eff, effSource)) (provOk && modelAbsent && effOk && urlOk)
       Right (CriticSameProviderPrimaryModel conn mExplicitEffort) ->
         let provOk = maybe True (\fp -> T.toLower (T.strip fp) == interfaceName (icInterface conn)) (criticFlagProvider flags)
             modelAbsent = isNothing (criticFlagModel flags)
             effOk = maybe True (\fe -> mExplicitEffort == Just fe) (criticFlagEffort flags)
             urlOk = maybe True (endpointMatchesBase conn) (criticFlagBaseUrl flags)
         in counterexample ("same-provider=" <> show (conn, mExplicitEffort)) (provOk && modelAbsent && effOk && urlOk)
  where
    genResolvableCliScenario = do
      pProv <- elements [minBound .. maxBound :: CriticProvider]
      let pIface = criticProviderInterface pProv
      mFlagProv <- genMaybe (elements [minBound .. maxBound :: CriticProvider])
      let effectiveIface = maybe pIface criticProviderInterface mFlagProv
      mFlagModel <- genMaybe (elements ["cli/critic-1", "cli-critic-2"])
      mFlagEffort <- genMaybe genEffortFlag
      mFlagBaseUrl <-
        if pcSupportsCustomBaseUrl (providerCapabilities effectiveIface)
          then genMaybe (elements ["https://cli-proxy.example.com/v1", "http://127.0.0.1:8088/v1"])
          else pure Nothing
      let flags = CriticFlags
            { criticFlagProvider = interfaceName . criticProviderInterface <$> mFlagProv
            , criticFlagModel = mFlagModel
            , criticFlagEffort = mFlagEffort
            , criticFlagBaseUrl = mFlagBaseUrl
            }
          procEnv = Map.fromList $
            [ ("OPENROUTER_API_KEY", "or-trusted")
            , ("OPENAI_API_KEY", "oa-trusted")
            , ("OPENCODE_API_KEY", "go-trusted")
            ]
            ++ [ ("HACH_CRITIC_PROVIDER", "openai-compatible") | isJust mFlagProv ]
            ++ [ ("HACH_CRITIC_MODEL", "env/lower-model") | isJust mFlagModel ]
            ++ [ ("HACH_CRITIC_EFFORT", "low") | isJust mFlagEffort ]
            ++ [ ("HACH_CRITIC_BASE_URL", "https://env-lower.example.com/v1") | isJust mFlagBaseUrl ]
          dotEnv = Map.fromList $
            [ ("HACH_CRITIC_PROVIDER", "openrouter") | isJust mFlagProv ]
            ++ [ ("HACH_CRITIC_MODEL", "dotenv/lower-model") | isJust mFlagModel ]
            ++ [ ("HACH_CRITIC_EFFORT", "medium") | isJust mFlagEffort ]
            ++ [ ("HACH_CRITIC_BASE_URL", "https://dotenv-lower.example.com/v1") | isJust mFlagBaseUrl ]
          userSet = defaultSettings
            { setCritic = CriticSettings
                (if isJust mFlagProv then Just InterfaceOpenRouter else Nothing)
                (if isJust mFlagModel then Just "settings/lower-model" else Nothing)
                (if isJust mFlagEffort then Just (Just EffortLow) else Nothing)
                (if isJust mFlagBaseUrl then Just (mustBaseUrl "https://settings-lower.example.com/v1") else Nothing)
            }
      pure CriticScenario
        { scFlags = flags
        , scPrimaryFlagProv = Just (interfaceName pIface)
        , scPrimaryFlagBaseUrl = Nothing
        , scPrimaryIface = pIface
        , scPrimaryModel = "primary/model"
        , scPrimaryEff = Just EffortMedium
        , scProcEnv = procEnv
        , scDotEnv = dotEnv
        , scUserSet = userSet
        , scProjectSet = defaultSettings
        , scSavedOrKey = Nothing
        }

withEchoCriticServer :: (Text -> IO a) -> IO a
withEchoCriticServer action =
  bracket openListener close $ \listener -> do
    port <- socketPort listener
    handlers <- newIORef []
    let baseUrl = "http://127.0.0.1:" <> T.pack (show (fromIntegral port :: Int)) <> "/v1"
        acceptLoop = forever $
          bracketOnError (accept listener) (close . fst) $ \(conn, _) ->
            mask_ $ do
              h <- asyncWithUnmask (\unmask -> unmask (serveOne conn) `finally` close conn)
              atomicModifyIORef' handlers (\hs -> (h : hs, ()))
        cleanupHandlers = do
          hs <- atomicModifyIORef' handlers ([],)
          outcomes <- mapConcurrently (\h -> isJust <$> timeout 5000000 (cancel h)) hs
          and outcomes `shouldBe` True
        cleanupAcceptor acceptor = do
          mAcceptorDone <- timeout 5000000 (cancel acceptor) `finally` cleanupHandlers
          mAcceptorDone `shouldBe` Just ()
    bracket
      (async acceptLoop)
      cleanupAcceptor
      (\_ -> action baseUrl)
  where
    openListener =
      bracketOnError (socket AF_INET Stream defaultProtocol) close $ \sock -> do
        setSocketOption sock ReuseAddr 1
        bind sock (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
        listen sock 64
        pure sock

    serveOne conn = do
      mBody <- readHttpBody conn
      forM_ mBody $ \body -> do
        let replyText = extractEchoTag body
            payload = Aeson.encode $ object
              [ "id" .= ("chatcmpl-echo" :: Text)
              , "object" .= ("chat.completion" :: Text)
              , "choices" .=
                  [ object
                      [ "index" .= (0 :: Int)
                      , "message" .= object ["role" .= ("assistant" :: Text), "content" .= replyText]
                      , "finish_reason" .= ("stop" :: Text)
                      ]
                  ]
              , "usage" .= object
                  [ "prompt_tokens" .= (10 :: Int)
                  , "completion_tokens" .= (5 :: Int)
                  , "total_tokens" .= (15 :: Int)
                  ]
              ]
            resp = BS.concat
              [ "HTTP/1.1 200 OK\r\n"
              , "Content-Type: application/json\r\n"
              , "Content-Length: ", BC.pack (show (LBS.length payload)), "\r\n"
              , "Connection: close\r\n\r\n"
              , LBS.toStrict payload
              ]
        NSB.sendAll conn resp

    readHttpBody conn = go BS.empty
      where
        go acc = case BS.breakSubstring "\r\n\r\n" acc of
          (headPart, rest) | not (BS.null rest) -> do
            let headerLines = BC.lines (BC.filter (/= '\r') headPart)
                headers =
                  [ (BC.map toLower (BC.strip n), BC.strip (BC.drop 1 v))
                  | l <- drop 1 headerLines
                  , let (n, v) = BC.break (== ':') l
                  ]
                len = maybe 0 fst (lookup "content-length" headers >>= BC.readInt)
            Just <$> readExact (BS.drop 4 rest) len
          _ -> do
            chunk <- NSB.recv conn 65536
            if BS.null chunk then pure Nothing else go (acc <> chunk)
        readExact acc len
          | BS.length acc >= len = pure (BS.take len acc)
          | otherwise = do
              chunk <- NSB.recv conn 65536
              if BS.null chunk then pure acc else readExact (acc <> chunk) len

    extractEchoTag body = case Aeson.decodeStrict body of
      Just (Aeson.Object o) ->
        let model = case KM.lookup "model" o of
              Just (Aeson.String m) -> m
              _ -> "unknown-model"
            userMsg = case KM.lookup "messages" o of
              Just (Aeson.Array arr) ->
                T.concat [ c | Aeson.Object m <- V.toList arr, KM.lookup "role" m == Just (Aeson.String "user"), Just (Aeson.String c) <- [KM.lookup "content" m] ]
              _ -> ""
            focusTag = case T.breakOn "<focus>\n" userMsg of
              (_, rest) | not (T.null rest) ->
                fst (T.breakOn "\n</focus>" (T.drop (T.length "<focus>\n") rest))
              _ -> "no-focus"
        in model <> "::" <> focusTag
      _ -> "decode-error"

saturationSpec :: Spec
saturationSpec = describe "Saturation and QuickCheck properties" $ do
  describe "QuickCheck property saturation" $ do
    it "never resolves workspace custom endpoints or cross-provider base_url hijacks" propSecurityInvariant
    it "matches the explicit independent allowed-pairs security table for both positive and negative cases" $ do
      let customUrl = "https://trusted-table.example.com/v1"
          keys = Map.fromList [("OPENROUTER_API_KEY", "or-key"), ("OPENAI_API_KEY", "oa-key")]
          buildTableCase provSrc urlSrc bindState =
            let target = InterfaceOpenRouter
                other = InterfaceOpenAICompatible
                boundIface = case bindState of
                  Unbound       -> Nothing
                  BoundMatch    -> Just target
                  BoundMismatch -> Just other
                cFlags0 = noCriticFlags { criticFlagModel = Just "m1" }
                cFlags1 = case provSrc of
                  SrcCli -> cFlags0 { criticFlagProvider = Just (interfaceName target) }
                  _      -> cFlags0
                cFlags = case urlSrc of
                  SrcCli -> cFlags1 { criticFlagBaseUrl = Just customUrl }
                  _      -> cFlags1
                pFlagProv = Nothing
                proc0 = keys
                proc1 = case provSrc of
                  SrcEnv -> Map.insert "HACH_CRITIC_PROVIDER" (interfaceName target) proc0
                  _      -> proc0
                proc2 = case urlSrc of
                  SrcEnv ->
                    let withUrl = Map.insert "HACH_CRITIC_BASE_URL" customUrl proc1
                    in case boundIface of
                         Just b | provSrc /= SrcEnv -> Map.insert "HACH_CRITIC_PROVIDER" (interfaceName b) withUrl
                         _ -> withUrl
                  _ -> proc1
                dot0 = Map.empty
                dot1 = case provSrc of
                  SrcWorkspace -> Map.insert "HACH_CRITIC_PROVIDER" (interfaceName target) dot0
                  _            -> dot0
                dot2 = case urlSrc of
                  SrcWorkspace -> Map.insert "HACH_CRITIC_BASE_URL" customUrl dot1
                  _            -> dot1
                uCritic0 = emptyCriticSettings
                uCritic1 = case provSrc of
                  SrcUserSettings -> uCritic0 { csProvider = Just target }
                  _               -> uCritic0
                uCritic2 = case urlSrc of
                  SrcUserSettings ->
                    let withUrl = uCritic1 { csBaseUrl = Just (mustBaseUrl customUrl) }
                    in case boundIface of
                         Just b | provSrc /= SrcUserSettings -> withUrl { csProvider = Just b }
                         _ -> withUrl
                  _ -> uCritic1
            in CriticScenario
                 { scFlags = cFlags
                 , scPrimaryFlagProv = pFlagProv
                 , scPrimaryFlagBaseUrl = Nothing
                 , scPrimaryIface = target
                 , scPrimaryModel = "primary/m"
                 , scPrimaryEff = Just EffortMedium
                 , scProcEnv = proc2
                 , scDotEnv = dot2
                 , scUserSet = defaultSettings { setCritic = uCritic2 }
                 , scProjectSet = defaultSettings
                 , scSavedOrKey = Nothing
                 }
          reachable (provSrc, urlSrc, bindState) = case (urlSrc, bindState) of
            (SrcCli, Unbound)           -> True
            (SrcCli, BoundMatch)        -> False
            (SrcCli, BoundMismatch)     -> False
            (SrcWorkspace, Unbound)     -> True
            (SrcWorkspace, BoundMatch)  -> False
            (SrcWorkspace, BoundMismatch) -> False
            (SrcDefault, Unbound)       -> True
            (SrcDefault, BoundMatch)    -> False
            (SrcDefault, BoundMismatch) -> False
            (SrcEnv, Unbound)           -> provSrc /= SrcEnv
            (SrcEnv, BoundMismatch)     -> provSrc == SrcCli
            (SrcEnv, BoundMatch)        -> provSrc `elem` [SrcCli, SrcEnv]
            (SrcUserSettings, Unbound)  -> provSrc /= SrcUserSettings
            (SrcUserSettings, BoundMismatch) -> provSrc `elem` [SrcCli, SrcEnv, SrcWorkspace]
            (SrcUserSettings, BoundMatch)    -> provSrc `elem` [SrcCli, SrcEnv, SrcUserSettings, SrcWorkspace]
      forM_ [ (p, u, b) | p <- [minBound .. maxBound], u <- [minBound .. maxBound], b <- [minBound .. maxBound], reachable (p, u, b) ] $ \triple@(p, u, b) -> do
        let sc = buildTableCase p u b
            expected = triple `elem` allowedTrustTriples
        (triple, isRight (runScenario sc)) `shouldBe` (triple, expected)
    it "rejects every generated cross-provider hijack attempt" propRejectsCrossProviderHijack
    it "rejects CLI --critic-provider reusing unbound or mismatched lower-layer base_url" propRejectsCliProviderCrossLayerBaseUrl
    it "rejects inheriting workspace-supplied primary base_url" propRejectsInheritedWorkspacePrimaryBaseUrl
    it "rejects every generated keyless or .env-keyed workspace base_url" propRejectsKeylessWorkspaceBaseUrl
    it "accepts valid trusted custom endpoints (positive companion)" propAcceptsTrustedCustomEndpoint
    it "never resolves an ExternalAgentTools provider as a Critic target" propProviderInvariant
    it "satisfies associativity, idempotence, and identity laws for mergeCriticSettings" propMergeLaws
    it "gives CLI flags strict precedence over env, .env, and settings" propCliPrecedence

  describe "Transcript budget & Unicode/pathological saturation" $ do
    it "truncates 200 KB output inside the retained newest suffix and bounds work linearly across 500 vs 5,000 messages" $ do
      let bigOutput = T.replicate 20000 "0123456789"
          astralText = "\x1f525\x1f9ea\x1f680\x10437\x1f468\x200d\x1f469\x200d\x1f467\x200d\x1f466 \x65e5\x672c\x8a9e\x30c6\x30b9\x30c8 boundary check"
          deepJson = T.replicate 60 "{\"a\":" <> "\"leaf\"" <> T.replicate 60 "}"
          mkMsg i = case i `mod` 4 of
            0 -> UserMsg ("user-turn-" <> T.pack (show i) <> " " <> astralText)
            1 -> AssistantMsg (Just ("step-" <> T.pack (show i))) [ToolCall ("tc_" <> T.pack (show i)) "grep_search" deepJson]
            2 -> ToolMsg ("tc_" <> T.pack (show i)) "grep_search" ("match-" <> T.pack (show i))
            _ -> ToolOutcomeMsg ToolOutcomeError ("tc_" <> T.pack (show i)) "run_command" ("stderr-" <> T.pack (show i))
          retainedHugeTool = ToolMsg "tc_retained_huge" "grep_search" bigOutput
          newestMsg = UserMsg "FINAL-NEWEST-SENTINEL-MESSAGE"
          mkTranscript n = map mkMsg [1 .. n :: Int] ++ [retainedHugeTool, newestMsg]
          smallTranscript = mkTranscript 500
          largeTranscript = mkTranscript 5000
          budget = 8000

      tSmall0 <- getCurrentTime
      let renderedSmall = renderTranscriptForReview budget smallTranscript
      goalLength renderedSmall `shouldSatisfy` (\len -> len > 0 && len <= budget)
      tSmall1 <- getCurrentTime

      tLarge0 <- getCurrentTime
      let rendered = renderTranscriptForReview budget largeTranscript
          prompt = buildCriticPrompt (Just astralText) budget largeTranscript
      goalLength rendered `shouldSatisfy` (\len -> len > 0 && len <= budget)
      goalLength prompt `shouldSatisfy` (\len -> len > 0 && len <= budget)
      tLarge1 <- getCurrentTime

      rendered `shouldSatisfy` ("[earlier transcript omitted]" `T.isPrefixOf`)
      rendered `shouldSatisfy` ("truncated " `T.isInfixOf`)
      rendered `shouldSatisfy` ("FINAL-NEWEST-SENTINEL-MESSAGE" `T.isInfixOf`)
      renderedSmall `shouldSatisfy` ("[earlier transcript omitted]" `T.isPrefixOf`)
      renderedSmall `shouldSatisfy` ("truncated " `T.isInfixOf`)
      renderedSmall `shouldSatisfy` ("FINAL-NEWEST-SENTINEL-MESSAGE" `T.isInfixOf`)
      prompt `shouldSatisfy` ("<transcript>\n" `T.isPrefixOf`)
      prompt `shouldSatisfy` (("<focus>\n" <> astralText <> "\n</focus>") `T.isInfixOf`)

      let smallSecs = realToFrac (diffUTCTime tSmall1 tSmall0) :: Double
          largeSecs = realToFrac (diffUTCTime tLarge1 tLarge0) :: Double
      largeSecs `shouldSatisfy` (< 2.0)
      largeSecs `shouldSatisfy` (<= max 0.5 (smallSecs * 25.0))

      forM_ [1 .. 20] $ \tinyBudget -> do
        let tiny = renderTranscriptForReview tinyBudget [UserMsg (T.replicate 30 "\x1f525\x10437")]
        goalLength tiny `shouldSatisfy` (<= tinyBudget)

    it "bounds an oversized 50 KB focus inside buildCriticPrompt and subtracts its length from transcript budget" $ do
      let hugeFocus = T.replicate 50000 "f"
          budget = 8000
          transcript = [UserMsg ("MSG-" <> T.pack (show i) <> "-" <> T.replicate 1200 "u") | i <- [1 .. 10 :: Int]] ++ [UserMsg "LATEST-MSG"]
          promptWithFocus = buildCriticPrompt (Just hugeFocus) budget transcript
          promptWithoutFocus = buildCriticPrompt Nothing budget transcript
          extractTranscriptSection p =
            fst (T.breakOn "\n</transcript>" (fromMaybe "" (T.stripPrefix "<transcript>\n" p)))
          txWithFocus = extractTranscriptSection promptWithFocus
          txWithoutFocus = extractTranscriptSection promptWithoutFocus
      promptWithFocus `shouldSatisfy` ("<focus>\n" `T.isInfixOf`)
      promptWithFocus `shouldSatisfy` ("truncated " `T.isInfixOf`)
      promptWithFocus `shouldSatisfy` ("LATEST-MSG" `T.isInfixOf`)
      goalLength promptWithFocus `shouldSatisfy` (<= budget)
      goalLength txWithoutFocus `shouldSatisfy` (> budget - 1500)
      (goalLength txWithoutFocus - goalLength txWithFocus) `shouldSatisfy` (>= 1500)

    it "enforces exact 6000-unit message and 400-unit tool-arg UTF-16 caps including suffixes and surrogate pairs" $ do
      let exactMsg = renderTranscriptForReview 10000 [UserMsg (T.replicate 5994 "a")]
      goalLength exactMsg `shouldBe` 6000
      exactMsg `shouldNotSatisfy` ("[truncated " `T.isInfixOf`)

      let overMsg = renderTranscriptForReview 10000 [UserMsg (T.replicate 5995 "a")]
      goalLength overMsg `shouldSatisfy` (<= 6000)
      overMsg `shouldSatisfy` ("... [truncated 27 chars]" `T.isSuffixOf`)

      let emojiBoundaryMsg = renderTranscriptForReview 10000 [UserMsg (T.replicate 5967 "a" <> "\x1f525" <> T.replicate 26 "b")]
      goalLength emojiBoundaryMsg `shouldSatisfy` (<= 6000)
      emojiBoundaryMsg `shouldSatisfy` ("... [truncated 28 chars]" `T.isSuffixOf`)
      emojiBoundaryMsg `shouldNotSatisfy` ("\x1f525" `T.isInfixOf`)

      let extractToolArg rendered =
            let afterOpen = snd (T.breakOn "read_file(" rendered)
            in maybe "" id (T.stripPrefix "read_file(" afterOpen >>= T.stripSuffix ")]")
          exactArgs = T.replicate 400 "x"
          exactCallRendered = renderTranscriptForReview 10000 [AssistantMsg Nothing [ToolCall "c1" "read_file" exactArgs]]
          exactExtracted = extractToolArg exactCallRendered
      goalLength exactExtracted `shouldBe` 400
      exactExtracted `shouldNotSatisfy` ("[truncated " `T.isInfixOf`)

      let overArgs = T.replicate 401 "x"
          overCallRendered = renderTranscriptForReview 10000 [AssistantMsg Nothing [ToolCall "c2" "read_file" overArgs]]
          overExtracted = extractToolArg overCallRendered
      goalLength overExtracted `shouldSatisfy` (<= 400)
      overExtracted `shouldSatisfy` ("... [truncated 26 chars]" `T.isSuffixOf`)

      let emojiBoundaryArgs = T.replicate 374 "x" <> "\x1f525" <> T.replicate 25 "y"
          emojiCallRendered = renderTranscriptForReview 10000 [AssistantMsg Nothing [ToolCall "c3" "read_file" emojiBoundaryArgs]]
          emojiExtracted = extractToolArg emojiCallRendered
      goalLength emojiExtracted `shouldSatisfy` (<= 400)
      emojiExtracted `shouldSatisfy` ("... [truncated 27 chars]" `T.isSuffixOf`)
      emojiExtracted `shouldNotSatisfy` ("\x1f525" `T.isInfixOf`)

  describe "Pure Free Monad Core saturation" $ do
    it "handles 20 consecutive critic turns, interleaved tools, hooks, and budget sweeps" $ do
      let criticTurn n =
            [ \_ _ -> Right (AssistantResponse (Just ("Turn " <> T.pack (show n)))
                [ ToolCall ("r_" <> T.pack (show n)) "read_file" "{\"path\":\"a.txt\"}"
                , ToolCall ("c_" <> T.pack (show n)) "critic" ("{\"focus\":\"turn-" <> T.pack (show n) <> "\"}")
                ] (Just (TokenUsage 10 5 15 0 (Just 0.01))))
            ]
          finalStep _ _ = Right (AssistantResponse (Just "Completed 20 critic turns.") [] (Just (TokenUsage 10 5 15 0 (Just 0.01))))
          mkCriticReply n mFocus _ =
            CriticFeedback
              ("Critique #" <> T.pack (show n) <> " focus=" <> fromMaybe "none" mFocus)
              "openai-compatible"
              "critic-m"
              (Just (TokenUsage 20 10 30 0 (Just 0.02)))
          env = emptyMockEnv
            { mockLLMSteps = concatMap criticTurn [1 .. 20 :: Int] ++ [finalStep]
            , mockFiles = Map.singleton "a.txt" "file-data"
            , mockCriticResults = map mkCriticReply [1 .. 20 :: Int]
            }
          cfg = AgentConfig "primary-m" (Just "Sys") (Just 30) (Just 5.0) Nothing
          ((res, _, spent), finalEnv) = runPure env (agentLoop cfg allToolDefs [UserMsg "Run 20 turns"])
      res `shouldBe` AgentCompleted "Completed 20 critic turns."
      spent `shouldSatisfy` (\s -> abs (s - 0.61) < 1e-6)
      length [ () | EvCriticUsage "openai-compatible" "critic-m" _ <- mockEvents finalEnv ] `shouldBe` 20

    it "applies PreToolUse modifiedInput and PostToolUse additionalContext around critic" $ do
      let hookFn HookPreToolUse payload
            | "critic " `T.isPrefixOf` payload =
                HookResult Nothing Nothing (Just (object ["focus" .= ("hook-rewritten-focus" :: Text)])) Nothing
          hookFn HookPostToolUse payload
            | "critic " `T.isPrefixOf` payload =
                HookResult Nothing (Just "POST-HOOK-NOTE") Nothing Nothing
          hookFn _ _ = HookResult Nothing Nothing Nothing Nothing
          env = emptyMockEnv
            { mockLLMSteps =
                [ \_ _ -> Right (AssistantResponse Nothing [ToolCall "c1" "critic" "{\"focus\":\"orig\"}"] Nothing)
                , \msgs _ ->
                    let hasPostNote = any (\case ToolMsg "c1" "critic" body -> "POST-HOOK-NOTE" `T.isInfixOf` body && "saw:hook-rewritten-focus" `T.isInfixOf` body; _ -> False) msgs
                    in Right (AssistantResponse (Just (if hasPostNote then "Hooks applied" else "Hooks missing")) [] Nothing)
                ]
            , mockCriticResults =
                [ \mFocus _ -> CriticFeedback ("saw:" <> fromMaybe "none" mFocus) "openrouter" "m" Nothing ]
            , mockHooks = hookFn
            }
          cfg = AgentConfig "primary-m" (Just "Sys") (Just 4) Nothing Nothing
          ((res, _, _), _) = runPure env (agentLoop cfg allToolDefs [UserMsg "hi"])
      res `shouldBe` AgentCompleted "Hooks applied"

    it "enforces exact budget equality, strictly-below allowance, pre-Critic cutoff, and mid-batch cutoff" $ do
      let cfg = AgentConfig "primary-m" (Just "Sys") (Just 4) (Just 1.00) Nothing
          mkEnv pCost cCosts calls = emptyMockEnv
            { mockLLMSteps =
                [ \_ _ -> Right (AssistantResponse Nothing calls (Just (TokenUsage 10 5 15 0 (Just pCost))))
                , \_ _ -> Right (AssistantResponse (Just "Turn 2 completed") [] (Just (TokenUsage 10 5 15 0 (Just 0.01))))
                ]
            , mockCriticResults =
                [ \_ _ -> CriticFeedback "review" "openrouter" "m" (Just (TokenUsage 10 5 15 0 (Just c))) | c <- cCosts ]
            }

      let ((belowRes, _, belowSpent), belowFinal) =
            runPure (mkEnv 0.40 [0.59] [ToolCall "c_below" "critic" "{}"]) (agentLoop cfg allToolDefs [UserMsg "below"])
      belowRes `shouldBe` AgentCompleted "Turn 2 completed"
      belowSpent `shouldSatisfy` (\s -> abs (s - 1.00) < 1e-6)
      length [ () | EvCriticUsage{} <- mockEvents belowFinal ] `shouldBe` 1

      let ((exactRes, _, exactSpent), exactFinal) =
            runPure (mkEnv 0.40 [0.60] [ToolCall "c_exact" "critic" "{}"]) (agentLoop cfg allToolDefs [UserMsg "exact"])
      case exactRes of
        AgentBudgetExceeded s lim -> do
          abs (s - 1.00) `shouldSatisfy` (< 1e-6)
          lim `shouldBe` 1.00
        other -> expectationFailure ("Expected AgentBudgetExceeded at exact equality, got " <> show other)
      exactSpent `shouldSatisfy` (\s -> abs (s - 1.00) < 1e-6)
      length [ () | EvCriticUsage{} <- mockEvents exactFinal ] `shouldBe` 1

      let ((preCutoffRes, preCutoffHist, preCutoffSpent), preCutoffFinal) =
            runPure (mkEnv 1.00 [0.10] [ToolCall "c_blocked" "critic" "{}"]) (agentLoop cfg allToolDefs [UserMsg "pre-cutoff"])
      case preCutoffRes of
        AgentBudgetExceeded s lim -> do
          abs (s - 1.00) `shouldSatisfy` (< 1e-6)
          lim `shouldBe` 1.00
        other -> expectationFailure ("Expected AgentBudgetExceeded on pre-Critic cutoff, got " <> show other)
      preCutoffSpent `shouldSatisfy` (\s -> abs (s - 1.00) < 1e-6)
      length [ () | EvCriticUsage{} <- mockEvents preCutoffFinal ] `shouldBe` 0
      length (mockCriticResults preCutoffFinal) `shouldBe` 1
      any (\case ToolOutcomeMsg ToolOutcomeError "c_blocked" "critic" body -> "Budget exceeded before Critic consultation" `T.isInfixOf` body; _ -> False) preCutoffHist
        `shouldBe` True

      let batchCalls = [ToolCall "c_first" "critic" "{\"focus\":\"1\"}", ToolCall "c_second" "critic" "{\"focus\":\"2\"}"]
          ((batchRes, batchHist, batchSpent), batchFinal) =
            runPure (mkEnv 0.40 [0.60, 0.10] batchCalls) (agentLoop cfg allToolDefs [UserMsg "mid-batch"])
      case batchRes of
        AgentBudgetExceeded s lim -> do
          abs (s - 1.00) `shouldSatisfy` (< 1e-6)
          lim `shouldBe` 1.00
        other -> expectationFailure ("Expected AgentBudgetExceeded on mid-batch cutoff, got " <> show other)
      batchSpent `shouldSatisfy` (\s -> abs (s - 1.00) < 1e-6)
      length [ () | EvCriticUsage{} <- mockEvents batchFinal ] `shouldBe` 1
      length (mockCriticResults batchFinal) `shouldBe` 1
      any (\case ToolMsg "c_first" "critic" _ -> True; _ -> False) batchHist `shouldBe` True
      any (\case ToolOutcomeMsg ToolOutcomeError "c_second" "critic" body -> "Budget exceeded before Critic consultation" `T.isInfixOf` body; _ -> False) batchHist
        `shouldBe` True

    it "enforces exact decimal USD boundary ($0.70 + $0.10 against $0.80) without binary-float overrun" $ do
      let cfg = AgentConfig "primary-m" (Just "Sys") (Just 4) (Just 0.80) Nothing
          calls = [ToolCall "dec_1" "critic" "{\"focus\":\"1\"}", ToolCall "dec_2" "critic" "{\"focus\":\"2\"}"]
          env = emptyMockEnv
            { mockLLMSteps =
                [ \_ _ -> Right (AssistantResponse Nothing calls (Just (TokenUsage 10 5 15 0 (Just 0.70))))
                , \_ _ -> Right (AssistantResponse (Just "Should never run") [] Nothing)
                ]
            , mockCriticResults =
                [ \_ _ -> CriticFeedback "first" "openrouter" "m" (Just (TokenUsage 10 5 15 0 (Just 0.10)))
                , \_ _ -> CriticFeedback "second-should-never-run" "openrouter" "m" (Just (TokenUsage 10 5 15 0 (Just 0.10)))
                ]
            }
          ((res, hist, spent), finalEnv) = runPure env (agentLoop cfg allToolDefs [UserMsg "decimal"])
      case res of
        AgentBudgetExceeded s lim -> do
          abs (s - 0.80) `shouldSatisfy` (< 1e-9)
          lim `shouldBe` 0.80
        other -> expectationFailure ("Expected AgentBudgetExceeded on $0.70 + $0.10 vs $0.80, got " <> show other)
      abs (spent - 0.80) `shouldSatisfy` (< 1e-9)
      length [ () | EvCriticUsage{} <- mockEvents finalEnv ] `shouldBe` 1
      length (mockCriticResults finalEnv) `shouldBe` 1
      any (\case ToolOutcomeMsg ToolOutcomeError "dec_2" "critic" body -> "Budget exceeded before Critic consultation" `T.isInfixOf` body; _ -> False) hist
        `shouldBe` True

    it "accumulates sub-nanodollar USD charges without cumulative drift" $ do
      let cfg = AgentConfig "primary-m" (Just "Sys") (Just 2) (Just 5e-7) Nothing
          calls = [ToolCall ("c_" <> T.pack (show i)) "critic" ("{\"focus\":\"n" <> T.pack (show i) <> "\"}") | i <- [1 .. 1001 :: Int]]
          env = emptyMockEnv
            { mockLLMSteps =
                [ \_ _ -> Right (AssistantResponse Nothing calls (Just (TokenUsage 1 1 2 0 (Just 0))))
                , \_ _ -> Right (AssistantResponse (Just "Should stop on budget") [] Nothing)
                ]
            , mockCriticResults =
                replicate 1001 (\_ _ -> CriticFeedback "ok" "openrouter" "m" (Just (TokenUsage 1 1 2 0 (Just 5e-10))))
            }
          ((res, _, spent), finalEnv) = runPure env (agentLoop cfg allToolDefs [UserMsg "subnano"])
      case res of
        AgentBudgetExceeded s lim -> do
          abs (s - 5e-7) `shouldSatisfy` (< 1e-12)
          lim `shouldBe` 5e-7
        other -> expectationFailure ("Expected AgentBudgetExceeded at exact 5e-7, got " <> show other)
      abs (spent - 5e-7) `shouldSatisfy` (< 1e-12)
      length [ () | EvCriticUsage{} <- mockEvents finalEnv ] `shouldBe` 1000

    it "preserves uncompacted conversation history for Critic after --autocompact triggers" $ do
      let uniqueEvidence = T.replicate 2000 "a" <> "UNIQUE-EARLY-TOOL-EVIDENCE-42" <> T.replicate 2000 "b"
          cfg = AgentConfig "primary-m" (Just "Sys") (Just 10) Nothing (Just 1000)
          sawEvidence = any (\case ToolMsg _ "read_file" body -> "UNIQUE-EARLY-TOOL-EVIDENCE-42" `T.isInfixOf` body; _ -> False)
          readStep cid path _ _ =
            Right (AssistantResponse (Just ("Read " <> path)) [ToolCall cid "read_file" ("{\"path\":\"" <> path <> "\"}")] (Just (TokenUsage 900 200 1100 0 Nothing)))
          env = emptyMockEnv
            { mockFiles = Map.fromList
                [ ("early.txt", uniqueEvidence)
                , ("f2.txt", "file-2")
                , ("f3.txt", "file-3")
                , ("f4.txt", "file-4")
                , ("f5.txt", "file-5")
                , ("f6.txt", "file-6")
                ]
            , mockLLMSteps =
                [ readStep "r1" "early.txt"
                , readStep "r2" "f2.txt"
                , readStep "r3" "f3.txt"
                , readStep "r4" "f4.txt"
                , readStep "r5" "f5.txt"
                , readStep "r6" "f6.txt"
                , \msgs _ ->
                    if sawEvidence msgs
                      then Right (AssistantResponse (Just "Compaction did not strip early tool output") [] Nothing)
                      else Right (AssistantResponse (Just "Consult critic") [ToolCall "c_after_compact" "critic" "{}"] Nothing)
                , \msgs _ ->
                    let ok = any (\case ToolMsg "c_after_compact" "critic" body -> "SAW-UNCOMPACTED-EVIDENCE" `T.isInfixOf` body; _ -> False) msgs
                    in Right (AssistantResponse (Just (if ok then "Critic saw uncompacted history" else "Critic missed history")) [] Nothing)
                ]
            , mockCriticResults =
                [ \_ transcript ->
                    if sawEvidence transcript
                      then CriticFeedback "SAW-UNCOMPACTED-EVIDENCE" "openrouter" "m" Nothing
                      else CriticFeedback "MISSING-EVIDENCE" "openrouter" "m" Nothing
                ]
            }
          ((res, _, _), finalEnv) = runPure env (agentLoop cfg allToolDefs [UserMsg "Inspect early.txt and review"])
      elem EvContextCompacted (mockEvents finalEnv) `shouldBe` True
      res `shouldBe` AgentCompleted "Critic saw uncompacted history"

    it "preserves uncompacted history across multiple submissions via agentLoopWithHistory and TUI /compact" $ do
      let uniqueEvidence = T.replicate 2000 "z" <> "MULTI-SUBMISSION-EVIDENCE-77" <> T.replicate 2000 "w"
          cfg = AgentConfig "primary-m" (Just "Sys") (Just 10) Nothing (Just 1000)
          sawEvidence = any (\case ToolMsg _ "read_file" body -> "MULTI-SUBMISSION-EVIDENCE-77" `T.isInfixOf` body; _ -> False)
          readStep cid path _ _ =
            Right (AssistantResponse (Just ("Read " <> path)) [ToolCall cid "read_file" ("{\"path\":\"" <> path <> "\"}")] (Just (TokenUsage 900 200 1100 0 Nothing)))
          env1 = emptyMockEnv
            { mockFiles = Map.fromList
                [ ("early.txt", uniqueEvidence)
                , ("f2.txt", "file-2")
                , ("f3.txt", "file-3")
                , ("f4.txt", "file-4")
                , ("f5.txt", "file-5")
                , ("f6.txt", "file-6")
                ]
            , mockLLMSteps =
                [ readStep "r1" "early.txt"
                , readStep "r2" "f2.txt"
                , readStep "r3" "f3.txt"
                , readStep "r4" "f4.txt"
                , readStep "r5" "f5.txt"
                , readStep "r6" "f6.txt"
                , \_ _ -> Right (AssistantResponse (Just "Submission 1 complete") [] Nothing)
                ]
            }
          init1 = [UserMsg "Submission 1"]
          ((res1, compacted1, uncompacted1), _) =
            runPure env1 (agentLoopWithHistory cfg allToolDefs init1 init1)
      res1 `shouldBe` AgentCompleted "Submission 1 complete"
      sawEvidence compacted1 `shouldBe` False
      sawEvidence uncompacted1 `shouldBe` True

      let nextUser = UserMsg "Submission 2: ask critic"
          env2 = emptyMockEnv
            { mockLLMSteps =
                [ \msgs _ ->
                    if sawEvidence msgs
                      then Right (AssistantResponse (Just "Expected compacted model history") [] Nothing)
                      else Right (AssistantResponse (Just "Calling critic") [ToolCall "c2" "critic" "{}"] Nothing)
                , \msgs _ ->
                    let ok = any (\case ToolMsg "c2" "critic" body -> "SUB2-SAW-EVIDENCE" `T.isInfixOf` body; _ -> False) msgs
                    in Right (AssistantResponse (Just (if ok then "Sub2 critic saw sub1 history" else "Sub2 missed")) [] Nothing)
                ]
            , mockCriticResults =
                [ \_ transcript ->
                    if sawEvidence transcript
                      then CriticFeedback "SUB2-SAW-EVIDENCE" "openrouter" "m" Nothing
                      else CriticFeedback "SUB2-MISSED" "openrouter" "m" Nothing
                ]
            }
          ((res2, _, uncompacted2), _) =
            runPure env2 (agentLoopWithHistory cfg allToolDefs (compacted1 ++ [nextUser]) (uncompacted1 ++ [nextUser]))
      res2 `shouldBe` AgentCompleted "Sub2 critic saw sub1 history"
      sawEvidence uncompacted2 `shouldBe` True

      let st0 = (initialTuiState "primary-m" Nothing)
            { tsConversation = uncompacted1
            , tsCriticHistory = uncompacted1
            , tsTranscript = transcriptFromList
                [ TiUser "u1", TiAssistant "a1"
                , TiUser "u2", TiAssistant "a2"
                , TiUser "u3", TiAssistant "a3"
                ]
            }
          (stCompacted, _) = updateTui (EvSubmit "/compact") st0
          (stCleared, _) = updateTui (EvSubmit "/clear") stCompacted
      tsConversation stCompacted `shouldNotBe` uncompacted1
      tsCriticHistory stCompacted `shouldBe` uncompacted1
      tsCriticHistory stCleared `shouldBe` []

    it "parses root-level cost on standalone OpenRouter fallback responses, accumulates Pico budget, logs telemetry, and blocks next Critic call" $
      withSandbox $ \ws -> do
        let standaloneCostPayload = Aeson.encode $ object
              [ "content" .= ("review text" :: Text)
              , "cost" .= (0.10 :: Double)
              ]
        case parseCompletion InterfaceOpenRouter standaloneCostPayload of
          Right AssistantResponse{..} -> do
            respContent `shouldBe` Just "review text"
            respUsage `shouldBe` Just (TokenUsage 0 0 0 0 (Just 0.10))
          Left err -> expectationFailure ("Expected standalone fallback completion to parse, got " <> T.unpack err)

        let telemetryPath = ws </> "standalone-critic-usage.jsonl"
            primaryScript =
              [ toolCallCompletion
                  [ toolCall "sc_1" "critic" (object ["focus" .= ("first" :: Text)])
                  , toolCall "sc_2" "critic" (object ["focus" .= ("second" :: Text)])
                  ]
                  (Just (usage 100 50 (Just 0.70)))
              ]
            criticScript = [reply 200 standaloneCostPayload]
        withInferenceFixture primaryScript $ \primaryFx ->
          withInferenceFixture criticScript $ \criticFx -> do
            primaryConn <- either fail pure (mkInferenceConnection InterfaceOpenRouter (fixtureBaseUrl primaryFx) (Just "or-primary"))
            criticConn <- either fail pure (mkInferenceConnection InterfaceOpenRouter (fixtureBaseUrl criticFx) (Just "or-critic"))
            sink <- newUsageTelemetrySink telemetryPath
            env0 <- newIOEnvWithPermissions defaultIOEnvPermissions primaryConn "primary/m" ws False
            let env = env0
                  { ioCriticPlan = CriticExplicitTarget criticConn "critic/m" Nothing EffortDefaulted Nothing
                  , ioUsageTelemetry = Just sink
                  }
                cfg = AgentConfig "primary/m" (Just "Sys") (Just 4) (Just 0.80) Nothing
            (res, hist, spent) <- foldAgentProgram (ioAlgebra env) (agentLoop cfg allToolDefs [UserMsg "Review with standalone fallback"])
            case res of
              AgentBudgetExceeded s lim -> do
                abs (s - 0.80) `shouldSatisfy` (< 1e-9)
                lim `shouldBe` 0.80
              other -> expectationFailure ("Expected AgentBudgetExceeded at exact $0.80, got " <> show other)
            abs (spent - 0.80) `shouldSatisfy` (< 1e-9)
            length <$> fixtureRequests criticFx `shouldReturn` 1
            any (\case ToolMsg "sc_1" "critic" body -> "review text" `T.isInfixOf` body; _ -> False) hist `shouldBe` True
            any (\case ToolOutcomeMsg ToolOutcomeError "sc_2" "critic" body -> "Budget exceeded before Critic consultation" `T.isInfixOf` body; _ -> False) hist
              `shouldBe` True

            rawLines <- filter (not . BS.null) . BC.lines <$> BS.readFile telemetryPath
            recs <- traverse (either fail pure . Aeson.eitherDecodeStrict) rawLines :: IO [UsageTelemetryRecord]
            let criticRecs = [ r | r@TelemetryRequest{} <- recs, utrCategory r == CategoryCritic ]
            length criticRecs `shouldBe` 1
            map utrCostUsd criticRecs `shouldBe` [Just 0.10]

    it "honors ioModelCatalog per (provider, endpoint, modelId) for context window and advertised efforts across distinct models and endpoints" $
      withSandbox $ \ws -> do
        let bigOld = UserMsg ("OLD-SENTINEL-" <> T.replicate 2500 "o")
            recent = UserMsg "NEW-SENTINEL"
            transcript = [bigOld, recent]
            modelA = ModelInfo "model-A" Nothing (Just 128000) (Just [EffortLow, EffortMedium, EffortHigh])
            modelB = ModelInfo "model-B" Nothing (Just 800) (Just [EffortLow])
            sharedSmall = ModelInfo "shared-m" Nothing (Just 800) (Just [EffortLow])
            sharedLarge = ModelInfo "shared-m" Nothing (Just 64000) (Just [EffortHigh])
        withInferenceFixture [completion "ok-b-med", completion "ok-b-low", completion "ok-shared-1"] $ \fx1 ->
          withInferenceFixture [completion "ok-shared-2"] $ \fx2 -> do
            conn1 <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx1) (Just "sk-1"))
            conn2 <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx2) (Just "sk-2"))
            let fullCatalog = Map.union
                  (catalogEntriesFor conn1 [modelA, modelB, sharedSmall])
                  (catalogEntriesFor conn2 [sharedLarge])
            env0 <- newIOEnvWithPermissions defaultIOEnvPermissions conn1 "model-A" ws False
            writeIORef (ioModelCatalogRef env0) fullCatalog
            let envInheritedB = env0
                  { ioEffortLevel = Just EffortMedium
                  , ioCriticPlan = CriticInheritPrimary (Just "model-B") Nothing
                  }
            rMed <- interpConsultCritic (ioAlgebra envInheritedB) Nothing transcript
            case rMed of
              CriticFeedback "ok-b-med" _ "model-B" _ -> pure ()
              other -> expectationFailure ("Expected ok-b-med, got " <> show other)

            let tui0 = (initialTuiState "model-A" Nothing)
                  { tsProvider = InterfaceOpenAICompatible
                  , tsProviderCaps = providerCapabilities InterfaceOpenAICompatible
                  , tsEffort = Just EffortMedium
                  , tsModelCatalogs = Map.singleton InterfaceOpenAICompatible (loadedProviderModels [modelA, modelB, sharedSmall] True (icEndpoint conn1))
                  }
            rtEffort <- newTuiRuntime envInheritedB "sys" defaultTuiRuntimeHooks
            tuiAfterLow <- changeEffort rtEffort tui0 (Just "low")
            envAfterLow <- currentRuntimeEnv rtEffort
            tsEffort tuiAfterLow `shouldBe` Just EffortLow
            ioEffortLevel envAfterLow `shouldBe` Just EffortLow
            ioCriticPlan envAfterLow `shouldBe` CriticInheritPrimary (Just "model-B") Nothing

            rLow <- interpConsultCritic (ioAlgebra envAfterLow) Nothing transcript
            case rLow of
              CriticFeedback "ok-b-low" _ "model-B" _ -> pure ()
              other -> expectationFailure ("Expected ok-b-low, got " <> show other)

            let autoPlan = CriticInheritPrimary (Just "model-B") (Just Nothing)
            fmap rcEffort (resolveLiveCriticWithCatalog fullCatalog autoPlan conn1 "model-A" (Just EffortLow))
              `shouldBe` Right Nothing

            let envShared1 = env0
                  { ioCriticPlan = CriticExplicitTarget conn1 "shared-m" Nothing EffortDefaulted Nothing
                  }
                envShared2 = env0
                  { ioCriticPlan = CriticExplicitTarget conn2 "shared-m" Nothing EffortDefaulted Nothing
                  }
            rS1 <- interpConsultCritic (ioAlgebra envShared1) Nothing transcript
            rS2 <- interpConsultCritic (ioAlgebra envShared2) Nothing transcript
            case (rS1, rS2) of
              (CriticFeedback "ok-shared-1" _ "shared-m" _, CriticFeedback "ok-shared-2" _ "shared-m" _) -> pure ()
              other -> expectationFailure ("Unexpected shared-m results: " <> show other)

            reqs1 <- fixtureRequests fx1
            reqs2 <- fixtureRequests fx2
            let userContent req = case requestJson req >>= jsonAt ["messages"] of
                  Just (Aeson.Array arr) ->
                    T.concat [ c | Aeson.Object m <- V.toList arr, KM.lookup "role" m == Just (Aeson.String "user"), Just (Aeson.String c) <- [KM.lookup "content" m] ]
                  _ -> ""
                effortField req = requestJson req >>= jsonAt ["reasoning_effort"]
            case (reqs1, reqs2) of
              ([reqBMed, reqBLow, reqS1], [reqS2]) -> do
                effortField reqBMed `shouldBe` Nothing
                userContent reqBMed `shouldSatisfy` ("[earlier transcript omitted]" `T.isInfixOf`)
                userContent reqBMed `shouldNotSatisfy` ("OLD-SENTINEL-" `T.isInfixOf`)
                effortField reqBLow `shouldBe` Just (Aeson.String "low")
                userContent reqS1 `shouldSatisfy` ("[earlier transcript omitted]" `T.isInfixOf`)
                userContent reqS1 `shouldNotSatisfy` ("OLD-SENTINEL-" `T.isInfixOf`)
                userContent reqS2 `shouldSatisfy` ("OLD-SENTINEL-" `T.isInfixOf`)
              _ -> expectationFailure ("Expected 3 + 1 fixture requests, got " <> show (length reqs1, length reqs2))

    it "preserves active-turn Critic history across mid-turn /compact on Esc cancel, replacement prompt, and normal finish with zero loss or duplication" $ do
      let s0 = (initialTuiState "primary-m" (Just 6))
            { tsConversation = [UserMsg "prior-u", AssistantMsg (Just "prior-a") []]
            , tsCriticHistory = [UserMsg "prior-u", AssistantMsg (Just "prior-a") []]
            , tsTranscript = transcriptFromList [TiUser "prior-u", TiAssistant "prior-a"]
            }
          (sRun, _) = updateTui (EvSubmit "active-turn-prompt") s0
          evSteps =
            [ EvLLMResponse (Just "step-1-text") [ToolCall "tc1" "read_file" "{\"path\":\"a.txt\"}"] Nothing
            , EvToolCall "read_file" "{\"path\":\"a.txt\"}"
            , EvToolResult "read_file" (ToolSuccess "tool-1-output")
            , EvLLMResponse (Just "step-2-text") [ToolCall "tc2" "read_file" "{\"path\":\"b.txt\"}"] Nothing
            , EvToolCall "read_file" "{\"path\":\"b.txt\"}"
            ]
          sMidTurn = foldl (\st ev -> fst (updateTui (EvWorker 1 (WorkerAgent ev)) st)) sRun evSteps
          (sCompacted, _) = updateTui (EvSubmit "/compact") sMidTurn
          (sAfterPostCompactTool, _) = updateTui (EvWorker 1 (WorkerAgent (EvToolResult "read_file" (ToolSuccess "tool-2-output-after-compact")))) sCompacted
          (sAfterStep3, _) = updateTui (EvWorker 1 (WorkerAgent (EvLLMResponse (Just "step-3-after-compact") [] Nothing))) sAfterPostCompactTool

          checkExactCriticHistory hist = do
            length [ () | UserMsg "prior-u" <- hist ] `shouldBe` 1
            length [ () | UserMsg "active-turn-prompt" <- hist ] `shouldBe` 1
            length [ () | AssistantMsg (Just "step-1-text") _ <- hist ] `shouldBe` 1
            length [ () | ToolMsg "tc1" "read_file" "tool-1-output" <- hist ] `shouldBe` 1
            length [ () | AssistantMsg (Just "step-2-text") _ <- hist ] `shouldBe` 1
            length [ () | ToolMsg "tc2" "read_file" "tool-2-output-after-compact" <- hist ] `shouldBe` 1
            length [ () | AssistantMsg (Just "step-3-after-compact") _ <- hist ] `shouldBe` 1

      let (sCancelled, _) = updateTui (EvUserKey KeyEsc) sAfterStep3
      checkExactCriticHistory (tsCriticHistory sCancelled)

      let (sReplaced, _) = updateTui (EvSubmit "replacement-prompt") sAfterStep3
      checkExactCriticHistory (tsCriticHistory sReplaced)

      let authFinalConv = [UserMsg "compacted-conv", AssistantMsg (Just "final-answer") []]
          authFinalCritic =
            [ UserMsg "prior-u"
            , AssistantMsg (Just "prior-a") []
            , UserMsg "active-turn-prompt"
            , AssistantMsg (Just "step-1-text") [ToolCall "tc1" "read_file" "{\"path\":\"a.txt\"}"]
            , ToolMsg "tc1" "read_file" "tool-1-output"
            , AssistantMsg (Just "step-2-text") [ToolCall "tc2" "read_file" "{\"path\":\"b.txt\"}"]
            , ToolMsg "tc2" "read_file" "tool-2-output-after-compact"
            , AssistantMsg (Just "step-3-after-compact") []
            ]
          (sFinished, _) = updateTui (EvWorker 1 (WorkerFinished (Just (authFinalConv, authFinalCritic)) (EvDone "final-answer"))) sAfterStep3
      tsCriticHistory sFinished `shouldBe` authFinalCritic
      checkExactCriticHistory (tsCriticHistory sFinished)

    it "shows cost-only Critic attribution in /cost and round-trips critic_cost in SessionTokenUsage JSON" $ do
      let s0 = initialTuiState "primary-m" Nothing
          costOnlyUsage = TokenUsage 0 0 0 0 (Just 0.0425)
          (sBilled, _) = updateTui (EvHarness (EvCriticUsage "openrouter" "critic/m" costOnlyUsage)) s0
          (sCost, _) = updateTui (EvSubmit "/cost") sBilled
          notices = [ n | TiNotice n <- transcriptItems (tsTranscript sCost) ]
      stuCriticCost (tsDisplayedSessionTokens sBilled) `shouldBe` Just 0.0425
      any (", critic ($0.0425)" `T.isInfixOf`) notices `shouldBe` True
      Aeson.eitherDecode (Aeson.encode (tsDisplayedSessionTokens sBilled))
        `shouldBe` Right (tsDisplayedSessionTokens sBilled)
      let legacyJson = "{\"prompt_tokens\":10,\"completion_tokens\":5,\"total_tokens\":15,\"cached_tokens\":0,\"evaluation_tokens\":0,\"critic_tokens\":0}"
      case Aeson.eitherDecode legacyJson :: Either String SessionTokenUsage of
        Right stu -> stuCriticCost stu `shouldBe` Nothing
        Left err -> expectationFailure ("Legacy SessionTokenUsage failed to decode: " <> err)

    it "refuses ChatGPT 3xx redirect while preserving reported token usage from the bounded body" $ do
      let redirectBody = Aeson.encode $ object
            [ "usage" .= object
                [ "input_tokens" .= (12 :: Int)
                , "output_tokens" .= (4 :: Int)
                , "total_tokens" .= (16 :: Int)
                , "cost" .= (0.005 :: Double)
                ]
            ]
          redirectReply = Reply 302 [("Location", "https://redirect.example.com/")] redirectBody
      withInferenceFixture [redirectReply] $ \fx -> do
        mgr <- newInferenceManager
        res <- sendLoopbackResponses mgr (fixtureBaseUrl fx) "chatgpt-test-token"
        res `shouldBe` Left ("ChatGPT (HTTP 302). ChatGPT redirected the request.", Just (TokenUsage 12 4 16 0 (Just 0.005)))

    it "advances tsCriticHistory atomically across TUI checkpoints, interrupts, and worker finish with zero duplicates" $ do
      let s0 = initialTuiState "primary-m" (Just 6)
          (sGoal, _) = activateGoal 0 "all checks pass" s0
          turn1Compacted = [UserMsg "Goal turn 1", AssistantMsg (Just "Compacted summary") []]
          turn1Uncompacted =
            [ UserMsg "Goal turn 1"
            , AssistantMsg (Just "Read file") [ToolCall "t1" "read_file" "{\"path\":\"a.txt\"}"]
            , ToolMsg "t1" "read_file" "FULL-UNCOMPACTED-TURN-1-EVIDENCE"
            , AssistantMsg (Just "Compacted summary") []
            ]
          (sCheckpointed, _) = updateTui (EvWorker 1 (WorkerCheckpoint turn1Compacted turn1Uncompacted)) sGoal
          (sTurn2Partial, _) = updateTui (EvWorker 1 (WorkerAgent (EvLLMResponse (Just "Turn 2 in progress") [] Nothing))) sCheckpointed
          (sCancelled, _) = updateTui (EvUserKey KeyEsc) sTurn2Partial
      tsConversation sCheckpointed `shouldBe` turn1Compacted
      tsCriticHistory sCheckpointed `shouldBe` turn1Uncompacted
      tsConversation sCancelled `shouldBe` (turn1Compacted ++ [AssistantMsg (Just "Turn 2 in progress") []])
      tsCriticHistory sCancelled `shouldBe` (turn1Uncompacted ++ [AssistantMsg (Just "Turn 2 in progress") []])
      length [ () | ToolMsg "t1" "read_file" _ <- tsCriticHistory sCancelled ] `shouldBe` 1

      let (sNext, _) = updateTui (EvSubmit "follow-up") sCancelled
          finalConv = tsConversation sCancelled ++ [UserMsg "follow-up", AssistantMsg (Just "Done") []]
          finalCritic = tsCriticHistory sCancelled ++ [UserMsg "follow-up", AssistantMsg (Just "Done") []]
          (sDone, _) = updateTui (EvWorker 2 (WorkerFinished (Just (finalConv, finalCritic)) (EvDone "Done"))) sNext
      tsConversation sDone `shouldBe` finalConv
      tsCriticHistory sDone `shouldBe` finalCritic
      length [ () | ToolMsg "t1" "read_file" _ <- tsCriticHistory sDone ] `shouldBe` 1

    it "isolates /goal evaluator evidence from pre-compaction Critic history while Critic still sees full uncompacted history" $ do
      let preCompactMarker = "PRE-COMPACT-CRITIC-ONLY-MARKER-88"
          preCompactUncompacted =
            [ SystemMsg "Sys"
            , UserMsg "Earlier work"
            , AssistantMsg (Just "Inspected early") [ToolCall "old_1" "read_file" "{\"path\":\"old.txt\"}"]
            , ToolMsg "old_1" "read_file" preCompactMarker
            , AssistantMsg (Just "Finished earlier work") []
            , UserMsg "Now achieve goal"
            ]
          postCompactConv =
            [ SystemMsg "Sys"
            , UserMsg "Now achieve goal"
            ]
          hasPreCompactMarker = any (\case ToolMsg _ _ body -> preCompactMarker `T.isInfixOf` body; _ -> False)
          cfg = AgentConfig "primary-m" (Just "Sys") (Just 6) Nothing Nothing
          env = emptyMockEnv
            { mockLLMSteps =
                [ \_ _ -> Right (AssistantResponse (Just "Ask critic") [ToolCall "c_goal" "critic" "{}"] Nothing)
                , \msgs _ ->
                    let sawCritique = any (\case ToolMsg "c_goal" "critic" body -> "CRITIC-SAW-PRECOMPACT" `T.isInfixOf` body; _ -> False) msgs
                    in Right (AssistantResponse (Just (if sawCritique then "Goal work done" else "Critic missed")) [] Nothing)
                ]
            , mockCriticResults =
                [ \_ transcript ->
                    if hasPreCompactMarker transcript
                      then CriticFeedback "CRITIC-SAW-PRECOMPACT" "openrouter" "m" Nothing
                      else CriticFeedback "CRITIC-MISSED" "openrouter" "m" Nothing
                ]
            , mockGoalEvaluations =
                [ \_ evalTranscript ->
                    if hasPreCompactMarker evalTranscript
                      then GoalEvaluation GoalImpossible "LEAKED-PRECOMPACT-INTO-GOAL-EVAL" Nothing
                      else GoalEvaluation GoalMet "CLEAN-GOAL-EVAL-TRANSCRIPT" Nothing
                ]
            }
          ((res, _, finalCritic, finalGoal, _), _) =
            runPure env (goalLoopFromWithHistory cfg allToolDefs (initialGoalState "goal ok") 4 postCompactConv preCompactUncompacted)
      res `shouldBe` AgentCompleted "Goal work done"
      gsLastVerdict finalGoal `shouldBe` Just GoalMet
      gsLastReason finalGoal `shouldBe` Just "CLEAN-GOAL-EVAL-TRANSCRIPT"
      hasPreCompactMarker finalCritic `shouldBe` True
      normalizedBaseUrlRoot (mustBaseUrl "https://example.com/v1/") `shouldBe` "https://example.com/v1"

    it "never duplicates active-turn items on fresh-session Esc or replacement submission even after /compact" $ do
      let s0 = initialTuiState "primary-m" (Just 6)
          (sRun, _) = updateTui (EvSubmit "fresh-turn-prompt") s0
          steps =
            [ EvLLMResponse (Just "fresh-step-1") [ToolCall "f1" "read_file" "{\"path\":\"a.txt\"}"] Nothing
            , EvToolCall "read_file" "{\"path\":\"a.txt\"}"
            , EvToolResult "read_file" (ToolSuccess "fresh-tool-1-output")
            , EvLLMResponse (Just "fresh-step-2") [ToolCall "f2" "read_file" "{\"path\":\"b.txt\"}"] Nothing
            , EvToolCall "read_file" "{\"path\":\"b.txt\"}"
            , EvToolResult "read_file" (ToolSuccess "fresh-tool-2-output")
            ]
          sMid = foldl (\st ev -> fst (updateTui (EvWorker 1 (WorkerAgent ev)) st)) sRun steps
          (sCompacted, _) = updateTui (EvSubmit "/compact") sMid
          (sEsc, _) = updateTui (EvUserKey KeyEsc) sCompacted
          (sReplaced, _) = updateTui (EvSubmit "replacement-fresh-prompt") sCompacted
          assertNoDuplicates hist = do
            length [ () | UserMsg "fresh-turn-prompt" <- hist ] `shouldBe` 1
            length [ () | AssistantMsg (Just "fresh-step-1") _ <- hist ] `shouldBe` 1
            length [ () | ToolMsg "f1" "read_file" "fresh-tool-1-output" <- hist ] `shouldBe` 1
            length [ () | AssistantMsg (Just "fresh-step-2") _ <- hist ] `shouldBe` 1
            length [ () | ToolMsg "f2" "read_file" "fresh-tool-2-output" <- hist ] `shouldBe` 1
      tsCriticHistory sCompacted `shouldBe` []
      assertNoDuplicates (tsCriticHistory sEsc)
      assertNoDuplicates (tsCriticHistory sReplaced)

    it "preserves full succeeded output when a running tool card is evicted by /compact before completing and then Esc interrupts" $ do
      let s0 = initialTuiState "primary-m" (Just 6)
          (sRun, _) = updateTui (EvSubmit "evicted-running-turn") s0
          preCompactSteps =
            [ EvLLMResponse (Just "calling-evicted-tool") [ToolCall "tc_ev" "read_file" "{\"path\":\"big.txt\"}"] Nothing
            , EvToolCall "read_file" "{\"path\":\"big.txt\"}"
            , EvInferenceRetry "retry notice 1"
            , EvInferenceRetry "retry notice 2"
            , EvInferenceRetry "retry notice 3"
            , EvInferenceRetry "retry notice 4"
            ]
          sRunning = foldl (\st ev -> fst (updateTui (EvWorker 1 (WorkerAgent ev)) st)) sRun preCompactSteps
          (sCompacted, _) = updateTui (EvSubmit "/compact") sRunning
          fullOutput = "FULL-EVICTED-TOOL-OUTPUT-" <> T.replicate 2500 "x" <> "-END"
          (sCompleted, _) = updateTui (EvWorker 1 (WorkerAgent (EvToolResult "read_file" (ToolSuccess fullOutput)))) sCompacted
          (sEsc, _) = updateTui (EvUserKey KeyEsc) sCompleted
      any (\case TiToolCard _ -> True; _ -> False) (transcriptItems (tsTranscript sCompacted)) `shouldBe` False
      any (\case ToolMsg "tc_ev" "read_file" body -> body == fullOutput; _ -> False) (tsCriticHistory sEsc) `shouldBe` True
      any (\case ToolOutcomeMsg ToolOutcomeCancelled "tc_ev" _ _ -> True; _ -> False) (tsCriticHistory sEsc) `shouldBe` False

    it "preserves full pre- and post-autocompact tool results on mid-run Esc without excerpt substitution" $ do
      let s0 = initialTuiState "primary-m" (Just 6)
          (sRun, _) = updateTui (EvSubmit "autocompact-interrupt-turn") s0
          preOutput = T.replicate 2000 "p" <> "FULL-PRE-AUTOCOMPACT-MARKER-777" <> T.replicate 2000 "q"
          postOutput = "POST-AUTOCOMPACT-OUTPUT-888"
          events =
            [ EvLLMResponse (Just "step-pre") [ToolCall "ac1" "read_file" "{\"path\":\"pre.txt\"}"] Nothing
            , EvToolCall "read_file" "{\"path\":\"pre.txt\"}"
            , EvToolResult "read_file" (ToolSuccess preOutput)
            , EvContextCompacted
            , EvLLMResponse (Just "step-post") [ToolCall "ac2" "read_file" "{\"path\":\"post.txt\"}"] Nothing
            , EvToolCall "read_file" "{\"path\":\"post.txt\"}"
            , EvToolResult "read_file" (ToolSuccess postOutput)
            ]
          sAfter = foldl (\st ev -> fst (updateTui (EvWorker 1 (WorkerAgent ev)) st)) sRun events
          (sEsc, _) = updateTui (EvUserKey KeyEsc) sAfter
      any (\case ToolMsg "ac1" "read_file" body -> body == preOutput; _ -> False) (tsCriticHistory sEsc) `shouldBe` True
      any (\case ToolMsg "ac2" "read_file" body -> body == postOutput; _ -> False) (tsCriticHistory sEsc) `shouldBe` True

    it "parses cost-only ChatGPT error bodies on HTTP 500 and counts them toward --max-budget-usd" $ do
      let costOnlyUsageBody = Aeson.encode $ object ["usage" .= object ["cost" .= (0.10 :: Double)]]
          topLevelCostBody = Aeson.encode $ object ["cost" .= (0.10 :: Double)]
          nestedResponseCostBody = Aeson.encode $ object ["response" .= object ["usage" .= object ["cost" .= (0.10 :: Double)]]]
          expectedUsage = Just (TokenUsage 0 0 0 0 (Just 0.10))
      parseErrorBodyUsage costOnlyUsageBody `shouldBe` expectedUsage
      parseErrorBodyUsage topLevelCostBody `shouldBe` expectedUsage
      parseErrorBodyUsage nestedResponseCostBody `shouldBe` expectedUsage

      withInferenceFixture [reply 500 costOnlyUsageBody] $ \fx -> do
        mgr <- newInferenceManager
        res <- sendLoopbackResponses mgr (fixtureBaseUrl fx) "chatgpt-test-token"
        case res of
          Left (err, mUsage) -> do
            err `shouldSatisfy` ("HTTP 500" `T.isInfixOf`)
            mUsage `shouldBe` expectedUsage
            let cfg = AgentConfig "primary-m" (Just "Sys") (Just 4) (Just 0.80) Nothing
                env = emptyMockEnv
                  { mockLLMSteps =
                      [ \_ _ -> Right (AssistantResponse Nothing
                          [ ToolCall "c1" "critic" "{}"
                          , ToolCall "c2" "critic" "{}"
                          ] (Just (TokenUsage 10 5 15 0 (Just 0.70))))
                      ]
                  , mockCriticResults =
                      [ \_ _ -> CriticRequestFailed err "chatgpt" "gpt-5" mUsage
                      , \_ _ -> CriticFeedback "must-not-run" "chatgpt" "gpt-5" Nothing
                      ]
                  }
                ((agentRes, hist, spent), finalEnv) = runPure env (agentLoop cfg allToolDefs [UserMsg "budget check"])
            case agentRes of
              AgentBudgetExceeded s lim -> do
                abs (s - 0.80) `shouldSatisfy` (< 1e-9)
                lim `shouldBe` 0.80
              other -> expectationFailure ("Expected AgentBudgetExceeded at $0.80, got " <> show other)
            abs (spent - 0.80) `shouldSatisfy` (< 1e-9)
            length [ () | EvCriticUsage "chatgpt" "gpt-5" u <- mockEvents finalEnv, tuCost u == Just 0.10 ] `shouldBe` 1
            any (\case ToolOutcomeMsg ToolOutcomeError "c2" "critic" body -> "Budget exceeded before Critic consultation" `T.isInfixOf` body; _ -> False) hist
              `shouldBe` True
          Right other -> expectationFailure ("Expected Left on ChatGPT HTTP 500, got " <> show other)

    it "isolates TUI tsModelCatalogs by endpoint and enforces newly discovered effort constraints on explicit Critic overrides" $
      withSandbox $ \ws -> do
        connA <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible "http://127.0.0.1:18081/v1" (Just "key-a"))
        connB <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible "http://127.0.0.1:18082/v1" (Just "key-b"))
        let modelA = ModelInfo "shared-m" Nothing (Just 800) (Just [EffortLow, EffortMedium])
            catalogA = loadedProviderModels [modelA] True (icEndpoint connA)
            stA = (initialTuiState "shared-m" Nothing)
              { tsProvider = InterfaceOpenAICompatible
              , tsModelCatalogs = Map.singleton InterfaceOpenAICompatible catalogA
              }
        envA0 <- newIOEnvWithPermissions defaultIOEnvPermissions connA "shared-m" ws False
        envB0 <- newIOEnvWithPermissions defaultIOEnvPermissions connB "shared-m" ws False
        rtIso <- newTuiRuntime envA0 "sys" defaultTuiRuntimeHooks
          { trhResolveTarget = Just $ \_ -> pure (Right envB0)
          }
        let stIso = stA { tsProviderCaps = providerCapabilities InterfaceOpenAICompatible }
        _ <- switchModel rtIso stIso (ModelTarget InterfaceOpenAICompatible "shared-m")
        envSwitchedB <- currentRuntimeEnv rtIso
        catSwitchedB <- readIOModelCatalog envSwitchedB
        lookupModelCatalog connB "shared-m" catSwitchedB
          `shouldBe` Nothing

        let explicitCriticPlan = CriticExplicitTarget connA "shared-m" (Just EffortHigh) EffortExplicit Nothing
            defaultedCriticPlan = CriticExplicitTarget connA "shared-m" (Just EffortHigh) EffortDefaulted Nothing
            inheritExplicitPlan = CriticInheritPrimary (Just "shared-m") (Just (Just EffortHigh))
            inheritDefaultedPlan = CriticInheritPrimary (Just "shared-m") Nothing
            discoveredCatalog = catalogEntriesFor connA [modelA]
        resolveLiveCriticWithCatalog discoveredCatalog explicitCriticPlan connA "shared-m" (Just EffortLow)
          `shouldBe` Left "Critic model shared-m does not support effort high."
        resolveLiveCriticWithCatalog discoveredCatalog inheritExplicitPlan connA "shared-m" (Just EffortLow)
          `shouldBe` Left "Critic model shared-m does not support effort high."
        fmap rcEffort (resolveLiveCriticWithCatalog discoveredCatalog defaultedCriticPlan connA "shared-m" (Just EffortLow))
          `shouldBe` Right Nothing
        fmap rcEffort (resolveLiveCriticWithCatalog discoveredCatalog inheritDefaultedPlan connA "shared-m" (Just EffortHigh))
          `shouldBe` Right Nothing

        validateCriticAgainstCatalog InterfaceOpenAICompatible connA "shared-m" explicitCriticPlan catalogA
          `shouldBe` Left "Critic model shared-m does not support effort high."
        validateCriticAgainstCatalog InterfaceOpenAICompatible connA "shared-m" defaultedCriticPlan catalogA
          `shouldBe` Right ()
        let envExplicitSynced = envA0 { ioCriticPlan = explicitCriticPlan }
        rtExplicit <- newTuiRuntime envExplicitSynced "sys" defaultTuiRuntimeHooks
        stAfterEffort <- changeEffort rtExplicit stIso (Just "low")
        let notices = [ n | TiNotice n <- transcriptItems (tsTranscript stAfterEffort) ]
        any ("Critic model shared-m does not support effort high." `T.isInfixOf`) notices `shouldBe` True
        criticRes <- interpConsultCritic (ioAlgebra envExplicitSynced) Nothing [UserMsg "check"]
        criticRes `shouldBe` CriticUnavailable "Critic model shared-m does not support effort high."

    it "never inherits canonical openrouter.ai disk cache limits for a custom OpenRouter Critic endpoint" $
      withSandbox $ \ws -> do
        let cacheDir = ws </> "or-cache"
            sentinel = "CUSTOM-OPENROUTER-UNTRUNCATED-SENTINEL-" <> T.replicate 2500 "z"
            transcript = [UserMsg sentinel, UserMsg "RECENT-TAIL"]
        writeWorkspaceFile ws "or-cache/.keep" ""
        saveOpenRouterModelsCache (cacheDir </> "openrouter-models.json") (Map.singleton "custom/critic-m" 300)
        bracket
          (lookupEnv "HACH_CACHE_DIR" <* setEnv "HACH_CACHE_DIR" cacheDir)
          (maybe (unsetEnv "HACH_CACHE_DIR") (setEnv "HACH_CACHE_DIR")) $ \_ ->
          withInferenceFixture [completion "saw full transcript"] $ \fx -> do
            conn <- either fail pure (mkInferenceConnection InterfaceOpenRouter (fixtureBaseUrl fx) (Just "or-custom-key"))
            env0 <- newIOEnvWithPermissions defaultIOEnvPermissions conn "custom/critic-m" ws False
            let env = env0 { ioCriticPlan = CriticExplicitTarget conn "custom/critic-m" Nothing EffortDefaulted Nothing }
            res <- interpConsultCritic (ioAlgebra env) Nothing transcript
            case res of
              CriticFeedback "saw full transcript" "openrouter" "custom/critic-m" _ -> pure ()
              other -> expectationFailure ("Expected CriticFeedback, got " <> show other)
            reqs <- fixtureRequests fx
            case reqs of
              [req] ->
                case requestJson req >>= jsonAt ["messages"] of
                  Just (Aeson.Array arr) -> do
                    let userText = T.concat
                          [ c
                          | Aeson.Object m <- V.toList arr
                          , KM.lookup "role" m == Just (Aeson.String "user")
                          , Just (Aeson.String c) <- [KM.lookup "content" m]
                          ]
                    userText `shouldSatisfy` ("CUSTOM-OPENROUTER-UNTRUNCATED-SENTINEL-" `T.isInfixOf`)
                  _ -> expectationFailure "Expected messages array in Critic request"
              _ -> expectationFailure ("Expected 1 request, got " <> show (length reqs))

    it "preserves exact per-assistant-message boundaries across consecutive textless tool-call turns on Esc" $ do
      let callA = ToolCall "idA" "read_file" "{\"path\":\"a.txt\"}"
          callB = ToolCall "idB" "read_file" "{\"path\":\"b.txt\"}"
          s0 = initialTuiState "primary-m" (Just 6)
          (sRun, _) = updateTui (EvSubmit "inspect a and b") s0
          steps =
            [ EvLLMResponse Nothing [callA] Nothing
            , EvToolCall "read_file" "{\"path\":\"a.txt\"}"
            , EvToolResult "read_file" (ToolSuccess "outA")
            , EvLLMResponse Nothing [callB] Nothing
            , EvToolCall "read_file" "{\"path\":\"b.txt\"}"
            ]
          sMid = foldl (\st ev -> fst (updateTui (EvWorker 1 (WorkerAgent ev)) st)) sRun steps
          (sEsc, _) = updateTui (EvUserKey KeyEsc) sMid
      tsCriticHistory sEsc `shouldBe`
        [ UserMsg "inspect a and b"
        , AssistantMsg Nothing [callA]
        , ToolMsg "idA" "read_file" "outA"
        , AssistantMsg Nothing [callB]
        , ToolOutcomeMsg ToolOutcomeCancelled "idB" "read_file" "Tool execution cancelled by user."
        ]

    it "preserves interrupted prompt after an immediate post-goal-checkpoint Esc so next submission's Critic sees it" $
      withSandbox $ \ws -> do
        let interruptedPrompt = "INTERRUPTED-GOAL-PROMPT-SENTINEL-42"
            s0 = initialTuiState "primary-m" (Just 6)
            (sGoal, _) = activateGoal 0 interruptedPrompt s0
            ckptConv = [SystemMsg "Sys", UserMsg ("Goal: " <> interruptedPrompt)]
            ckptCritic = [SystemMsg "Sys", UserMsg ("Goal: " <> interruptedPrompt)]
            (sCkpt, _) = updateTui (EvWorker 1 (WorkerCheckpoint ckptConv ckptCritic)) sGoal
            (sEsc, _) = updateTui (EvUserKey KeyEsc) sCkpt
            (sNext, _) = updateTui (EvSubmit "Follow-up prompt asking critic") sEsc
        any (\case UserMsg t -> interruptedPrompt `T.isInfixOf` t; _ -> False) (tsCriticHistory sEsc)
          `shouldBe` True
        seenTranscriptRef <- newIORef ([] :: [Message])
        resultRef <- newIORef Nothing
        turnRef <- newIORef (0 :: Int)
        conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible "http://127.0.0.1:9/v1" Nothing)
        env0 <- newIOEnvWithPermissions defaultIOEnvPermissions conn "primary-m" ws False
        let alg = (ioAlgebra env0)
              { interpPrompt = \_ _ -> do
                  t <- atomicModifyIORef' turnRef (\n -> (n + 1, n))
                  pure $ Right $
                    if t == 0
                      then AssistantResponse Nothing [ToolCall "c_after_esc" "critic" "{}"] Nothing
                      else AssistantResponse (Just "Follow-up done") [] Nothing
              , interpConsultCritic = \_ transcript -> do
                  writeIORef seenTranscriptRef transcript
                  pure (CriticFeedback "saw interrupted prompt" "openai-compatible" "primary-m" Nothing)
              }
            cfg = AgentConfig "primary-m" (Just "Sys") (Just 4) Nothing Nothing
        runAgentWorkerWithCriticHistory StandardTools alg cfg "Follow-up prompt asking critic"
          (tsConversation sNext) (tsCriticHistory sNext)
          (\mHists ev -> writeIORef resultRef (Just (mHists, ev)))
        Just (_, terminalEv) <- readIORef resultRef
        terminalEv `shouldBe` EvDone "Follow-up done"
        seenTranscript <- readIORef seenTranscriptRef
        any (\case UserMsg t -> interruptedPrompt `T.isInfixOf` t; _ -> False) seenTranscript
          `shouldBe` True

    it "parses tokens and total_cost independently on ChatGPT HTTP 500, incomplete, and rejected SSE events and enforces --max-budget-usd" $ do
      let mixedUsageObj = object
            [ "input_tokens" .= (10 :: Int)
            , "output_tokens" .= (5 :: Int)
            , "total_cost" .= (0.10 :: Double)
            ]
          http500Body = Aeson.encode $ object
            [ "error" .= object ["code" .= ("server_error" :: Text), "message" .= ("boom" :: Text)]
            , "usage" .= mixedUsageObj
            ]
          expectedUsage = Just (TokenUsage 10 5 15 0 (Just 0.10))
      parseErrorBodyUsage http500Body `shouldBe` expectedUsage

      let feedChunks chunks = do
            ref <- newIORef chunks
            pure $ atomicModifyIORef' ref $ \case
              [] -> ([], BS.empty)
              c : cs -> (cs, c)
          incompleteEvent = Aeson.encode $ object
            [ "type" .= ("response.incomplete" :: Text)
            , "response" .= object
                [ "incomplete_details" .= object ["reason" .= ("max_output_tokens" :: Text)]
                , "usage" .= mixedUsageObj
                ]
            ]
          rejectedEvent = Aeson.encode $ object
            [ "type" .= ("response.completed" :: Text)
            , "response" .= object
                [ "status" .= ("completed" :: Text)
                , "output" .=
                    [ object
                        [ "type" .= ("message" :: Text)
                        , "role" .= ("assistant" :: Text)
                        , "content" .= [object ["type" .= ("refusal" :: Text), "refusal" .= ("no" :: Text)]]
                        ]
                    ]
                , "usage" .= mixedUsageObj
                ]
            ]
      incompleteReader <- feedChunks ["data: " <> LBS.toStrict incompleteEvent <> "\n\n"]
      incompleteRes <- readResponsesStream incompleteReader
      incompleteRes `shouldBe` Left ("ChatGPT stopped at its output token limit.", expectedUsage)

      rejectedReader <- feedChunks ["data: " <> LBS.toStrict rejectedEvent <> "\n\n"]
      rejectedRes <- readResponsesStream rejectedReader
      rejectedRes `shouldBe` Left ("ChatGPT declined the request.", expectedUsage)

      withInferenceFixture [reply 500 http500Body] $ \fx -> do
        mgr <- newInferenceManager
        res <- sendLoopbackResponses mgr (fixtureBaseUrl fx) "chatgpt-test-token"
        case res of
          Left (err, mUsage) -> do
            mUsage `shouldBe` expectedUsage
            let cfg = AgentConfig "primary-m" (Just "Sys") (Just 4) (Just 0.80) Nothing
                env = emptyMockEnv
                  { mockLLMSteps =
                      [ \_ _ -> Right (AssistantResponse Nothing
                          [ ToolCall "c1" "critic" "{}"
                          , ToolCall "c2" "critic" "{}"
                          ] (Just (TokenUsage 10 5 15 0 (Just 0.70))))
                      ]
                  , mockCriticResults =
                      [ \_ _ -> CriticRequestFailed err "chatgpt" "gpt-5" mUsage
                      , \_ _ -> CriticFeedback "must-not-run" "chatgpt" "gpt-5" Nothing
                      ]
                  }
                ((agentRes, hist, spent), _) = runPure env (agentLoop cfg allToolDefs [UserMsg "mixed total_cost budget"])
            case agentRes of
              AgentBudgetExceeded s lim -> do
                abs (s - 0.80) `shouldSatisfy` (< 1e-9)
                lim `shouldBe` 0.80
              other -> expectationFailure ("Expected AgentBudgetExceeded at $0.80, got " <> show other)
            abs (spent - 0.80) `shouldSatisfy` (< 1e-9)
            any (\case ToolOutcomeMsg ToolOutcomeError "c2" "critic" body -> "Budget exceeded before Critic consultation" `T.isInfixOf` body; _ -> False) hist
              `shouldBe` True
          Right other -> expectationFailure ("Expected Left on HTTP 500, got " <> show other)

    it "replaces per-endpoint catalog entries atomically and fails closed when a ChatGPT refresh removes a pinned Critic model" $
      withSandbox $ \ws -> do
        chatGptConn <- either fail pure (mkInferenceConnection InterfaceChatGPT openAIBaseUrl Nothing)
        otherConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible "http://127.0.0.1:19999/v1" (Just "k"))
        let oldModel = ModelInfo "gpt-5-retired" Nothing Nothing (Just [EffortLow, EffortMedium])
            newModel = ModelInfo "gpt-5-current" Nothing Nothing (Just [EffortLow, EffortMedium])
            otherModel = ModelInfo "other-m" Nothing (Just 8192) (Just [EffortLow])
            initialCatalog = Map.union
              (catalogEntriesFor chatGptConn [oldModel, newModel])
              (catalogEntriesFor otherConn [otherModel])
            refreshedCatalog = replaceEndpointCatalog InterfaceChatGPT (icEndpoint chatGptConn) [newModel] initialCatalog
            refreshedProviderModels = loadedProviderModels [newModel] False (icEndpoint chatGptConn)
            pinnedExplicit = CriticExplicitTarget chatGptConn "gpt-5-retired" (Just EffortLow) EffortExplicit Nothing
            pinnedOverride = CriticInheritPrimary (Just "gpt-5-retired") Nothing

        lookupModelCatalog chatGptConn "gpt-5-retired" refreshedCatalog `shouldBe` Nothing
        lookupModelCatalog chatGptConn "gpt-5-current" refreshedCatalog `shouldBe` Just newModel
        lookupModelCatalog otherConn "other-m" refreshedCatalog `shouldBe` Just otherModel

        resolveLiveCriticWithCatalog refreshedCatalog pinnedExplicit chatGptConn "gpt-5-current" (Just EffortLow)
          `shouldBe` Left "Critic model gpt-5-retired is no longer available for this ChatGPT plan."
        resolveLiveCriticWithCatalog refreshedCatalog pinnedOverride chatGptConn "gpt-5-current" (Just EffortLow)
          `shouldBe` Left "Critic model gpt-5-retired is no longer available for this ChatGPT plan."
        validateCriticAgainstCatalog InterfaceChatGPT chatGptConn "gpt-5-current" pinnedExplicit refreshedProviderModels
          `shouldBe` Left "Critic model gpt-5-retired is no longer available for this ChatGPT plan."

        env0 <- newIOEnvWithPermissions defaultIOEnvPermissions chatGptConn "gpt-5-current" ws False
        writeIORef (ioModelCatalogRef env0) initialCatalog
        let envSynced = env0 { ioCriticPlan = pinnedExplicit }
        rtChatSync <- newTuiRuntime envSynced "sys" defaultTuiRuntimeHooks
        _ <- applyDiscoveredEvent rtChatSync (initialTuiState "gpt-5-current" Nothing)
          (EvProviderModels 0 InterfaceChatGPT refreshedProviderModels)
        interpConsultCritic (ioAlgebra envSynced) Nothing [UserMsg "check"]
          `shouldReturn` CriticUnavailable "Critic model gpt-5-retired is no longer available for this ChatGPT plan."

    it "prefers explicit OPENROUTER_API_KEY over saved key on canonical and custom URLs and never sends saved key to custom URL" $ do
      let customFlags = noCriticFlags
            { criticFlagProvider = Just "openrouter"
            , criticFlagModel = Just "openai/gpt-5"
            , criticFlagBaseUrl = Just "https://proxy.example.com/v1"
            }
          canonFlags = noCriticFlags
            { criticFlagProvider = Just "openrouter"
            , criticFlagModel = Just "openai/gpt-5"
            }
          procEnv = Map.singleton "OPENROUTER_API_KEY" "or-explicit-proc"
          dotEnv = Map.singleton "OPENROUTER_API_KEY" "or-explicit-dot"
      case resolveCriticConfig canonFlags InterfaceOpenAICompatible trustedPrimary "m" Nothing procEnv dotEnv defaultSettings defaultSettings (Just "or-saved-login") of
        Right (CriticStartupPlan (CriticExplicitTarget conn _ _ _ _)) ->
          icApiKey conn `shouldBe` Just "or-explicit-proc"
        other -> expectationFailure ("Expected explicit proc key to win on canonical URL, got " <> show other)
      case resolveCriticConfig customFlags InterfaceOpenAICompatible trustedPrimary "m" Nothing procEnv Map.empty defaultSettings defaultSettings (Just "or-saved-login") of
        Right (CriticStartupPlan (CriticExplicitTarget conn _ _ _ _)) ->
          icApiKey conn `shouldBe` Just "or-explicit-proc"
        other -> expectationFailure ("Expected explicit proc key to win on custom URL, got " <> show other)
      resolveCriticConfig customFlags InterfaceOpenAICompatible trustedPrimary "m" Nothing Map.empty Map.empty defaultSettings defaultSettings (Just "or-saved-login")
        `shouldSatisfy` isLeft

    it "fails closed on empty ChatGPT catalog refresh and never resurrects retired models across /model provider switches" $
      withSandbox $ \ws -> do
        chatGptConn <- either fail pure (mkInferenceConnection InterfaceChatGPT openAIBaseUrl Nothing)
        orConn <- either fail pure (mkInferenceConnection InterfaceOpenRouter openRouterBaseUrl (Just "or-key"))
        let m1 = ModelInfo "gpt-5-retired" Nothing Nothing (Just [EffortLow, EffortMedium])
            launchCatalog = catalogEntriesFor chatGptConn [m1]
            emptyChatGptModels = loadedProviderModels [] False (icEndpoint chatGptConn)
            pinnedChatGpt = CriticExplicitTarget chatGptConn "gpt-5-retired" (Just EffortLow) EffortExplicit Nothing
            inheritChatGpt = CriticInheritPrimary (Just "gpt-5-retired") Nothing

        envLaunch <- newIOEnvWithPermissions defaultIOEnvPermissions chatGptConn "gpt-5-retired" ws False
        replaceIOModelCatalog envLaunch InterfaceChatGPT (icEndpoint chatGptConn) [m1]
        let envAtLaunch = envLaunch { ioCriticPlan = pinnedChatGpt }
            inFlightWorkerEnv = envAtLaunch { ioSessionId = "worker-in-flight" }
        envOrStale <- newIOEnvWithPermissions defaultIOEnvPermissions orConn "openrouter/model" ws False
        writeIORef (ioModelCatalogRef envOrStale) launchCatalog
        let staleNewEnv = envOrStale { ioCriticPlan = pinnedChatGpt }
        rtEmptyChat <- newTuiRuntime envAtLaunch "sys" defaultTuiRuntimeHooks
          { trhChatGPTModels = pure (Right [])
          , trhResolveTarget = Just $ \(ModelTarget targetIface _) ->
              pure $ Right $ case targetIface of
                InterfaceOpenRouter -> staleNewEnv
                _ -> envAtLaunch
          }
        stOnChatGpt <- applyDiscoveredEvent rtEmptyChat
          (initialTuiState "gpt-5-retired" Nothing) { tsProvider = InterfaceChatGPT, tsProviderCaps = providerCapabilities InterfaceChatGPT }
          (EvProviderModels 0 InterfaceChatGPT emptyChatGptModels)
        catAfterEmpty <- readIOModelCatalog envAtLaunch
        endpointCatalogLoaded chatGptConn catAfterEmpty `shouldBe` True
        lookupModelCatalog chatGptConn "gpt-5-retired" catAfterEmpty `shouldBe` Nothing

        interpConsultCritic (ioAlgebra inFlightWorkerEnv) Nothing [UserMsg "check in-flight worker"]
          `shouldReturn` CriticUnavailable "Critic model gpt-5-retired is no longer available for this ChatGPT plan."

        resolveLiveCriticWithCatalog catAfterEmpty pinnedChatGpt chatGptConn "gpt-5-retired" (Just EffortLow)
          `shouldBe` Left "Critic model gpt-5-retired is no longer available for this ChatGPT plan."
        resolveLiveCriticWithCatalog catAfterEmpty inheritChatGpt chatGptConn "gpt-5-retired" (Just EffortLow)
          `shouldBe` Left "Critic model gpt-5-retired is no longer available for this ChatGPT plan."
        validateCriticAgainstCatalog InterfaceChatGPT chatGptConn "gpt-5-retired" pinnedChatGpt emptyChatGptModels
          `shouldBe` Left "Critic model gpt-5-retired is no longer available for this ChatGPT plan."
        validateCriticAgainstCatalog InterfaceChatGPT chatGptConn "gpt-5-retired" (CriticInheritPrimary Nothing Nothing) emptyChatGptModels
          `shouldBe` Left "Critic model gpt-5-retired is no longer available for this ChatGPT plan."

        stOnOpenRouter <- switchModel rtEmptyChat stOnChatGpt (ModelTarget InterfaceOpenRouter "openrouter/model")
        envOnOpenRouter <- currentRuntimeEnv rtEmptyChat
        catOnOpenRouter <- readIOModelCatalog envOnOpenRouter
        endpointCatalogLoaded chatGptConn catOnOpenRouter `shouldBe` True
        lookupModelCatalog chatGptConn "gpt-5-retired" catOnOpenRouter `shouldBe` Nothing
        interpConsultCritic (ioAlgebra envOnOpenRouter) Nothing [UserMsg "check"]
          `shouldReturn` CriticUnavailable "Critic model gpt-5-retired is no longer available for this ChatGPT plan."

        _ <- switchModel rtEmptyChat stOnOpenRouter (ModelTarget InterfaceChatGPT "gpt-5-retired")
        envBackToChatGpt <- currentRuntimeEnv rtEmptyChat
        catBackToChatGpt <- readIOModelCatalog envBackToChatGpt
        lookupModelCatalog chatGptConn "gpt-5-retired" catBackToChatGpt `shouldBe` Nothing
        interpConsultCritic (ioAlgebra envBackToChatGpt) Nothing [UserMsg "check again"]
          `shouldReturn` CriticUnavailable "Critic model gpt-5-retired is no longer available for this ChatGPT plan."

    it "preserves existing endpoint metadata when HTTP catalog discovery fails" $
      withSandbox $ \ws -> do
        withInferenceFixture [reply 500 "{\"error\":\"internal\"}"] $ \fx -> do
          conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx) (Just "k-fail"))
          let m1 = ModelInfo "m1" Nothing (Just 8192) (Just [EffortLow])
              loadedCatalog = loadedProviderModels [m1] True (icEndpoint conn)
              initialCatalog = catalogEntriesFor conn [m1]
              explicitHigh = CriticExplicitTarget conn "m1" (Just EffortHigh) EffortExplicit Nothing
          env0 <- newIOEnvWithPermissions defaultIOEnvPermissions conn "m1" ws False
          writeIORef (ioModelCatalogRef env0) initialCatalog
          let envLoaded = env0 { ioCriticPlan = explicitHigh }
              stLoaded = (initialTuiState "m1" Nothing)
                { tsProvider = InterfaceOpenAICompatible
                , tsProviderCaps = providerCapabilities InterfaceOpenAICompatible
                , tsModelCatalogs = Map.singleton InterfaceOpenAICompatible loadedCatalog
                }

          failedDiscovery <- fetchHttpModelsCatalog (ioManager envLoaded) (ioConnection envLoaded)
          failedDiscovery `shouldBe` CatalogUnavailable
          let unloaded = unloadedProviderModels True (icEndpoint conn)
          rtPreserve <- newTuiRuntime envLoaded "sys" defaultTuiRuntimeHooks
          stAfterFail <- applyDiscoveredEvent rtPreserve stLoaded
            (EvProviderModels 0 InterfaceOpenAICompatible unloaded)
          catAfterSync <- readIOModelCatalog envLoaded
          Map.lookup InterfaceOpenAICompatible (tsModelCatalogs stAfterFail) `shouldBe` Just loadedCatalog
          lookupModelCatalog conn "m1" catAfterSync `shouldBe` Just m1

          stAfterSwitch <- switchModel rtPreserve stAfterFail (ModelTarget InterfaceOpenAICompatible "m1")
          let switchNotices = [ n | TiNotice n <- transcriptItems (tsTranscript stAfterSwitch) ]
          any ("Critic model m1 does not support effort high." `T.isInfixOf`) switchNotices `shouldBe` True
          envAfterSwitch <- currentRuntimeEnv rtPreserve
          catAfterSwitch <- readIOModelCatalog envAfterSwitch
          lookupModelCatalog conn "m1" catAfterSwitch `shouldBe` Just m1
          resolveLiveCriticWithCatalog catAfterSwitch explicitHigh conn "m1" (Just EffortLow)
            `shouldBe` Left "Critic model m1 does not support effort high."

    it "parses mixed-alias cost fields (malformed cost with valid total_cost) for both ChatGPT and OpenRouter" $
      withSandbox $ \ws -> do
        let mixedPayload = Aeson.encode $ object
              [ "usage" .= object
                  [ "input_tokens" .= (10 :: Int)
                  , "output_tokens" .= (5 :: Int)
                  , "cost" .= ("unknown" :: Text)
                  , "total_cost" .= (0.10 :: Double)
                  ]
              ]
            expectedUsage = Just (TokenUsage 10 5 15 0 (Just 0.10))
        parseErrorBodyUsage mixedPayload `shouldBe` expectedUsage

        let orCompletionPayload = Aeson.encode $ object
              [ "choices" .=
                  [ object
                      [ "message" .= object ["role" .= ("assistant" :: Text), "content" .= ("or review" :: Text)]
                      , "finish_reason" .= ("stop" :: Text)
                      ]
                  ]
              , "usage" .= object
                  [ "input_tokens" .= (10 :: Int)
                  , "output_tokens" .= (5 :: Int)
                  , "cost" .= ("unknown" :: Text)
                  , "total_cost" .= (0.10 :: Double)
                  ]
              ]
            orRootMixedPayload = Aeson.encode $ object
              [ "choices" .=
                  [ object
                      [ "message" .= object ["role" .= ("assistant" :: Text), "content" .= ("root review" :: Text)]
                      , "finish_reason" .= ("stop" :: Text)
                      ]
                  ]
              , "cost" .= ("unknown" :: Text)
              , "total_cost" .= (0.10 :: Double)
              ]
            orStandaloneMixedPayload = Aeson.encode $ object
              [ "content" .= ("standalone review" :: Text)
              , "cost" .= ("unknown" :: Text)
              , "total_cost" .= (0.10 :: Double)
              ]
        fmap respUsage (parseCompletion InterfaceOpenRouter orCompletionPayload) `shouldBe` Right expectedUsage
        fmap respUsage (parseCompletion InterfaceOpenRouter orRootMixedPayload) `shouldBe` Right (Just (TokenUsage 0 0 0 0 (Just 0.10)))
        fmap respUsage (parseCompletion InterfaceOpenRouter orStandaloneMixedPayload) `shouldBe` Right (Just (TokenUsage 0 0 0 0 (Just 0.10)))

        withInferenceFixture [reply 500 mixedPayload] $ \cgFx -> do
          mgr <- newInferenceManager
          res <- sendLoopbackResponses mgr (fixtureBaseUrl cgFx) "chatgpt-test-token"
          case res of
            Left (_, mUsage) -> mUsage `shouldBe` expectedUsage
            Right other -> expectationFailure ("Expected Left on ChatGPT HTTP 500, got " <> show other)

        withInferenceFixture [reply 200 orCompletionPayload] $ \orFx -> do
          orConn <- either fail pure (mkInferenceConnection InterfaceOpenRouter (fixtureBaseUrl orFx) (Just "or-key"))
          env0 <- newIOEnvWithPermissions defaultIOEnvPermissions orConn "openrouter/critic" ws False
          let env = env0 { ioCriticPlan = CriticExplicitTarget orConn "openrouter/critic" Nothing EffortDefaulted Nothing }
          res <- interpConsultCritic (ioAlgebra env) Nothing [UserMsg "check billing"]
          res `shouldBe` CriticFeedback "or review" "openrouter" "openrouter/critic" expectedUsage

    it "recovers usage on non-stream 2xx ChatGPT JSON errors and malformed SSE events with top-level usage" $ do
      let usageObj = object
            [ "input_tokens" .= (10 :: Int)
            , "output_tokens" .= (5 :: Int)
            , "cost" .= ("unknown" :: Text)
            , "total_cost" .= (0.10 :: Double)
            ]
          expectedUsage = Just (TokenUsage 10 5 15 0 (Just 0.10))
          json200Body = Aeson.encode $ object
            [ "error" .= object ["message" .= ("not a stream" :: Text)]
            , "usage" .= usageObj
            ]
      withInferenceFixture [Reply 200 [("Content-Type", "application/json")] json200Body] $ \fx -> do
        mgr <- newInferenceManager
        res <- sendLoopbackResponses mgr (fixtureBaseUrl fx) "chatgpt-test-token"
        res `shouldBe` Left ("ChatGPT did not return an event stream.", expectedUsage)

      let feedEvent evVal = do
            ref <- newIORef ["data: " <> LBS.toStrict (Aeson.encode evVal) <> "\n\n"]
            let reader = atomicModifyIORef' ref $ \case
                  [] -> ([], BS.empty)
                  c : cs -> (cs, c)
            readResponsesStream reader
          malformedCompletedMissing = object ["type" .= ("response.completed" :: Text), "usage" .= usageObj]
          malformedCompletedBadResp = object ["type" .= ("response.completed" :: Text), "response" .= ("not-an-object" :: Text), "usage" .= usageObj]
          malformedIncompleteMissing = object ["type" .= ("response.incomplete" :: Text), "usage" .= usageObj]
          malformedMissingType = object ["usage" .= usageObj]
      forM_ [malformedCompletedMissing, malformedCompletedBadResp, malformedIncompleteMissing, malformedMissingType] $ \ev ->
        feedEvent ev `shouldReturn` Left ("ChatGPT sent an invalid response event.", expectedUsage)

    it "fails closed before HTTP dispatch when Critic prompt budget is undersized" $ do
      withInferenceFixture [completion "must never be called"] $ \fx -> do
        conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx) (Just "k-budget"))
        mgr <- newInferenceManager
        let resolved = ResolvedCritic conn "critic-m" Nothing Nothing
        resNoFocus <- consultCriticWithTimeout 10 mgr resolved 50 Nothing [UserMsg "hello"]
        resNoFocus `shouldBe` CriticRequestFailed "Critic context budget is too small for prompt framing." "openai-compatible" "critic-m" Nothing

        let focusMin = minimumCriticPromptBudget (Just "check edge cases")
        resWithFocus <- consultCriticWithTimeout 10 mgr resolved (focusMin - 1) (Just "check edge cases") [UserMsg "hello"]
        resWithFocus `shouldBe` CriticRequestFailed "Critic context budget is too small for prompt framing." "openai-compatible" "critic-m" Nothing

        fixtureRequests fx `shouldReturn` []

        case buildCriticPromptChecked (Just "check edge cases") focusMin [UserMsg "hello"] of
          Right prompt -> goalLength prompt `shouldSatisfy` (<= focusMin)
          Left err -> expectationFailure ("Expected exact minimum budget to succeed, got " <> T.unpack err)

    it "binds same-provider explicit Critic targets using pre-clamp configuredEffort when primary discovery suppresses effort" $ do
      let flagsOmitted = noCriticFlags { criticFlagProvider = Just "openrouter" }
          flagsModelB = noCriticFlags { criticFlagProvider = Just "openrouter", criticFlagModel = Just "openrouter/model-b" }
          procEnv = Map.singleton "OPENROUTER_API_KEY" "or-key"
          configuredEffort = Just EffortMedium
      case resolveCriticConfig flagsOmitted InterfaceOpenRouter trustedPrimary "" configuredEffort procEnv Map.empty defaultSettings defaultSettings Nothing of
        Right startup@(CriticSameProviderPrimaryModel conn Nothing) -> do
          icInterface conn `shouldBe` InterfaceOpenRouter
          bindPrimaryStartupCritic InterfaceOpenRouter "discovered/model-a" configuredEffort startup
            `shouldBe` BoundCriticPlan (CriticExplicitTarget conn "discovered/model-a" (Just EffortMedium) EffortDefaulted Nothing)
        other -> expectationFailure ("Expected CriticSameProviderPrimaryModel, got " <> show other)
      case resolveCriticConfig flagsModelB InterfaceOpenRouter trustedPrimary "" configuredEffort procEnv Map.empty defaultSettings defaultSettings Nothing of
        Right startup@(CriticStartupPlan (CriticExplicitTarget conn "openrouter/model-b" (Just EffortMedium) EffortDefaulted Nothing)) -> do
          bindPrimaryStartupCritic InterfaceOpenRouter "discovered/model-a" configuredEffort startup
            `shouldBe` BoundCriticPlan (CriticExplicitTarget conn "openrouter/model-b" (Just EffortMedium) EffortDefaulted Nothing)
          let catalogAOnlyLow = Map.union
                (catalogEntriesFor conn [ModelInfo "discovered/model-a" Nothing Nothing (Just [EffortLow]), ModelInfo "openrouter/model-b" Nothing Nothing (Just [EffortLow, EffortMedium])])
                Map.empty
          fmap rcEffort (resolveLiveCriticWithCatalog catalogAOnlyLow (CriticExplicitTarget conn "openrouter/model-b" (Just EffortMedium) EffortDefaulted Nothing) conn "discovered/model-a" Nothing)
            `shouldBe` Right (Just EffortMedium)
        other -> expectationFailure ("Expected CriticStartupPlan for model-b, got " <> show other)

    it "reverts hook-denied prompts out of Critic history on consecutive ordinary and /goal runs while preserving Esc-interrupted prompts" $ do
      let denyFirst HookUserPromptSubmit payload
            | "TOP-SECRET-DENIED" `T.isInfixOf` payload =
                defaultHookResult { hrDecision = Just (PermDeny "secret blocked") }
          denyFirst _ _ = defaultHookResult
          cfg = AgentConfig "primary-m" (Just "Sys") (Just 6) Nothing Nothing
          seenOrdinary = [UserMsg "Prior allowed prompt", AssistantMsg (Just "Prior answer") []]
          deniedSubmission = seenOrdinary ++ [UserMsg "TOP-SECRET-DENIED ordinary"]

      let envDeny1 = emptyMockEnv { mockHooks = denyFirst }
          ((res1, comp1, uncomp1), _) =
            runPure envDeny1 (agentLoopWithHistory cfg allToolDefs deniedSubmission deniedSubmission)
      res1 `shouldBe` AgentFailed "Prompt blocked by user_prompt_submit hook: secret blocked"
      comp1 `shouldBe` seenOrdinary
      uncomp1 `shouldBe` seenOrdinary

      let acceptedComp2 = comp1 ++ [UserMsg "Allowed follow-up ordinary"]
          acceptedUncomp2 = uncomp1 ++ [UserMsg "Allowed follow-up ordinary"]
          envAccept2 = emptyMockEnv
            { mockHooks = denyFirst
            , mockLLMSteps =
                [ \_ _ -> Right (AssistantResponse Nothing [ToolCall "c1" "critic" "{}"] Nothing)
                , \_ _ -> Right (AssistantResponse (Just "Reviewed.") [] Nothing)
                ]
            , mockCriticResults =
                [ \_ hist ->
                    let rendered = renderTranscriptForReview 10000 hist
                    in if "TOP-SECRET-DENIED" `T.isInfixOf` rendered
                         then CriticFeedback ("LEAKED:" <> rendered) "openrouter" "m" Nothing
                         else CriticFeedback "CLEAN" "openrouter" "m" Nothing
                ]
            }
          ((res2, hist2, _), _) =
            runPure envAccept2 (agentLoopWithHistory cfg allToolDefs acceptedComp2 acceptedUncomp2)
      res2 `shouldBe` AgentCompleted "Reviewed."
      any (\case ToolMsg "c1" "critic" out -> "CLEAN" `T.isInfixOf` out && not ("LEAKED" `T.isInfixOf` out); _ -> False) hist2
        `shouldBe` True

      let goalState = initialGoalState "tests pass"
          deniedGoal = seenOrdinary ++ [UserMsg "TOP-SECRET-DENIED goal"]
          ((gRes1, gComp1, gUncomp1, _, _), _) =
            runPure envDeny1 (goalLoopFromWithHistory cfg allToolDefs goalState 4 deniedGoal deniedGoal)
      gRes1 `shouldBe` AgentFailed "Prompt blocked by user_prompt_submit hook: secret blocked"
      gComp1 `shouldBe` seenOrdinary
      gUncomp1 `shouldBe` seenOrdinary

      let acceptedGoalComp2 = gComp1 ++ [UserMsg "Allowed follow-up goal"]
          acceptedGoalUncomp2 = gUncomp1 ++ [UserMsg "Allowed follow-up goal"]
          envGoalAccept2 = envAccept2
            { mockGoalEvaluations = [\_ _ -> GoalEvaluation GoalMet "Done." Nothing]
            }
          ((gRes2, gHist2, _, _, _), _) =
            runPure envGoalAccept2 (goalLoopFromWithHistory cfg allToolDefs goalState 4 acceptedGoalComp2 acceptedGoalUncomp2)
      gRes2 `shouldBe` AgentCompleted "Reviewed."
      any (\case ToolMsg "c1" "critic" out -> "CLEAN" `T.isInfixOf` out && not ("LEAKED" `T.isInfixOf` out); _ -> False) gHist2
        `shouldBe` True

      let stBase = (initialTuiState "primary-m" Nothing)
            { tsConversation = seenOrdinary
            , tsCriticHistory = seenOrdinary
            }
          (stDeniedStarted, _) = updateTui (EvSubmit "TOP-SECRET-DENIED tui") stBase
          (stHookBlocked, _) = updateTui (EvWorker 1 (WorkerAgent EvPromptDenied)) stDeniedStarted
          (stEscAfterDeny, _) = updateTui (EvUserKey KeyEsc) stHookBlocked
      tsCriticHistory stEscAfterDeny `shouldBe` seenOrdinary
      tsConversation stEscAfterDeny `shouldBe` seenOrdinary

      let (stAllowedStarted, _) = updateTui (EvSubmit "Legitimate interrupted prompt") stBase
          (stAllowedAdmitted, _) = updateTui (EvWorker 1 (WorkerAgent (EvPromptAdmitted "Legitimate interrupted prompt"))) stAllowedStarted
          (stEscAllowed, _) = updateTui (EvUserKey KeyEsc) stAllowedAdmitted
      tsCriticHistory stEscAllowed `shouldContain` [UserMsg "Legitimate interrupted prompt"]

      let (stPendingEscStart, _) = updateTui (EvSubmit "UNADMITTED-ESC-SECRET") stBase
          (stPendingEsc, _) = updateTui (EvUserKey KeyEsc) stPendingEscStart
      tsPromptAdmitted stPendingEscStart `shouldBe` False
      tsConversation stPendingEsc `shouldBe` seenOrdinary
      tsCriticHistory stPendingEsc `shouldBe` seenOrdinary
      any (\case TiUser t -> "UNADMITTED-ESC-SECRET" `T.isInfixOf` t; _ -> False) (transcriptItems (tsTranscript stPendingEsc))
        `shouldBe` False

      let (stPendingReplStart, _) = updateTui (EvSubmit "UNADMITTED-REPLACE-SECRET") stBase
          (stPendingRepl, _) = updateTui (EvSubmit "allowed replacement") stPendingReplStart
      tsConversation stPendingRepl `shouldBe` seenOrdinary
      tsCriticHistory stPendingRepl `shouldBe` seenOrdinary
      any (\case TiUser t -> "UNADMITTED-REPLACE-SECRET" `T.isInfixOf` t; _ -> False) (transcriptItems (tsTranscript stPendingRepl))
        `shouldBe` False

      let (stHookDisplayOnly, _) = updateTui (EvWorker 1 (WorkerAgent (EvHookTriggered "UserPromptSubmit" "Blocked prompt"))) stAllowedAdmitted
          (stEscAfterHookDisplay, _) = updateTui (EvUserKey KeyEsc) stHookDisplayOnly
      tsCriticHistory stEscAfterHookDisplay `shouldContain` [UserMsg "Legitimate interrupted prompt"]

      ordRef <- newIORef Nothing
      let denyAlg = AgentAlgebra
            { interpPrompt = \_ _ -> fail "model must not be called on denied prompt"
            , interpTool = \_ -> fail "tool must not be called"
            , interpLog = \_ -> pure ()
            , interpEvaluate = \_ _ -> fail "goal evaluator must not be called"
            , interpConsultCritic = \_ _ -> fail "critic must not be called"
            , interpGoalAttached = pure True
            , interpMonotonicTime = pure 1.0
            , interpCheckPermission = \_ _ -> pure Nothing
            , interpRunHook = \ev payload -> pure (denyFirst ev payload)
            , interpSaveSession = \_ -> pure ""
            , interpLoadSession = \_ -> pure Nothing
            , interpSpawnAgent = \_ _ -> fail "unused"
            , interpSendMessage = \_ _ -> fail "unused"
            , interpListAgents = pure []
            , interpCallMcpTool = \_ _ _ -> fail "unused"
            , interpListMcpTools = pure []
            , interpRunBackground = \_ -> fail "unused"
            , interpGetTaskOutput = \_ -> fail "unused"
            , interpStopTask = \_ -> pure False
            , interpSendNotification = \_ _ -> pure ()
            , interpGitStatus = fail "unused"
            , interpCreateWorktree = \_ -> fail "unused"
            , interpEnterWorktree = \_ -> pure ()
            , interpExitWorktree = pure ()
            , interpLoadMemory = \_ -> pure ""
            , interpResolveImport = \_ -> pure ""
            }
      runAgentWorkerWithCriticHistory StandardTools denyAlg cfg "TOP-SECRET-DENIED worker" seenOrdinary seenOrdinary $ \mHists _ ->
        writeIORef ordRef mHists
      readIORef ordRef `shouldReturn` Just (SystemMsg "Sys" : seenOrdinary, SystemMsg "Sys" : seenOrdinary)

      goalRef <- newIORef Nothing
      detached <- newTVarIO False
      let postGoalEvent (WorkerGoalFinished _ mHists _) = writeIORef goalRef mHists
          postGoalEvent _ = pure ()
      runLiveGoalWithCriticHistory StandardTools postGoalEvent detached denyAlg cfg 4 goalState "TOP-SECRET-DENIED goal-worker" seenOrdinary seenOrdinary
      readIORef goalRef `shouldReturn` Just (SystemMsg "Sys" : seenOrdinary, SystemMsg "Sys" : seenOrdinary)

    it "reverts hook-denied /goal conditions in TUI state so subsequent allowed turns never evaluate or leak them" $ do
      let priorMsgs = [UserMsg "prior task", AssistantMsg (Just "prior reply") []]
          stBase = (initialTuiState "primary-m" Nothing)
            { tsConversation = priorMsgs
            , tsCriticHistory = priorMsgs
            , tsTranscript = transcriptFromList [TiUser "prior task", TiAssistant "prior reply"]
            }
          (stGoalStarted, _) = activateGoal 0 "TOP-SECRET-GOAL" stBase
      (gsCondition <$> activeTuiGoal stGoalStarted) `shouldBe` Just "TOP-SECRET-GOAL"
      persistedTuiGoal stGoalStarted `shouldBe` Nothing
      let (stGoalBlocked, _) = updateTui (EvWorker 1 (WorkerAgent EvPromptDenied)) stGoalStarted
          (stGoalDone, _) = updateTui (EvWorker 1 (WorkerGoalFinished [] (Just (priorMsgs, priorMsgs)) (EvError "Prompt blocked"))) stGoalBlocked
      tsGoalState stGoalDone `shouldBe` Nothing
      activeTuiGoal stGoalDone `shouldBe` Nothing
      persistedTuiGoal stGoalDone `shouldBe` Nothing
      let (stAllowedNext, _) = updateTui (EvSubmit "allowed follow-up") stGoalDone
      tsRunUsesGoal stAllowedNext `shouldBe` False
      activeTuiGoal stAllowedNext `shouldBe` Nothing

      let (stPriorGoal, _) = activateGoal 0 "PRIOR-CONFIRMED-GOAL" stBase
          (stPriorConfirmed, _) = updateTui (EvWorker 1 (WorkerAgent (EvPromptAdmitted "PRIOR-CONFIRMED-GOAL"))) stPriorGoal
      persistedTuiGoal stPriorConfirmed `shouldBe` Just "PRIOR-CONFIRMED-GOAL"
      let (stReplacementQueued, _) = activateGoal 10 "TOP-SECRET-REPLACEMENT" stPriorConfirmed
      persistedTuiGoal stReplacementQueued `shouldBe` Just "PRIOR-CONFIRMED-GOAL"
      let (stReplacementRunning, _) = updateTui (EvWorker 1 (WorkerGoalFinished [] (Just (priorMsgs, priorMsgs)) (EvDone "prior done"))) stReplacementQueued
          (stReplacementBlocked, _) = updateTui (EvWorker 2 (WorkerAgent EvPromptDenied)) stReplacementRunning
          (stReplacementDone, _) = updateTui (EvWorker 2 (WorkerGoalFinished [] (Just (priorMsgs, priorMsgs)) (EvError "Prompt blocked"))) stReplacementBlocked
      (gsCondition <$> activeTuiGoal stReplacementDone) `shouldBe` Just "PRIOR-CONFIRMED-GOAL"
      persistedTuiGoal stReplacementDone `shouldBe` Just "PRIOR-CONFIRMED-GOAL"

      let (stOrdinaryRun0, _) = updateTui (EvSubmit "active ordinary turn") stBase
          (stOrdinaryRun, _) = updateTui (EvWorker 1 (WorkerAgent (EvPromptAdmitted "active ordinary turn"))) stOrdinaryRun0
          (stQueuedUnapproved, _) = activateGoal 5 "QUEUED-UNAPPROVED-GOAL" stOrdinaryRun
      tsQueuedGoal stQueuedUnapproved `shouldBe` True
      persistedTuiGoal stQueuedUnapproved `shouldBe` Nothing
      let (stOrdinaryReplaced, _) = updateTui (EvSubmit "ordinary replacement before kickoff") stQueuedUnapproved
      tsQueuedGoal stOrdinaryReplaced `shouldBe` False
      tsRunUsesGoal stOrdinaryReplaced `shouldBe` False
      tsGoalState stOrdinaryReplaced `shouldBe` Nothing
      activeTuiGoal stOrdinaryReplaced `shouldBe` Nothing
      persistedTuiGoal stOrdinaryReplaced `shouldBe` Nothing

      let (stWithPriorQueued, _) = activateGoal 12 "QUEUED-UNAPPROVED-OVER-PRIOR" stPriorConfirmed
          (stPriorRestoredRun, _) = updateTui (EvSubmit "ordinary follow-up") stWithPriorQueued
      tsQueuedGoal stPriorRestoredRun `shouldBe` False
      (gsCondition <$> activeTuiGoal stPriorRestoredRun) `shouldBe` Just "PRIOR-CONFIRMED-GOAL"
      persistedTuiGoal stPriorRestoredRun `shouldBe` Just "PRIOR-CONFIRMED-GOAL"

      let (stQueuedNoPrior, _) = activateGoal 15 "QUEUED-UNAVAILABLE-GOAL" stOrdinaryRun
          (stQueuedKickedOff, _) = updateTui (EvWorker 1 (WorkerFinished (Just (priorMsgs, priorMsgs)) (EvDone "ordinary done"))) stQueuedNoPrior
          (stQueuedFailed, _) = updateTui (EvWorker 2 (WorkerFinished Nothing (EvError "Goal evaluator unavailable"))) stQueuedKickedOff
      tsGoalState stQueuedFailed `shouldBe` Nothing
      activeTuiGoal stQueuedFailed `shouldBe` Nothing
      persistedTuiGoal stQueuedFailed `shouldBe` Nothing
      tsPendingGoalPrev stQueuedFailed `shouldBe` Nothing
      any (\case TiUser t -> "QUEUED-UNAVAILABLE-GOAL" `T.isInfixOf` t; _ -> False) (transcriptItems (tsTranscript stQueuedFailed))
        `shouldBe` False
      let (stFollowUpAfterFail, _) = updateTui (EvSubmit "ordinary prompt after failed goal") stQueuedFailed
      tsRunUsesGoal stFollowUpAfterFail `shouldBe` False
      activeTuiGoal stFollowUpAfterFail `shouldBe` Nothing

      let (stQueuedOverPrior, _) = activateGoal 16 "QUEUED-UNAVAILABLE-REPLACEMENT" stPriorConfirmed
          (stReplacementKickoff, _) = updateTui (EvWorker 1 (WorkerGoalFinished [] (Just (priorMsgs, priorMsgs)) (EvDone "prior done"))) stQueuedOverPrior
          (stReplacementFailed, _) = updateTui (EvWorker 2 (WorkerFinished Nothing (EvError "Goal evaluator unavailable"))) stReplacementKickoff
      (gsCondition <$> activeTuiGoal stReplacementFailed) `shouldBe` Just "PRIOR-CONFIRMED-GOAL"
      persistedTuiGoal stReplacementFailed `shouldBe` Just "PRIOR-CONFIRMED-GOAL"
      tsPendingGoalPrev stReplacementFailed `shouldBe` Nothing

    it "defers /compact while a prompt submission hook is pending so unadmitted prompts never enter history" $ do
      let priorMsgs = [UserMsg "prior question", AssistantMsg (Just "prior answer") []]
          stBase = (initialTuiState "primary-m" Nothing)
            { tsConversation = priorMsgs
            , tsCriticHistory = priorMsgs
            , tsTranscript = transcriptFromList [TiUser "prior question", TiAssistant "prior answer"]
            }
          hasPendingSecret secret msgs = any (\case
            UserMsg t -> secret `T.isInfixOf` t
            AssistantMsg (Just t) _ -> secret `T.isInfixOf` t
            _ -> False) msgs
          compactNotices st = [n | TiNotice n <- transcriptItems (tsTranscript st)]

      let (stDenyPending, _) = updateTui (EvSubmit "PENDING-COMPACT-DENY") stBase
          (stDenyCompacted, _) = updateTui (EvSubmit "/compact") stDenyPending
      compactNotices stDenyCompacted `shouldContain` ["Wait for the pending prompt check to finish before compacting."]
      tsConversation stDenyCompacted `shouldBe` priorMsgs
      tsCriticHistory stDenyCompacted `shouldBe` priorMsgs
      tsRunTranscriptStart stDenyCompacted `shouldBe` tsRunTranscriptStart stDenyPending
      tsManualCompactions stDenyCompacted `shouldBe` 0
      let (stAfterDeny, _) = updateTui (EvWorker 1 (WorkerAgent EvPromptDenied)) stDenyCompacted
          (stAfterDenyFinish, _) = updateTui (EvWorker 1 (WorkerFinished (Just (priorMsgs, priorMsgs)) (EvError "Prompt blocked"))) stAfterDeny
      hasPendingSecret "PENDING-COMPACT-DENY" (tsConversation stAfterDenyFinish) `shouldBe` False
      hasPendingSecret "PENDING-COMPACT-DENY" (tsCriticHistory stAfterDenyFinish) `shouldBe` False
      any (\case TiUser t -> "PENDING-COMPACT-DENY" `T.isInfixOf` t; _ -> False) (transcriptItems (tsTranscript stAfterDenyFinish))
        `shouldBe` False

      let (stEscPending, _) = updateTui (EvSubmit "PENDING-COMPACT-ESC") stBase
          (stEscCompacted, _) = updateTui (EvSubmit "/compact") stEscPending
      compactNotices stEscCompacted `shouldContain` ["Wait for the pending prompt check to finish before compacting."]
      tsConversation stEscCompacted `shouldBe` priorMsgs
      tsRunTranscriptStart stEscCompacted `shouldBe` tsRunTranscriptStart stEscPending
      let (stAfterEsc, _) = updateTui (EvUserKey KeyEsc) stEscCompacted
      hasPendingSecret "PENDING-COMPACT-ESC" (tsConversation stAfterEsc) `shouldBe` False
      hasPendingSecret "PENDING-COMPACT-ESC" (tsCriticHistory stAfterEsc) `shouldBe` False
      any (\case TiUser t -> "PENDING-COMPACT-ESC" `T.isInfixOf` t; _ -> False) (transcriptItems (tsTranscript stAfterEsc))
        `shouldBe` False
      tsPromptAdmitted stAfterEsc `shouldBe` True
      let (stCompactAfterEsc, _) = updateTui (EvSubmit "/compact") stAfterEsc
      hasPendingSecret "PENDING-COMPACT-ESC" (tsConversation stCompactAfterEsc) `shouldBe` False
      hasPendingSecret "PENDING-COMPACT-ESC" (tsCriticHistory stCompactAfterEsc) `shouldBe` False

      let (stReplPending, _) = updateTui (EvSubmit "PENDING-COMPACT-REPLACE") stBase
          (stReplCompacted, _) = updateTui (EvSubmit "/compact") stReplPending
      compactNotices stReplCompacted `shouldContain` ["Wait for the pending prompt check to finish before compacting."]
      tsConversation stReplCompacted `shouldBe` priorMsgs
      tsRunTranscriptStart stReplCompacted `shouldBe` tsRunTranscriptStart stReplPending
      let (stAfterRepl, _) = updateTui (EvSubmit "allowed replacement prompt") stReplCompacted
      hasPendingSecret "PENDING-COMPACT-REPLACE" (tsConversation stAfterRepl) `shouldBe` False
      hasPendingSecret "PENDING-COMPACT-REPLACE" (tsCriticHistory stAfterRepl) `shouldBe` False
      any (\case TiUser t -> "PENDING-COMPACT-REPLACE" `T.isInfixOf` t; _ -> False) (transcriptItems (tsTranscript stAfterRepl))
        `shouldBe` False

    it "demotes hook-denied prompts out of dialogue so /compact and mid-tool Esc can never resurrect them" $ do
      let priorMsgs = [UserMsg "prior question", AssistantMsg (Just "prior answer") []]
          stBase = (initialTuiState "primary-m" Nothing)
            { tsConversation = priorMsgs
            , tsCriticHistory = priorMsgs
            , tsTranscript = transcriptFromList [TiUser "prior question", TiAssistant "prior answer"]
            }
          (stDeniedStarted, _) = updateTui (EvSubmit "TOP-SECRET-DENIED-COMPACT") stBase
          (stDeniedBlocked, _) = updateTui (EvWorker 1 (WorkerAgent EvPromptDenied)) stDeniedStarted
          (stDeniedFinished, _) = updateTui (EvWorker 1 (WorkerFinished (Just (priorMsgs, priorMsgs)) (EvError "Prompt blocked"))) stDeniedBlocked
      any (\case TiUser t -> "TOP-SECRET-DENIED-COMPACT" `T.isInfixOf` t; _ -> False) (transcriptItems (tsTranscript stDeniedFinished))
        `shouldBe` False
      let (stAllowedStarted, _) = updateTui (EvSubmit "Allowed prompt") stDeniedFinished
          (stToolPending, _) = updateTui (EvWorker 2 (WorkerAgent (EvLLMResponse (Just "Working") [ToolCall "t1" "read_file" "{}"] Nothing))) stAllowedStarted
          (stToolRunning, _) = updateTui (EvWorker 2 (WorkerAgent (EvToolCall "read_file" "{}"))) stToolPending
          (stCompacted, _) = updateTui (EvSubmit "/compact") stToolRunning
          (stInterrupted, _) = updateTui (EvUserKey KeyEsc) stCompacted
          hasSecret = any (\case
            UserMsg t -> "TOP-SECRET-DENIED-COMPACT" `T.isInfixOf` t
            AssistantMsg (Just t) _ -> "TOP-SECRET-DENIED-COMPACT" `T.isInfixOf` t
            _ -> False)
      hasSecret (tsConversation stCompacted) `shouldBe` False
      hasSecret (tsConversation stInterrupted) `shouldBe` False
      hasSecret (tsCriticHistory stInterrupted) `shouldBe` False
      hasSecret (transcriptItemsToMessages (transcriptItems (tsTranscript stInterrupted))) `shouldBe` False

    it "extracts nested cost independently of malformed token counters, rejects negative counters with checked addition, and prefers total_cost over cost" $ do
      let malformedCounterSuccess = Aeson.encode $ object
            [ "choices" .=
                [ object
                    [ "message" .= object ["role" .= ("assistant" :: Text), "content" .= ("ok" :: Text)]
                    , "finish_reason" .= ("stop" :: Text)
                    ]
                ]
            , "usage" .= object
                [ "prompt_tokens" .= ("unknown" :: Text)
                , "total_cost" .= (0.80 :: Double)
                ]
            ]
          malformedCounterError = Aeson.encode $ object
            [ "error" .= object ["message" .= ("overloaded" :: Text)]
            , "usage" .= object
                [ "prompt_tokens" .= ("unknown" :: Text)
                , "total_cost" .= (0.80 :: Double)
                ]
            ]
          negativeWithFallbackSuccess = Aeson.encode $ object
            [ "choices" .=
                [ object
                    [ "message" .= object ["role" .= ("assistant" :: Text), "content" .= ("ok" :: Text)]
                    , "finish_reason" .= ("stop" :: Text)
                    ]
                ]
            , "usage" .= object
                [ "prompt_tokens" .= (10 :: Int)
                , "completion_tokens" .= (5 :: Int)
                , "cost" .= (-0.50 :: Double)
                , "total_cost" .= (0.25 :: Double)
                ]
            ]
          negativeOnlyError = Aeson.encode $ object
            [ "error" .= object ["message" .= ("failed" :: Text)]
            , "usage" .= object
                [ "cost" .= (-0.50 :: Double)
                ]
            ]
      fmap respUsage (parseCompletion InterfaceOpenRouter malformedCounterSuccess)
        `shouldBe` Right (Just (TokenUsage 0 0 0 0 (Just 0.80)))
      fmap respUsage (parseCompletion InterfaceOpenRouter negativeWithFallbackSuccess)
        `shouldBe` Right (Just (TokenUsage 10 5 15 0 (Just 0.25)))
      parseErrorBodyUsage malformedCounterError
        `shouldBe` Just (TokenUsage 0 0 0 0 (Just 0.80))
      parseErrorBodyUsage negativeOnlyError
        `shouldBe` Nothing

      case Aeson.decode "{\"cost\":-0.50,\"total_cost\":0.25}" of
        Just obj -> (tuCost <$> parseResilientTokenUsage obj) `shouldBe` Just (Just 0.25)
        Nothing -> expectationFailure "Expected JSON object"
      case Aeson.decode "{\"cost\":-0.50}" of
        Just obj -> parseResilientTokenUsage obj `shouldBe` Nothing
        Nothing -> expectationFailure "Expected JSON object"
      case Aeson.decode "{\"prompt_tokens\":\"unknown\",\"total_cost\":0.80}" of
        Just obj -> parseResilientTokenUsage obj `shouldBe` Just (TokenUsage 0 0 0 0 (Just 0.80))
        Nothing -> expectationFailure "Expected JSON object"
      case Aeson.decode "{\"cost\":0,\"total_cost\":0.80}" of
        Just obj ->
          parseResilientTokenUsage obj `shouldBe` Just (TokenUsage 0 0 0 0 (Just 0.80))
        Nothing -> expectationFailure "Expected JSON object"
      case Aeson.decode "{\"cost\":0.25,\"total_cost\":\"unknown\"}" of
        Just obj -> (tuCost <$> parseResilientTokenUsage obj) `shouldBe` Just (Just 0.25)
        Nothing -> expectationFailure "Expected JSON object"
      case Aeson.decode "{\"cost\":0.25,\"total_cost\":-0.50}" of
        Just obj -> (tuCost <$> parseResilientTokenUsage obj) `shouldBe` Just (Just 0.25)
        Nothing -> expectationFailure "Expected JSON object"
      case Aeson.decode "{\"prompt_tokens\":-1,\"input_tokens\":7,\"completion_tokens\":-2,\"output_tokens\":3}" of
        Just obj -> parseResilientTokenUsage obj `shouldBe` Just (TokenUsage 7 3 10 0 Nothing)
        Nothing -> expectationFailure "Expected JSON object"
      case Aeson.decode "{\"prompt_tokens\":-5}" of
        Just obj -> parseResilientTokenUsage obj `shouldBe` Nothing
        Nothing -> expectationFailure "Expected JSON object"
      case Aeson.decode "{\"total_tokens\":-10}" of
        Just obj -> parseResilientTokenUsage obj `shouldBe` Nothing
        Nothing -> expectationFailure "Expected JSON object"
      case Aeson.decode "{\"prompt_tokens\":10,\"completion_tokens\":5,\"total_tokens\":-1}" of
        Just obj -> parseResilientTokenUsage obj `shouldBe` Just (TokenUsage 10 5 15 0 Nothing)
        Nothing -> expectationFailure "Expected JSON object"
      let maxInt = maxBound :: Int
          overflowPayload = Aeson.encode (object ["prompt_tokens" .= maxInt, "completion_tokens" .= (10 :: Int)])
      case Aeson.decode overflowPayload of
        Just obj -> parseResilientTokenUsage obj `shouldBe` Just (TokenUsage maxInt 10 maxInt 0 Nothing)
        Nothing -> expectationFailure "Expected JSON object"
      safeAddInt maxInt 1 `shouldBe` maxInt

      let nearMaxSession = initialSessionTokenUsage
            { stuPromptTokens = maxInt
            , stuCompletionTokens = maxInt
            , stuTotalTokens = maxInt
            , stuCachedTokens = maxInt
            , stuEvaluationTokens = maxInt
            , stuCriticTokens = maxInt
            }
          oneEach = TokenUsage 1 1 1 1 (Just 0.01)
          afterMain = addUsageToSession oneEach False nearMaxSession
          afterEval = addUsageToSession oneEach True nearMaxSession
          afterCritic = addCriticUsageToSession oneEach nearMaxSession
      (stuPromptTokens afterMain, stuCompletionTokens afterMain, stuTotalTokens afterMain, stuCachedTokens afterMain)
        `shouldBe` (maxInt, maxInt, maxInt, maxInt)
      (stuTotalTokens afterEval, stuEvaluationTokens afterEval)
        `shouldBe` (maxInt, maxInt)
      (stuTotalTokens afterCritic, stuCriticTokens afterCritic)
        `shouldBe` (maxInt, maxInt)

      let openRouterRootTotalCost = Aeson.encode $ object
            [ "choices" .=
                [ object
                    [ "message" .= object ["role" .= ("assistant" :: Text), "content" .= ("ok" :: Text)]
                    , "finish_reason" .= ("stop" :: Text)
                    ]
                ]
            , "usage" .= object
                [ "prompt_tokens" .= (10 :: Int)
                , "completion_tokens" .= (5 :: Int)
                , "cost" .= (0 :: Double)
                ]
            , "total_cost" .= (0.80 :: Double)
            ]
      fmap respUsage (parseCompletion InterfaceOpenRouter openRouterRootTotalCost)
        `shouldBe` Right (Just (TokenUsage 10 5 15 0 (Just 0.80)))
      case Aeson.decode openRouterRootTotalCost of
        Just obj -> extractObjectUsage obj `shouldBe` Just (TokenUsage 10 5 15 0 (Just 0.80))
        Nothing -> expectationFailure "Expected JSON object"

      withInferenceFixture
        [ reply 500 malformedCounterError
        , reply 500 negativeOnlyError
        , reply 200 malformedCounterSuccess
        , reply 200 negativeWithFallbackSuccess
        ] $ \fx -> do
          conn <- either fail pure (mkInferenceConnection InterfaceOpenRouter (fixtureBaseUrl fx) (Just "k-res"))
          mgr <- newInferenceManager
          let chatReq = ChatRequest "m" [UserMsg "hi"] [] Nothing Nothing
          resErrMalformed <- sendInferenceWithUsage mgr conn chatReq
          case resErrMalformed of
            Left (_, mU) -> mU `shouldBe` Just (TokenUsage 0 0 0 0 (Just 0.80))
            Right other -> expectationFailure ("Expected Left on HTTP 500, got " <> show other)
          resErrNeg <- sendInferenceWithUsage mgr conn chatReq
          case resErrNeg of
            Left (_, mU) -> mU `shouldBe` Nothing
            Right other -> expectationFailure ("Expected Left on HTTP 500, got " <> show other)
          resOkMalformed <- sendInferenceWithUsage mgr conn chatReq
          fmap respUsage resOkMalformed `shouldBe` Right (Just (TokenUsage 0 0 0 0 (Just 0.80)))
          resOkNegFallback <- sendInferenceWithUsage mgr conn chatReq
          fmap respUsage resOkNegFallback `shouldBe` Right (Just (TokenUsage 10 5 15 0 (Just 0.25)))

    it "rejects negative counters and negative costs in FromJSON SessionTokenUsage" $ do
      let validPayload = Aeson.encode $ object
            [ "prompt_tokens" .= (10 :: Int)
            , "completion_tokens" .= (5 :: Int)
            , "total_tokens" .= (15 :: Int)
            , "cached_tokens" .= (2 :: Int)
            , "evaluation_tokens" .= (3 :: Int)
            , "critic_tokens" .= (4 :: Int)
            , "critic_cost" .= (0.01 :: Double)
            , "total_cost" .= (0.05 :: Double)
            ]
      (Aeson.eitherDecode validPayload :: Either String SessionTokenUsage)
        `shouldBe` Right (SessionTokenUsage 10 5 15 2 3 4 (Just 0.01) (Just 0.05))
      (Aeson.eitherDecode "{}" :: Either String SessionTokenUsage)
        `shouldBe` Right initialSessionTokenUsage
      forM_
        [ "prompt_tokens"
        , "completion_tokens"
        , "total_tokens"
        , "cached_tokens"
        , "evaluation_tokens"
        , "critic_tokens"
        ] $ \field -> do
          let negPayload = Aeson.encode (object [field .= (-1 :: Int)])
          (Aeson.eitherDecode negPayload :: Either String SessionTokenUsage) `shouldSatisfy` isLeft
      forM_ ["critic_cost", "total_cost"] $ \field -> do
        let negCost = Aeson.encode (object [field .= (-0.01 :: Double)])
        (Aeson.eitherDecode negCost :: Either String SessionTokenUsage) `shouldSatisfy` isLeft

    it "merges complementary ChatGPT response.usage and event-level usage fields before deriving totals" $ do
      let splitSseEvent = Aeson.encode $ object
            [ "type" .= ("response.completed" :: Text)
            , "usage" .= object
                [ "output_tokens" .= (8 :: Int)
                , "total_cost" .= (0.10 :: Double)
                ]
            , "response" .= object
                [ "status" .= ("completed" :: Text)
                , "output" .=
                    [ object
                        [ "type" .= ("message" :: Text)
                        , "role" .= ("assistant" :: Text)
                        , "content" .= [object ["type" .= ("output_text" :: Text), "text" .= ("merged ok" :: Text)]]
                        ]
                    ]
                , "usage" .= object
                    [ "input_tokens" .= (12 :: Int)
                    ]
                ]
            ]
          splitErrBody = Aeson.encode $ object
            [ "error" .= object ["message" .= ("failed" :: Text)]
            , "usage" .= object
                [ "output_tokens" .= (8 :: Int)
                , "total_cost" .= (0.10 :: Double)
                ]
            , "response" .= object
                [ "usage" .= object
                    [ "input_tokens" .= (12 :: Int)
                    ]
                ]
            ]
      chunksRef <- newIORef ["data: " <> LBS.toStrict splitSseEvent <> "\n\n"]
      let reader = atomicModifyIORef' chunksRef $ \case
            [] -> ([], BS.empty)
            c : cs -> (cs, c)
      readResponsesStream reader
        `shouldReturn` Right (AssistantResponse (Just "merged ok") [] (Just (TokenUsage 12 8 20 0 (Just 0.10))))
      parseErrorBodyUsage splitErrBody
        `shouldBe` Just (TokenUsage 12 8 20 0 (Just 0.10))

      let splitCostPrecedenceEvent = Aeson.encode $ object
            [ "type" .= ("response.completed" :: Text)
            , "usage" .= object
                [ "total_cost" .= (0.80 :: Double)
                ]
            , "response" .= object
                [ "status" .= ("completed" :: Text)
                , "output" .=
                    [ object
                        [ "type" .= ("message" :: Text)
                        , "role" .= ("assistant" :: Text)
                        , "content" .= [object ["type" .= ("output_text" :: Text), "text" .= ("cost ok" :: Text)]]
                        ]
                    ]
                , "usage" .= object
                    [ "input_tokens" .= (12 :: Int)
                    , "output_tokens" .= (8 :: Int)
                    , "cost" .= (0 :: Double)
                    ]
                ]
            ]
          splitCostPrecedenceErr = Aeson.encode $ object
            [ "error" .= object ["message" .= ("failed" :: Text)]
            , "usage" .= object ["total_cost" .= (0.80 :: Double)]
            , "response" .= object ["usage" .= object ["cost" .= (0 :: Double)]]
            ]
      costChunksRef <- newIORef ["data: " <> LBS.toStrict splitCostPrecedenceEvent <> "\n\n"]
      let costReader = atomicModifyIORef' costChunksRef $ \case
            [] -> ([], BS.empty)
            c : cs -> (cs, c)
      readResponsesStream costReader
        `shouldReturn` Right (AssistantResponse (Just "cost ok") [] (Just (TokenUsage 12 8 20 0 (Just 0.80))))
      parseErrorBodyUsage splitCostPrecedenceErr
        `shouldBe` Just (TokenUsage 0 0 0 0 (Just 0.80))

    it "persists authoritative refreshed catalogs and cancels active probes via switchModel even when validation fails" $
      withSandbox $ \ws -> do
        let mkRuntime env probeRef hooks =
              newTuiRuntime env "sys" hooks { trhCatalogProbe = Just probeRef }

        let modelsPayload = Aeson.encode $ object
              [ "data" .=
                  [ object
                      [ "id" .= ("critic-m" :: Text)
                      , "supported_reasoning_efforts" .= (["low"] :: [Text])
                      ]
                  ]
              ]
        withInferenceFixture [reply 200 modelsPayload] $ \fx -> do
          compatConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx) (Just "k-switch"))
          orConn <- either fail pure (mkInferenceConnection InterfaceOpenRouter openRouterBaseUrl (Just "k-or"))
          let explicitHigh = CriticExplicitTarget compatConn "critic-m" (Just EffortHigh) EffortExplicit Nothing
              staleModel = ModelInfo "critic-m" Nothing Nothing (Just [EffortLow, EffortHigh])
              initialCatalog = catalogEntriesFor compatConn [staleModel]
          envCompat0 <- newIOEnvWithPermissions defaultIOEnvPermissions compatConn "primary-m" ws False
          writeIORef (ioModelCatalogRef envCompat0) initialCatalog
          envOr0 <- newIOEnvWithPermissions defaultIOEnvPermissions orConn "openrouter/primary" ws False
          let envCompat = envCompat0 { ioCriticPlan = explicitHigh }
              envOr = envOr0
                { ioCriticPlan = explicitHigh
                , ioModelCatalogRef = ioModelCatalogRef envCompat0
                }
          withAsync (threadDelay 60000000) $ \probe -> do
            probeRef <- newIORef (Just probe)
            runtime <- mkRuntime envOr probeRef defaultTuiRuntimeHooks
              { trhResolveTarget = Just $ \(ModelTarget iface model) ->
                  pure $ Right $ case iface of
                    InterfaceOpenAICompatible -> envCompat { ioModel = model }
                    _ -> envOr { ioModel = model }
              }
            let stBefore = (initialTuiState "openrouter/primary" Nothing)
                  { tsProvider = InterfaceOpenRouter
                  , tsCatalogGeneration = 2
                  , tsDiscoveringModels = True
                  , tsModelCatalogs = Map.singleton InterfaceOpenRouter
                      (initialProviderCatalog Nothing envOr initialCatalog Nothing)
                  }
            mStAfter <- timeout 5000000 (switchModel runtime stBefore (ModelTarget InterfaceOpenAICompatible "other-m"))
            stAfter <- maybe (expectationFailure "switchModel timed out" >> fail "timeout") pure mStAfter
            tsCatalogGeneration stAfter `shouldBe` 3
            tsDiscoveringModels stAfter `shouldBe` False
            isNothing <$> readIORef probeRef `shouldReturn` True
            probeRes <- timeout 2000000 (waitCatch probe)
            case probeRes of
              Just (Left ex) -> fromException ex `shouldBe` Just AsyncCancelled
              other -> expectationFailure ("Expected active probe to be cancelled, got " <> show other)
            catAfter <- readIOModelCatalog envOr
            (lookupModelCatalog compatConn "critic-m" catAfter >>= miEfforts) `shouldBe` Just [EffortLow]
            interpConsultCritic (ioAlgebra envOr) Nothing [UserMsg "check after failed HTTP switch"]
              `shouldReturn` CriticUnavailable "Critic model critic-m does not support effort high."
            let competingProbeCatalog = loadedProviderModels [staleModel] True (icEndpoint compatConn)
                staleEv = EvProviderModels 2 InterfaceOpenAICompatible competingProbeCatalog
            stAfterSynced <- applyDiscoveredEvent runtime stAfter staleEv
            Map.lookup InterfaceOpenAICompatible (tsModelCatalogs stAfterSynced)
              `shouldBe` Map.lookup InterfaceOpenAICompatible (tsModelCatalogs stAfter)
            catAfterStale <- readIOModelCatalog envOr
            (lookupModelCatalog compatConn "critic-m" catAfterStale >>= miEfforts) `shouldBe` Just [EffortLow]
            interpConsultCritic (ioAlgebra envOr) Nothing [UserMsg "check worker after stale HTTP EvProviderModels"]
              `shouldReturn` CriticUnavailable "Critic model critic-m does not support effort high."

        let effortModelsPayload = Aeson.encode $ object
              [ "data" .=
                  [ object
                      [ "id" .= ("primary-m" :: Text)
                      , "supported_reasoning_efforts" .= (["low", "medium"] :: [Text])
                      ]
                  , object
                      [ "id" .= ("critic-m" :: Text)
                      , "supported_reasoning_efforts" .= (["low"] :: [Text])
                      ]
                  ]
              ]
        withInferenceFixture [reply 200 effortModelsPayload] $ \effortFx -> do
          effortConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl effortFx) (Just "k-effort"))
          envEffort0 <- newIOEnvWithPermissions defaultIOEnvPermissions effortConn "primary-m" ws False
          let envEffort = envEffort0 { ioCriticPlan = CriticExplicitTarget effortConn "critic-m" (Just EffortLow) EffortExplicit Nothing }
              existingWorkerEnv = envEffort0
                { ioCriticPlan = CriticExplicitTarget effortConn "critic-m" (Just EffortHigh) EffortExplicit Nothing
                , ioModelCatalogRef = ioModelCatalogRef envEffort
                }
          withAsync (threadDelay 60000000) $ \effortProbe -> do
            effortProbeRef <- newIORef (Just effortProbe)
            effortRuntime <- mkRuntime envEffort effortProbeRef defaultTuiRuntimeHooks
            let stEffortBefore = (initialTuiState "primary-m" Nothing)
                  { tsProvider = InterfaceOpenAICompatible
                  , tsProviderCaps = providerCapabilities InterfaceOpenAICompatible
                  , tsCatalogGeneration = 7
                  , tsDiscoveringModels = True
                  , tsModelCatalogs = Map.singleton InterfaceOpenAICompatible
                      (initialProviderCatalog Nothing envEffort Map.empty Nothing)
                  }
            mStEffortAfter <- timeout 5000000 (changeEffort effortRuntime stEffortBefore (Just "medium"))
            stEffortAfter <- maybe (expectationFailure "changeEffort timed out" >> fail "timeout") pure mStEffortAfter
            tsEffort stEffortAfter `shouldBe` Just EffortMedium
            tsCatalogGeneration stEffortAfter `shouldBe` 8
            tsDiscoveringModels stEffortAfter `shouldBe` False
            isNothing <$> readIORef effortProbeRef `shouldReturn` True
            effortProbeRes <- timeout 2000000 (waitCatch effortProbe)
            case effortProbeRes of
              Just (Left ex) -> fromException ex `shouldBe` Just AsyncCancelled
              other -> expectationFailure ("Expected /effort probe to be cancelled, got " <> show other)
            effortCat <- readIOModelCatalog envEffort
            (lookupModelCatalog effortConn "primary-m" effortCat >>= miEfforts) `shouldBe` Just [EffortLow, EffortMedium]
            let staleEffortCatalog = loadedProviderModels
                  [ ModelInfo "primary-m" Nothing Nothing (Just [EffortHigh])
                  , ModelInfo "critic-m" Nothing Nothing (Just [EffortLow, EffortHigh])
                  ]
                  True (icEndpoint effortConn)
                staleEffortEv = EvProviderModels 7 InterfaceOpenAICompatible staleEffortCatalog
            stEffortSynced <- applyDiscoveredEvent effortRuntime stEffortAfter staleEffortEv
            Map.lookup InterfaceOpenAICompatible (tsModelCatalogs stEffortSynced)
              `shouldBe` Map.lookup InterfaceOpenAICompatible (tsModelCatalogs stEffortAfter)
            effortCatAfterStale <- readIOModelCatalog existingWorkerEnv
            (lookupModelCatalog effortConn "critic-m" effortCatAfterStale >>= miEfforts) `shouldBe` Just [EffortLow]
            interpConsultCritic (ioAlgebra existingWorkerEnv) Nothing [UserMsg "check worker after stale /effort EvProviderModels"]
              `shouldReturn` CriticUnavailable "Critic model critic-m does not support effort high."

        chatGptConn <- either fail pure (mkInferenceConnection InterfaceChatGPT openAIBaseUrl Nothing)
        let retiredModel = ModelInfo "gpt-5-retired" Nothing Nothing (Just [EffortLow, EffortMedium])
            currentModel = ModelInfo "gpt-5-current" Nothing Nothing (Just [EffortLow, EffortMedium])
            staleCatalog = catalogEntriesFor chatGptConn [retiredModel]
            pinnedChatGpt = CriticExplicitTarget chatGptConn "gpt-5-retired" (Just EffortLow) EffortExplicit Nothing
            refreshedModels = loadedProviderModels [currentModel] False (icEndpoint chatGptConn)
            emptyModels = loadedProviderModels [] False (icEndpoint chatGptConn)

        envChat0 <- newIOEnvWithPermissions defaultIOEnvPermissions chatGptConn "gpt-5-retired" ws False
        writeIORef (ioModelCatalogRef envChat0) staleCatalog
        let envChat = envChat0 { ioCriticPlan = pinnedChatGpt }
        chatFeedRef <- newIORef (Right [("gpt-5-current", Just [EffortLow, EffortMedium])])
        withAsync (threadDelay 60000000) $ \chatProbe1 -> do
          chatProbeRef <- newIORef (Just chatProbe1)
          chatRuntime <- mkRuntime envChat chatProbeRef defaultTuiRuntimeHooks
            { trhChatGPTModels = readIORef chatFeedRef
            }
          let stRefreshed = (initialTuiState "gpt-5-retired" Nothing)
                { tsProvider = InterfaceChatGPT
                , tsCatalogGeneration = 4
                , tsDiscoveringModels = True
                , tsModelCatalogs = Map.singleton InterfaceChatGPT refreshedModels
                }
          mStAfterFail <- timeout 5000000 (switchModel chatRuntime stRefreshed (ModelTarget InterfaceChatGPT "gpt-5-nonexistent"))
          stAfterFail <- maybe (expectationFailure "ChatGPT switchModel timed out" >> fail "timeout") pure mStAfterFail
          tsCatalogGeneration stAfterFail `shouldBe` 5
          tsDiscoveringModels stAfterFail `shouldBe` False
          Map.lookup InterfaceChatGPT (tsModelCatalogs stAfterFail) `shouldBe` Just refreshedModels
          isNothing <$> readIORef chatProbeRef `shouldReturn` True
          chatProbeRes <- timeout 2000000 (waitCatch chatProbe1)
          case chatProbeRes of
            Just (Left ex) -> fromException ex `shouldBe` Just AsyncCancelled
            other -> expectationFailure ("Expected ChatGPT probe to be cancelled, got " <> show other)
          catAfterRefreshed <- readIOModelCatalog envChat
          lookupModelCatalog chatGptConn "gpt-5-retired" catAfterRefreshed `shouldBe` Nothing
          lookupModelCatalog chatGptConn "gpt-5-current" catAfterRefreshed `shouldBe` Just currentModel
          interpConsultCritic (ioAlgebra envChat) Nothing [UserMsg "check after failed ChatGPT switch"]
            `shouldReturn` CriticUnavailable "Critic model gpt-5-retired is no longer available for this ChatGPT plan."

          writeIORef (ioModelCatalogRef envChat) staleCatalog
          writeIORef chatFeedRef (Right [])
          let stEmpty = stRefreshed { tsModelCatalogs = Map.singleton InterfaceChatGPT emptyModels }
          mStAfterEmpty <- timeout 5000000 (switchModel chatRuntime stEmpty (ModelTarget InterfaceChatGPT "gpt-5-current"))
          stAfterEmpty <- maybe (expectationFailure "ChatGPT empty switchModel timed out" >> fail "timeout") pure mStAfterEmpty
          tsCatalogGeneration stAfterEmpty `shouldBe` 5
          tsDiscoveringModels stAfterEmpty `shouldBe` False
          Map.lookup InterfaceChatGPT (tsModelCatalogs stAfterEmpty) `shouldBe` Just emptyModels
          catAfterEmpty <- readIOModelCatalog envChat
          endpointCatalogLoaded chatGptConn catAfterEmpty `shouldBe` True
          lookupModelCatalog chatGptConn "gpt-5-retired" catAfterEmpty `shouldBe` Nothing
          interpConsultCritic (ioAlgebra envChat) Nothing [UserMsg "check after empty failed ChatGPT switch"]
            `shouldReturn` CriticUnavailable "Critic model gpt-5-retired is no longer available for this ChatGPT plan."
          let staleProbeCatalog = loadedProviderModels [retiredModel] False (icEndpoint chatGptConn)
              staleChatEv = EvProviderModels 4 InterfaceChatGPT staleProbeCatalog
          stChatSynced <- applyDiscoveredEvent chatRuntime stAfterEmpty staleChatEv
          Map.lookup InterfaceChatGPT (tsModelCatalogs stChatSynced) `shouldBe` Just emptyModels
          catAfterStaleChat <- readIOModelCatalog envChat
          lookupModelCatalog chatGptConn "gpt-5-retired" catAfterStaleChat `shouldBe` Nothing
          interpConsultCritic (ioAlgebra envChat) Nothing [UserMsg "check worker after stale ChatGPT EvProviderModels"]
            `shouldReturn` CriticUnavailable "Critic model gpt-5-retired is no longer available for this ChatGPT plan."

          writeIORef (ioModelCatalogRef envChat) staleCatalog
          let liveWorkerAlg = ioAlgebra envChat
              stWithRetired = stAfterEmpty
                { tsModelCatalogs = Map.singleton InterfaceChatGPT staleProbeCatalog
                }
              currentGenEmptyEv = EvProviderModels (tsCatalogGeneration stWithRetired) InterfaceChatGPT emptyModels
          stCurrentSynced <- applyDiscoveredEvent chatRuntime stWithRetired currentGenEmptyEv
          Map.lookup InterfaceChatGPT (tsModelCatalogs stCurrentSynced) `shouldBe` Just emptyModels
          catAfterCurrentEmpty <- readIOModelCatalog envChat
          endpointCatalogLoaded chatGptConn catAfterCurrentEmpty `shouldBe` True
          lookupModelCatalog chatGptConn "gpt-5-retired" catAfterCurrentEmpty `shouldBe` Nothing
          interpConsultCritic liveWorkerAlg Nothing [UserMsg "check already-running worker after current-gen empty ChatGPT catalog"]
            `shouldReturn` CriticUnavailable "Critic model gpt-5-retired is no longer available for this ChatGPT plan."
          let syncedNotices = [n | TiNotice n <- transcriptItems (tsTranscript stCurrentSynced)]
          any ("Critic model gpt-5-retired is no longer available for this ChatGPT plan." `T.isInfixOf`) syncedNotices
            `shouldBe` True

        orPinnedConn <- either fail pure (mkInferenceConnection InterfaceOpenRouter openRouterBaseUrl (Just "or-key"))
        envOrPinned0 <- newIOEnvWithPermissions defaultIOEnvPermissions orPinnedConn "openrouter/primary" ws False
        writeIORef (ioModelCatalogRef envOrPinned0) staleCatalog
        let envOrPinned = envOrPinned0 { ioCriticPlan = pinnedChatGpt }
            runningOrWorkerAlg = ioAlgebra envOrPinned
        orPinnedProbeRef <- newIORef Nothing
        orPinnedRuntime <- mkRuntime envOrPinned orPinnedProbeRef defaultTuiRuntimeHooks
        let stOrActive = (initialTuiState "openrouter/primary" Nothing)
              { tsProvider = InterfaceOpenRouter
              , tsCatalogGeneration = 9
              , tsModelCatalogs = Map.singleton InterfaceChatGPT (loadedProviderModels [retiredModel] False (icEndpoint chatGptConn))
              }
            orEmptyChatEv = EvProviderModels 9 InterfaceChatGPT emptyModels
        stOrSynced <- applyDiscoveredEvent orPinnedRuntime stOrActive orEmptyChatEv
        Map.lookup InterfaceChatGPT (tsModelCatalogs stOrSynced) `shouldBe` Just emptyModels
        catOrAfterEmpty <- readIOModelCatalog envOrPinned
        endpointCatalogLoaded chatGptConn catOrAfterEmpty `shouldBe` True
        lookupModelCatalog chatGptConn "gpt-5-retired" catOrAfterEmpty `shouldBe` Nothing
        interpConsultCritic runningOrWorkerAlg Nothing [UserMsg "check running OpenRouter worker with pinned ChatGPT Critic"]
          `shouldReturn` CriticUnavailable "Critic model gpt-5-retired is no longer available for this ChatGPT plan."
        let orSyncedNotices = [n | TiNotice n <- transcriptItems (tsTranscript stOrSynced)]
        any ("Critic model gpt-5-retired is no longer available for this ChatGPT plan." `T.isInfixOf`) orSyncedNotices
          `shouldBe` True

        validateCriticAgainstCatalog InterfaceChatGPT chatGptConn "gpt-5-current" pinnedChatGpt refreshedModels
          `shouldBe` Left "Critic model gpt-5-retired is no longer available for this ChatGPT plan."

    it "recovers usage on headerless HTTP 200 ChatGPT JSON errors while preserving headerless HTTP 200 SSE" $ do
      let jsonErrorBody = Aeson.encode $ object
            [ "error" .= object ["message" .= ("quota" :: Text)]
            , "usage" .= object ["total_cost" .= (0.10 :: Double)]
            ]
          sseEvent = Aeson.encode $ object
            [ "type" .= ("response.completed" :: Text)
            , "response" .= object
                [ "status" .= ("completed" :: Text)
                , "output" .=
                    [ object
                        [ "type" .= ("message" :: Text)
                        , "role" .= ("assistant" :: Text)
                        , "content" .= [object ["type" .= ("output_text" :: Text), "text" .= ("headerless sse ok" :: Text)]]
                        ]
                    ]
                , "usage" .= object
                    [ "input_tokens" .= (12 :: Int)
                    , "output_tokens" .= (4 :: Int)
                    , "total_tokens" .= (16 :: Int)
                    ]
                ]
            ]
          headerlessSseBody = "event: response.completed\ndata: " <> sseEvent <> "\n\n"
      withInferenceFixture
        [ Reply 200 [] jsonErrorBody
        , Reply 200 [] headerlessSseBody
        ] $ \fx -> do
          mgr <- newInferenceManager
          resJsonErr <- sendLoopbackResponses mgr (fixtureBaseUrl fx) "chatgpt-test-token"
          resJsonErr `shouldBe` Left ("ChatGPT did not return an event stream.", Just (TokenUsage 0 0 0 0 (Just 0.10)))

          resSseOk <- sendLoopbackResponses mgr (fixtureBaseUrl fx) "chatgpt-test-token"
          resSseOk `shouldBe` Right (AssistantResponse (Just "headerless sse ok") [] (Just (TokenUsage 12 4 16 0 Nothing)))

    it "redacts echoed ChatGPT OAuth bearer token in response.completed text, tool metadata, tool arguments, and replay JSON keys" $ do
      let oauthSecret = "eyJhbGciOiJSUzI1NiJ9.chatgpt-oauth-secret-token-987654321"
          sseEvent1 = Aeson.encode $ object
            [ "type" .= ("response.completed" :: Text)
            , "response" .= object
                [ "status" .= ("completed" :: Text)
                , "output" .=
                    [ object
                        [ "type" .= ("message" :: Text)
                        , "role" .= ("assistant" :: Text)
                        , "content" .=
                            [ object
                                [ "type" .= ("output_text" :: Text)
                                , "text" .= ("Echoed bearer " <> oauthSecret <> " in reply.")
                                ]
                            ]
                        ]
                    , object
                        [ "type" .= ("function_call" :: Text)
                        , "status" .= ("completed" :: Text)
                        , "call_id" .= ("fc-" <> oauthSecret)
                        , "name" .= ("tool_" <> oauthSecret)
                        , "arguments" .= ("{\"path\":\"" <> oauthSecret <> "\"}" :: Text)
                        ]
                    , object
                        [ "type" .= ("reasoning" :: Text)
                        , "encrypted_content" .= ("opaque-" <> oauthSecret)
                        , Key.fromText ("meta_" <> oauthSecret) .= ("val-" <> oauthSecret)
                        ]
                    ]
                , "usage" .= object
                    [ "input_tokens" .= (10 :: Int)
                    , "output_tokens" .= (6 :: Int)
                    , "total_tokens" .= (16 :: Int)
                    ]
                ]
            ]
          sseEvent2 = Aeson.encode $ object
            [ "type" .= ("response.completed" :: Text)
            , "response" .= object
                [ "status" .= ("completed" :: Text)
                , "output" .=
                    [ object
                        [ "type" .= ("message" :: Text)
                        , "role" .= ("assistant" :: Text)
                        , "content" .=
                            [ object
                                [ "type" .= ("output_text" :: Text)
                                , "text" .= ("Second turn complete." :: Text)
                                ]
                            ]
                        ]
                    ]
                , "usage" .= object
                    [ "input_tokens" .= (12 :: Int)
                    , "output_tokens" .= (4 :: Int)
                    , "total_tokens" .= (16 :: Int)
                    ]
                ]
            ]
          sseBody1 = "event: response.completed\ndata: " <> sseEvent1 <> "\n\n"
          sseBody2 = "event: response.completed\ndata: " <> sseEvent2 <> "\n\n"
      withInferenceFixture
        [ Reply 200 [("Content-Type", "text/event-stream")] sseBody1
        , Reply 200 [("Content-Type", "text/event-stream")] sseBody2
        ] $ \fx -> do
        mgr <- newInferenceManager
        let endpoint = fixtureBaseUrl fx <> "/responses"
            initMsgs = [UserMsg "review"]
        res1 <- sendResponsesToEndpoint endpoint oauthSecret [] Nothing Nothing
          mgr "gpt-5" initMsgs [] Nothing Nothing
        case res1 of
          Right (resp1, replay1) -> do
            respContent resp1 `shouldBe` Just "Echoed bearer [REDACTED] in reply."
            map callId (respToolCalls resp1) `shouldBe` ["fc-[REDACTED]"]
            map functionName (respToolCalls resp1) `shouldBe` ["tool_[REDACTED]"]
            map callArgsRaw (respToolCalls resp1) `shouldBe` ["{\"path\":\"[REDACTED]\"}"]
            let followUpMsgs = initMsgs ++ [AssistantMsg (respContent resp1) (respToolCalls resp1), ToolMsg "fc-[REDACTED]" "tool_[REDACTED]" "ok"]
            res2 <- sendResponsesToEndpoint endpoint oauthSecret [] Nothing (Just replay1)
              mgr "gpt-5" followUpMsgs [] Nothing Nothing
            case res2 of
              Right (resp2, _) -> respContent resp2 `shouldBe` Just "Second turn complete."
              Left (err, _) -> expectationFailure ("Expected 2nd Responses turn to succeed, got Left " <> T.unpack err)
          Left (err, _) -> expectationFailure ("Expected redacted AssistantResponse, got Left " <> T.unpack err)
        reqs <- fixtureRequests fx
        case reqs of
          [req1, req2] -> do
            requestHeader "authorization" req1 `shouldBe` Just ("Bearer " <> TE.encodeUtf8 oauthSecret)
            requestHeader "authorization" req2 `shouldBe` Just ("Bearer " <> TE.encodeUtf8 oauthSecret)
            let req2Body = TE.decodeUtf8 (crBody req2)
            req2Body `shouldNotSatisfy` (oauthSecret `T.isInfixOf`)
            req2Body `shouldSatisfy` ("opaque-[REDACTED]" `T.isInfixOf`)
            req2Body `shouldSatisfy` ("meta_[REDACTED]" `T.isInfixOf`)
            req2Body `shouldSatisfy` ("val-[REDACTED]" `T.isInfixOf`)
          other -> expectationFailure ("Expected 2 loopback Responses requests, got " <> show (length other))

    it "rejects malformed choices envelopes before OpenRouter standalone fallback while retaining billed usage" $ do
      let errorChoiceNoMsg = Aeson.encode $ object
            [ "choices" .= [object ["finish_reason" .= ("error" :: Text)]]
            , "usage" .= object ["total_cost" .= (0.45 :: Double)]
            ]
          malformedChoice = Aeson.encode $ object
            [ "choices" .= [object ["unexpected" .= True]]
            , "usage" .= object ["total_cost" .= (0.12 :: Double)]
            ]
      case parseCompletion InterfaceOpenRouter errorChoiceNoMsg of
        Left err -> err `shouldSatisfy` ("finish_reason=error" `T.isInfixOf`)
        Right resp -> expectationFailure ("Expected finish_reason=error rejection, got " <> show resp)
      case parseCompletion InterfaceOpenRouter malformedChoice of
        Left err -> err `shouldSatisfy` ("JSON parse failure" `T.isInfixOf`)
        Right resp -> expectationFailure ("Expected malformed choices rejection, got " <> show resp)

      withInferenceFixture [reply 200 errorChoiceNoMsg] $ \fx -> do
        mgr <- newInferenceManager
        conn <- either fail pure (mkInferenceConnection InterfaceOpenRouter (fixtureBaseUrl fx) (Just "k-openrouter"))
        let req = ChatRequest "openai/gpt-5" [UserMsg "test"] [] Nothing Nothing
        res <- sendInferenceWithUsage mgr conn req
        case res of
          Left (err, mUsage) -> do
            err `shouldSatisfy` ("finish_reason=error" `T.isInfixOf`)
            mUsage `shouldBe` Just (TokenUsage 0 0 0 0 (Just 0.45))
          Right resp -> expectationFailure ("Expected failed inference with usage, got " <> show resp)

    it "applies identical model-ID validation and first-entry-wins deduplication in parseOpenRouterModels and fetchHttpModels" $ do
      let paddedDupPayload = Aeson.encode $ object
            [ "data" .=
                [ object
                    [ "id" .= (" m1 " :: Text)
                    , "context_length" .= (1111 :: Int)
                    ]
                , object
                    [ "id" .= ("m1" :: Text)
                    , "canonical_slug" .= ("m1-slug" :: Text)
                    , "context_length" .= (4096 :: Int)
                    ]
                , object
                    [ "id" .= ("m1" :: Text)
                    , "context_length" .= (9999 :: Int)
                    ]
                , object ["id" .= ("m0" :: Text)]
                , object
                    [ "id" .= ("m0" :: Text)
                    , "canonical_slug" .= ("m0-slug" :: Text)
                    , "context_length" .= (2048 :: Int)
                    ]
                , object
                    [ "id" .= ("m2" :: Text)
                    , "context_length" .= (8192 :: Int)
                    ]
                , object
                    [ "id" .= ("m2" :: Text)
                    , "context_length" .= (16384 :: Int)
                    ]
                ]
            ]
      case parseOpenRouterModels paddedDupPayload of
        Right limits -> do
          Map.lookup "m1" limits `shouldBe` Just 4096
          Map.lookup "m1-slug" limits `shouldBe` Just 4096
          Map.lookup "m0" limits `shouldBe` Nothing
          Map.lookup "m0-slug" limits `shouldBe` Nothing
          Map.lookup "m2" limits `shouldBe` Just 8192
        Left err -> expectationFailure ("Expected OpenRouter models parse success, got " <> err)

      withInferenceFixture [reply 200 paddedDupPayload] $ \fx -> do
        mgr <- newInferenceManager
        conn <- either fail pure (mkInferenceConnection InterfaceOpenRouter (fixtureBaseUrl fx) (Just "k-or"))
        fetched <- fetchHttpModels mgr conn
        case fetched of
          Right (Just infos) -> do
            map (\info -> (miId info, miContext info)) infos
              `shouldBe` [("m1", Just 4096), ("m0", Nothing), ("m2", Just 8192)]
          other -> expectationFailure ("Expected catalog entries matching parseOpenRouterModels, got " <> show other)

    it "uses consistent first-entry-wins deduplication across catalog ingestion, lookup, and validation" $ do
      let firstDup = ModelInfo "dup-m" (Just "First") (Just 32000) (Just [EffortLow])
          secondDup = ModelInfo " dup-m " (Just "Second") (Just 128000) (Just [EffortLow, EffortHigh])
          otherEntry = ModelInfo "other-m" (Just "Other") (Just 64000) (Just [EffortMedium])
      dedupModelInfos [firstDup, secondDup, otherEntry] `shouldBe` [firstDup, otherEntry]

      let duplicateHttpPayload = Aeson.encode $ object
            [ "data" .=
                [ object
                    [ "id" .= ("dup-m" :: Text)
                    , "name" .= ("First" :: Text)
                    , "context_length" .= (32000 :: Int)
                    , "supported_reasoning_efforts" .= (["low"] :: [Text])
                    ]
                , object
                    [ "id" .= ("dup-m" :: Text)
                    , "name" .= ("Second" :: Text)
                    , "context_length" .= (128000 :: Int)
                    , "supported_reasoning_efforts" .= (["low", "high"] :: [Text])
                    ]
                ]
            ]
      withInferenceFixture [reply 200 duplicateHttpPayload] $ \fx -> do
        mgr <- newInferenceManager
        conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx) (Just "k-dup"))
        fetched <- fetchHttpModels mgr conn
        fetched `shouldBe` Right (Just [firstDup])
        let catalog = replaceEndpointCatalog InterfaceOpenAICompatible (icEndpoint conn) [firstDup, secondDup] Map.empty
            providerCatalog = loadedProviderModels [firstDup, secondDup] True (icEndpoint conn)
            highPlan = CriticExplicitTarget conn "dup-m" (Just EffortHigh) EffortExplicit Nothing
        lookupModelCatalog conn "dup-m" catalog `shouldBe` Just firstDup
        providerModels providerCatalog `shouldBe` [firstDup]
        validateCriticAgainstCatalog InterfaceOpenAICompatible conn "dup-m" highPlan providerCatalog
          `shouldBe` Left "Critic model dup-m does not support effort high."

      let duplicateChatGptPayload = object
            [ "models" .=
                [ object
                    [ "visibility" .= ("list" :: Text)
                    , "slug" .= ("gpt-5" :: Text)
                    , "display_name" .= ("GPT-5 First" :: Text)
                    , "supported_reasoning_levels" .= [object ["effort" .= ("low" :: Text)]]
                    ]
                , object
                    [ "visibility" .= ("list" :: Text)
                    , "slug" .= ("gpt-5" :: Text)
                    , "display_name" .= ("GPT-5 Second" :: Text)
                    , "supported_reasoning_levels" .= [object ["effort" .= ("low" :: Text)], object ["effort" .= ("high" :: Text)]]
                    ]
                ]
            ]
      modelOptions duplicateChatGptPayload `shouldBe` Right [("gpt-5", Just [EffortLow])]

    it "preserves implicit effort for model-only Critic override when primary effort was clamped and clears on /effort" $
      withSandbox $ \ws ->
        withInferenceFixture [completion "Critique with medium", completion "Critique clamped", completion "Critique after explicit default"] $ \fx -> do
          conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx) (Just "k-imp"))
          let modelA = ModelInfo "model-a" Nothing Nothing (Just [EffortLow])
              modelBWithMed = ModelInfo "model-b" Nothing Nothing (Just [EffortLow, EffortMedium, EffortHigh])
              modelBNoMed = ModelInfo "model-b" Nothing Nothing (Just [EffortLow])
              initialCat = catalogEntriesFor conn [modelA, modelBWithMed]
          env0 <- newIOEnvWithPermissions defaultIOEnvPermissions conn "model-a" ws False
          writeIORef (ioModelCatalogRef env0) initialCat
          let env = env0
                { ioEffortLevel = Nothing
                , ioImplicitEffort = Just EffortMedium
                , ioCriticPlan = CriticInheritPrimary (Just "model-b") Nothing
                }
          res1 <- interpConsultCritic (ioAlgebra env) Nothing [UserMsg "check model-b gets medium"]
          case res1 of
            CriticFeedback text _ model _ -> do
              text `shouldBe` "Critique with medium"
              model `shouldBe` "model-b"
            other -> expectationFailure ("Expected CriticFeedback on model-b, got " <> show other)

          replaceIOModelCatalog env InterfaceOpenAICompatible (icEndpoint conn) [modelA, modelBNoMed]
          res2 <- interpConsultCritic (ioAlgebra env) Nothing [UserMsg "check model-b clamped without medium"]
          case res2 of
            CriticFeedback text _ _ _ -> text `shouldBe` "Critique clamped"
            other -> expectationFailure ("Expected CriticFeedback when model-b lacks medium, got " <> show other)

          replaceIOModelCatalog env InterfaceOpenAICompatible (icEndpoint conn) [modelA, modelBWithMed]
          let tuiState0 = (initialTuiState "model-a" Nothing)
                { tsProvider = InterfaceOpenAICompatible
                , tsProviderCaps = providerCapabilities InterfaceOpenAICompatible
                , tsModelCatalogs = Map.singleton InterfaceOpenAICompatible
                    (loadedProviderModels [modelA, modelBWithMed] True (icEndpoint conn))
                }
          rtDefault <- newTuiRuntime env "sys" defaultTuiRuntimeHooks
          _ <- changeEffort rtDefault tuiState0 (Just "default")
          envAfterDefault <- currentRuntimeEnv rtDefault
          ioImplicitEffort envAfterDefault `shouldBe` Nothing
          res3 <- interpConsultCritic (ioAlgebra envAfterDefault) Nothing [UserMsg "check cleared after /effort default"]
          case res3 of
            CriticFeedback text _ _ _ -> text `shouldBe` "Critique after explicit default"
            other -> expectationFailure ("Expected CriticFeedback after /effort default, got " <> show other)

          reqs <- fixtureRequests fx
          case reqs of
            [req1, req2, req3] -> do
              (requestJson req1 >>= jsonAt ["model"]) `shouldBe` Just (Aeson.String "model-b")
              (requestJson req1 >>= jsonAt ["reasoning_effort"]) `shouldBe` Just (Aeson.String "medium")
              (requestJson req2 >>= jsonAt ["reasoning_effort"]) `shouldBe` Nothing
              (requestJson req3 >>= jsonAt ["reasoning_effort"]) `shouldBe` Nothing
            other -> expectationFailure ("Expected 3 critic requests, got " <> show (length other))

    it "retains defaulted implicit Critic effort and automatically restores it when a refreshed catalog adds support" $ do
      conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible "http://127.0.0.1:18888/v1" (Just "k-eff"))
      let startupInfo = ModelInfo "critic-m" Nothing (Just 16384) (Just [EffortLow])
          refreshedInfo = ModelInfo "critic-m" Nothing (Just 16384) (Just [EffortLow, EffortMedium])
          startupCatalog = catalogEntriesFor conn [startupInfo]
          refreshedCatalog = replaceEndpointCatalog InterfaceOpenAICompatible (icEndpoint conn) [refreshedInfo] startupCatalog
          plan = CriticExplicitTarget conn "critic-m" (Just EffortMedium) EffortDefaulted (Just 16384)
      fmap rcEffort (resolveLiveCriticWithCatalog startupCatalog plan conn "primary-m" (Just EffortLow))
        `shouldBe` Right Nothing
      fmap rcEffort (resolveLiveCriticWithCatalog refreshedCatalog plan conn "primary-m" (Just EffortLow))
        `shouldBe` Right (Just EffortMedium)

    it "preserves exact live primary effort for unconfigured CriticInheritPrimary Nothing Nothing after restrictive catalog refresh" $
      withSandbox $ \ws ->
        withInferenceFixture [completion "Unconfigured critic preserved high"] $ \fx -> do
          conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx) (Just "k-live"))
          let restrictiveInfo = ModelInfo "primary-m" Nothing (Just 32768) (Just [EffortLow])
              otherModelInfo = ModelInfo "other-m" Nothing (Just 32768) (Just [EffortLow])
              restrictiveCatalog = catalogEntriesFor conn [restrictiveInfo, otherModelInfo]
              unconfiguredPlan = CriticInheritPrimary Nothing Nothing
              modelOverridePlan = CriticInheritPrimary (Just "other-m") Nothing
          fmap rcEffort (resolveLiveCriticWithCatalog restrictiveCatalog unconfiguredPlan conn "primary-m" (Just EffortHigh))
            `shouldBe` Right (Just EffortHigh)
          fmap rcEffort (resolveLiveCriticWithCatalog restrictiveCatalog modelOverridePlan conn "primary-m" (Just EffortHigh))
            `shouldBe` Right Nothing

          env0 <- newIOEnvWithPermissions defaultIOEnvPermissions conn "primary-m" ws False
          writeIORef (ioModelCatalogRef env0) restrictiveCatalog
          let env = env0 { ioEffortLevel = Just EffortHigh, ioCriticPlan = unconfiguredPlan }
          res <- interpConsultCritic (ioAlgebra env) Nothing [UserMsg "verify unconfigured effort"]
          case res of
            CriticFeedback txt _ model _ -> do
              txt `shouldBe` "Unconfigured critic preserved high"
              model `shouldBe` "primary-m"
            other -> expectationFailure ("Expected CriticFeedback, got " <> show other)
          reqs <- fixtureRequests fx
          case reqs of
            [req] -> (requestJson req >>= jsonAt ["reasoning_effort"]) `shouldBe` Just (Aeson.String "high")
            other -> expectationFailure ("Expected 1 critic request, got " <> show (length other))

    it "ignores delayed pre-/clear billing events across session boundaries while still billing same-session Esc interrupts" $ do
      let st0 = initialTuiState "primary-m" (Just 4)
          (stRun1, _) = updateTui (EvSubmit "first session turn") st0
          u1 = TokenUsage 100 20 120 0 (Just 0.25)
          u2 = TokenUsage 80 10 90 0 (Just 0.40)
          u3 = TokenUsage 60 15 75 0 (Just 0.35)
          (stBilled1, _) = updateTui (EvWorker 1 (WorkerAgent (EvLLMResponse (Just "hi") [] (Just u1)))) stRun1
          (stEsc, _) = updateTui (EvUserKey KeyEsc) stBilled1
          (stPostEscSameSession, _) = updateTui (EvWorker 1 (WorkerAgent (EvPrimaryErrorUsage u2))) stEsc
      abs (tsIncurredSpendUsd stPostEscSameSession - 0.65) `shouldSatisfy` (< 1e-9)
      stuTotalCost (tsDisplayedSessionTokens stPostEscSameSession) `shouldBe` Just 0.65

      let (stCleared, _) = updateTui (EvSubmit "/clear") stPostEscSameSession
          staleEvents =
            [ EvWorker 1 (WorkerAgent (EvPrimaryErrorUsage u3))
            , EvWorker 1 (WorkerAgent (EvCriticUsage "openai-compatible" "critic-m" u3))
            , EvWorker 1 (WorkerAgent (EvLLMResponse (Just "late") [] (Just u3)))
            , EvWorker 1 (WorkerAgent (EvGoalEvaluationUsage u3))
            ]
          stAfterStale = foldl (\st ev -> fst (updateTui ev st)) stCleared staleEvents
      abs (tsIncurredSpendUsd stAfterStale - 0.65) `shouldSatisfy` (< 1e-9)
      stuTotalCost (tsDisplayedSessionTokens stAfterStale) `shouldBe` Just 0.65

    it "preserves effective admitted prompt after slash expansion and UserPromptSubmit context on Esc and replacement" $ do
      let slashExpanded = "Expanded slash instructions for target.hs"
          extraCtx = "Injected security policy context"
          expectedEffective = slashExpanded <> "\n[Additional Context]: " <> extraCtx
      admittedRef <- newIORef []
      let alg = AgentAlgebra
            { interpPrompt = \_ _ -> pure (Right (AssistantResponse (Just "Done") [] Nothing))
            , interpTool = \_ -> fail "unused"
            , interpLog = \ev -> atomicModifyIORef' admittedRef (\evs -> (ev : evs, ()))
            , interpEvaluate = \_ _ -> fail "unused"
            , interpConsultCritic = \_ _ -> fail "unused"
            , interpGoalAttached = pure True
            , interpMonotonicTime = pure 1.0
            , interpCheckPermission = \_ _ -> pure Nothing
            , interpRunHook = \ev _ ->
                if ev == HookUserPromptSubmit
                  then pure defaultHookResult { hrAdditionalContext = Just extraCtx }
                  else pure defaultHookResult
            , interpSaveSession = \_ -> pure ""
            , interpLoadSession = \_ -> pure Nothing
            , interpSpawnAgent = \_ _ -> fail "unused"
            , interpSendMessage = \_ _ -> fail "unused"
            , interpListAgents = pure []
            , interpCallMcpTool = \_ _ _ -> fail "unused"
            , interpListMcpTools = pure []
            , interpRunBackground = \_ -> fail "unused"
            , interpGetTaskOutput = \_ -> fail "unused"
            , interpStopTask = \_ -> pure False
            , interpSendNotification = \_ _ -> pure ()
            , interpGitStatus = fail "unused"
            , interpCreateWorktree = \_ -> fail "unused"
            , interpEnterWorktree = \_ -> pure ()
            , interpExitWorktree = pure ()
            , interpLoadMemory = \_ -> pure ""
            , interpResolveImport = \_ -> pure ""
            }
          cfg = AgentConfig "primary-m" (Just "Sys") (Just 2) Nothing Nothing
      let initHist = [SystemMsg "Sys", UserMsg slashExpanded]
      _ <- foldAgentProgram alg (agentLoopWithHistory cfg [] initHist initHist)
      admittedEvents <- reverse <$> readIORef admittedRef
      let admittedPrompts = [p | EvPromptAdmitted p <- admittedEvents]
      admittedPrompts `shouldBe` [expectedEffective]

      let (stStart, _) = updateTui (EvSubmit "/review target.hs") (initialTuiState "primary-m" Nothing)
          (stAdmitted, _) = updateTui (EvWorker 1 (WorkerAgent (EvPromptAdmitted expectedEffective))) stStart
          (stEsc, _) = updateTui (EvUserKey KeyEsc) stAdmitted
          (stRepl, _) = updateTui (EvSubmit "follow-up prompt") stAdmitted
      tsCriticHistory stEsc `shouldContain` [UserMsg expectedEffective]
      tsCriticHistory stRepl `shouldContain` [UserMsg expectedEffective]

    it "retains usage and stops without unbudgeted retry on billed compatible-model goal-evaluator 404, while merging unbilled retry tokens" $
      withSandbox $ \ws -> do
        let billed404 = reply 404 $ Aeson.encode $ object
              [ "error" .= object ["code" .= ("model_not_found" :: Text), "message" .= ("model not found" :: Text)]
              , "usage" .= object
                  [ "prompt_tokens" .= (50 :: Int)
                  , "completion_tokens" .= (10 :: Int)
                  , "total_tokens" .= (60 :: Int)
                  , "total_cost" .= (0.08 :: Double)
                  ]
              ]
            unbilled404 = reply 404 $ Aeson.encode $ object
              [ "error" .= object ["code" .= ("model_not_found" :: Text), "message" .= ("model not found" :: Text)]
              , "usage" .= object
                  [ "prompt_tokens" .= (30 :: Int)
                  , "completion_tokens" .= (5 :: Int)
                  , "total_tokens" .= (35 :: Int)
                  ]
              ]
            fallbackOk = reply 200 $ Aeson.encode $ object
              [ "choices" .=
                  [ object
                      [ "message" .= object ["role" .= ("assistant" :: Text), "content" .= ("{\"ok\":true,\"reason\":\"done\"}" :: Text)]
                      , "finish_reason" .= ("stop" :: Text)
                      ]
                  ]
              , "usage" .= object
                  [ "prompt_tokens" .= (40 :: Int)
                  , "completion_tokens" .= (10 :: Int)
                  , "total_tokens" .= (50 :: Int)
                  , "total_cost" .= (0.02 :: Double)
                  ]
              ]
            withGoalEnv k v action = bracket
              (lookupEnv k <* maybe (unsetEnv k) (setEnv k) v)
              (maybe (unsetEnv k) (setEnv k))
              (const action)
        withGoalEnv "ANTHROPIC_DEFAULT_HAIKU_MODEL" (Just "missing-haiku-model") $
          withGoalEnv "CLAUDE_CODE_GOAL_PROVIDER" Nothing $ do
            withInferenceFixture [billed404, fallbackOk] $ \fx -> do
              conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx) (Just "k-eval"))
              env <- newIOEnvWithPermissions defaultIOEnvPermissions conn "session-model" ws False
              evalRes <- interpEvaluate (ioAlgebra env) "done" [UserMsg "work"]
              case evalRes of
                GoalEvaluatorError err mUsage -> do
                  err `shouldSatisfy` ("404" `T.isInfixOf`)
                  mUsage `shouldBe` Just (TokenUsage 50 10 60 0 (Just 0.08))
                other -> expectationFailure ("Expected GoalEvaluatorError retaining billed 404 usage, got " <> show other)
              reqs <- fixtureRequests fx
              length reqs `shouldBe` 1

            withInferenceFixture [completion "Primary done", billed404, fallbackOk] $ \fx -> do
              conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx) (Just "k-eval-budget"))
              env <- newIOEnvWithPermissions defaultIOEnvPermissions conn "session-model" ws False
              let cfg = AgentConfig "session-model" (Just "Sys") (Just 4) (Just 0.05) Nothing
              let initHist = [SystemMsg "Sys", UserMsg "work"]
              (res, _, _, _, spent) <- foldAgentProgram (ioAlgebra env)
                (goalLoopFromWithHistory cfg [] (initialGoalState "done") 4 initHist initHist)
              case res of
                AgentBudgetExceeded sp bu -> do
                  abs (sp - 0.08) `shouldSatisfy` (< 1e-9)
                  abs (bu - 0.05) `shouldSatisfy` (< 1e-9)
                other -> expectationFailure ("Expected AgentBudgetExceeded after billed 404 goal eval, got " <> show other)
              abs (spent - 0.08) `shouldSatisfy` (< 1e-9)
              reqs <- fixtureRequests fx
              length reqs `shouldBe` 2

            withInferenceFixture [unbilled404, fallbackOk] $ \fx -> do
              conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx) (Just "k-eval-merge"))
              env <- newIOEnvWithPermissions defaultIOEnvPermissions conn "session-model" ws False
              evalRes <- interpEvaluate (ioAlgebra env) "done" [UserMsg "work"]
              case evalRes of
                GoalEvaluation GoalMet "done" mUsage -> do
                  mUsage `shouldBe` Just (TokenUsage 70 15 85 0 (Just 0.02))
                  goalEvaluationAttempts evalRes `shouldBe`
                    [ GoalEvalAttemptUsage "openai-compatible" "missing-haiku-model" (TokenUsage 30 5 35 0 Nothing)
                    , GoalEvalAttemptUsage "openai-compatible" "session-model" (TokenUsage 40 10 50 0 (Just 0.02))
                    ]
                other -> expectationFailure ("Expected GoalEvaluation with per-attempt usage, got " <> show other)
              reqs <- fixtureRequests fx
              length reqs `shouldBe` 2

            withInferenceFixture [completion "Primary done", unbilled404, fallbackOk] $ \fx -> do
              let telemetryPath = ws </> "goal-fallback-usage.jsonl"
              sink <- newUsageTelemetrySink telemetryPath
              conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx) (Just "k-eval-telemetry"))
              env0 <- newIOEnvWithPermissions defaultIOEnvPermissions conn "session-model" ws False
              eventsRef <- newIORef []
              let env = env0 { ioUsageTelemetry = Just sink }
                  baseAlg = ioAlgebra env
                  alg = baseAlg { interpLog = \ev -> atomicModifyIORef' eventsRef (\xs -> (ev : xs, ())) >> interpLog baseAlg ev }
                  cfg = AgentConfig "session-model" (Just "Sys") (Just 4) Nothing Nothing
                  initHist = [SystemMsg "Sys", UserMsg "work"]
              (res, _, _, gs, spent) <- foldAgentProgram alg
                (goalLoopFromWithHistory cfg [] (initialGoalState "done") 4 initHist initHist)
              res `shouldBe` AgentCompleted "Primary done"
              gsStatus gs `shouldBe` GoalAchieved
              gsTokens gs `shouldBe` 85
              abs (spent - 0.02) `shouldSatisfy` (< 1e-9)
              recordedEvents <- reverse <$> readIORef eventsRef
              let tuiAfter = foldl (\st ev -> fst (updateTui (EvHarness ev) st)) (initialTuiState "session-model" Nothing) recordedEvents
              stuTotalTokens (tsDisplayedSessionTokens tuiAfter) `shouldBe` 85
              stuEvaluationTokens (tsDisplayedSessionTokens tuiAfter) `shouldBe` 85
              stuTotalCost (tsDisplayedSessionTokens tuiAfter) `shouldBe` Just 0.02
              rawLines <- filter (not . BS.null) . BC.lines <$> BS.readFile telemetryPath
              recs <- traverse (either fail pure . Aeson.eitherDecodeStrict) rawLines :: IO [UsageTelemetryRecord]
              let evalRecs = [r | r@TelemetryRequest{utrCategory = CategoryGoalEvaluator} <- recs]
              map (\r -> (utrModel r, utrTotalTokens r, utrCostUsd r)) evalRecs
                `shouldBe`
                  [ ("missing-haiku-model", 35, Nothing)
                  , ("session-model", 50, Just 0.02)
                  ]

            withInferenceFixture [unbilled404, Stall] $ \fx -> do
              conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx) (Just "k-eval-timeout"))
              env <- newIOEnvWithPermissions defaultIOEnvPermissions conn "session-model" ws False
              evalRes <- evaluateGoalIOWithTimeout 150000 env "done" [UserMsg "work"]
              case evalRes of
                GoalEvaluatorError err mUsage -> do
                  err `shouldSatisfy` ("timed out" `T.isInfixOf`)
                  mUsage `shouldBe` Just (TokenUsage 30 5 35 0 Nothing)
                  goalEvaluationAttempts evalRes `shouldBe`
                    [GoalEvalAttemptUsage "openai-compatible" "missing-haiku-model" (TokenUsage 30 5 35 0 Nothing)]
                other -> expectationFailure ("Expected timeout preserving first-attempt usage, got " <> show other)

        combineTokenUsage
          (Just (TokenUsage maxBound 1 maxBound maxBound Nothing))
          (Just (TokenUsage 1 maxBound 1 1 (Just 0.01)))
          `shouldBe` Just (TokenUsage maxBound maxBound maxBound maxBound (Just 0.01))

    it "records 2,000 tool calls in a single ActiveCriticTurn batch and 500 consecutive assistant steps in exact deterministic order" $ do
      let stepEv ev st = fst (updateTui ev st)
          mkBatchCalls nBatch =
            [ ToolCall ("tc-" <> T.pack (show i)) "read_file" ("{\"i\":" <> T.pack (show i) <> "}")
            | i <- [1 .. nBatch]
            ]
          runBatchAndSteps nBatch nSteps =
            let batchCalls = mkBatchCalls nBatch
                stStart = stepEv (EvSubmit "big batch") (initialTuiState "primary-m" Nothing)
                stWithBatch = stepEv (EvWorker 1 (WorkerAgent (EvLLMResponse (Just "Batch step") batchCalls Nothing))) stStart
                stAfterBatch = foldl'
                  (\acc i ->
                    let started = stepEv (EvWorker 1 (WorkerAgent (EvToolCall "read_file" ("{\"i\":" <> T.pack (show i) <> "}")))) acc
                    in stepEv (EvWorker 1 (WorkerAgent (EvToolResult "read_file" (ToolSuccess ("out-" <> T.pack (show i)))))) started)
                  stWithBatch
                  [1 .. nBatch]
                stAfterSteps = foldl'
                  (\acc s ->
                    let call = ToolCall ("step-" <> T.pack (show s)) "read_file" "{}"
                        withAsst = stepEv (EvWorker 1 (WorkerAgent (EvLLMResponse (Just ("Step " <> T.pack (show s))) [call] Nothing))) acc
                        started = stepEv (EvWorker 1 (WorkerAgent (EvToolCall "read_file" "{}"))) withAsst
                    in stepEv (EvWorker 1 (WorkerAgent (EvToolResult "read_file" (ToolSuccess ("res-" <> T.pack (show s)))))) started)
                  stAfterBatch
                  [1 .. nSteps]
            in stepEv (EvUserKey KeyEsc) stAfterSteps
          expectedBatchAndSteps nBatch nSteps =
            UserMsg "big batch"
              : AssistantMsg (Just "Batch step") (mkBatchCalls nBatch)
              : [ToolMsg ("tc-" <> T.pack (show i)) "read_file" ("out-" <> T.pack (show i)) | i <- [1 .. nBatch]]
              ++ concat
                   [ [ AssistantMsg (Just ("Step " <> T.pack (show s))) [ToolCall ("step-" <> T.pack (show s)) "read_file" "{}"]
                     , ToolMsg ("step-" <> T.pack (show s)) "read_file" ("res-" <> T.pack (show s))
                     ]
                   | s <- [1 .. nSteps]
                   ]
      mCompleted <- timeout 10000000 $ do
        let finalState = runBatchAndSteps (2000 :: Int) (500 :: Int)
            committed = tsCriticHistory finalState
            expected = expectedBatchAndSteps (2000 :: Int) (500 :: Int)
        committed `shouldBe` expected
        length committed `shouldBe` 3002
        length [() | ToolMsg{} <- committed] `shouldBe` 2500
        length [() | AssistantMsg{} <- committed] `shouldBe` 501
        tsActiveCriticTurn finalState `shouldBe` Nothing
      mCompleted `shouldBe` Just ()

  describe "Concurrent IO saturation" $ do
    it "serves 32 concurrent consultCriticWithTimeout calls with exact non-interleaved results" $
      withEchoCriticServer $ \baseUrl -> do
        mgr <- newInferenceManager
        let jobs =
              [ (idx, iface, "critic-model-" <> T.pack (show idx), "focus-item-" <> T.pack (show idx))
              | idx <- [1 .. 32 :: Int]
              , let iface = if even idx then InterfaceOpenAICompatible else InterfaceOpenRouter
              ]
            runJob (_, iface, model, focusText) = do
              conn <- either fail pure (mkInferenceConnection iface baseUrl (Just ("key-" <> model)))
              res <- consultCriticWithTimeout 10 mgr (ResolvedCritic conn model Nothing Nothing) 4000 (Just focusText) [UserMsg ("prompt-" <> focusText)]
              pure (interfaceName iface, model, focusText, res)
        mResults <- timeout 20000000 (mapConcurrently runJob jobs)
        case mResults of
          Nothing -> expectationFailure "32 concurrent critic calls timed out"
          Just results -> do
            length results `shouldBe` 32
            forM_ results $ \(expectedProv, expectedModel, expectedFocus, res) ->
              case res of
                CriticFeedback text prov model _ -> do
                  prov `shouldBe` expectedProv
                  model `shouldBe` expectedModel
                  text `shouldBe` (expectedModel <> "::" <> expectedFocus)
                CriticRequestFailed err _ _ _ ->
                  expectationFailure ("Concurrent critic call failed: " <> T.unpack err)
                CriticUnavailable err ->
                  expectationFailure ("Concurrent critic call unavailable: " <> T.unpack err)

  describe "Telemetry sink concurrency saturation" $ do
    it "writes 64 concurrent EvCriticUsage and EvLLMResponse events with unique monotonic seq 1..64" $
      withSandbox $ \ws -> do
        let path = ws </> "concurrent-usage.jsonl"
        sink <- newUsageTelemetrySink path
        let tasks = [1 .. 64 :: Int]
            fire i
              | even i =
                  recordTelemetryEvent sink "openrouter" "primary/m"
                    (EvCriticUsage "openai-compatible" ("critic-" <> T.pack (show i)) (TokenUsage 50 25 75 0 (Just 0.01)))
              | otherwise =
                  recordTelemetryEvent sink "openrouter" "primary/m"
                    (EvLLMResponse (Just "ok") [] (Just (TokenUsage 100 40 140 20 (Just 0.02))))
        mDone <- timeout 15000000 (mapConcurrently_ fire tasks)
        mDone `shouldBe` Just ()
        rawLines <- filter (not . BS.null) . BC.lines <$> BS.readFile path
        recs <- traverse (either fail pure . Aeson.eitherDecodeStrict) rawLines :: IO [UsageTelemetryRecord]
        length recs `shouldBe` 64
        let reqs = [ r | r@TelemetryRequest{} <- recs ]
        length reqs `shouldBe` 64
        map utrSequence reqs `shouldBe` [1 .. 64]
        length (filter ((== CategoryCritic) . utrCategory) reqs) `shouldBe` 32
        length (filter ((== CategoryMain) . utrCategory) reqs) `shouldBe` 32

  describe "Critic credentials, budget, and session lifecycle" $ do
    it "preserves paths and commands containing a short local key while masking credential echoes" $ do
      forM_ [ ("test", "test/Main.hs", "cabal test")
            , ("dev", "/dev/null", "npm run dev")
            , ("1", "file1", "head -n 1 foo")
            , ("-", "file-name", "pwd -P")
            ] $ \(key, path, command) -> do
        let calls =
              [ toolCall "test-path" "read_file" (object ["path" .= path])
              , toolCall "folder" "list_dir" (object ["path" .= key])
              , toolCall "number" "read_file" (object ["limit" .= (1 :: Int)])
              , toolCall "test-command" "run_command" (object ["command" .= command])
              , toolCall "echo" "critic" (object ["focus" .= ("Bearer " <> key)])
              ]
        withInferenceFixture [toolCallCompletion calls Nothing] $ \fx -> do
          mgr <- newInferenceManager
          conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx) (Just key))
          result <- sendInferenceWithUsage mgr conn (ChatRequest "local" [UserMsg "check"] allToolDefs Nothing Nothing)
          fmap respToolCalls result `shouldBe` Right
            [ ToolCall "test-path" "read_file" ("{\"path\":\"" <> path <> "\"}")
            , ToolCall "folder" "list_dir" ("{\"path\":\"" <> key <> "\"}")
            , ToolCall "number" "read_file" "{\"limit\":1}"
            , ToolCall "test-command" "run_command" ("{\"command\":\"" <> command <> "\"}")
            , ToolCall "echo" "critic" "{\"focus\":\"Bearer [REDACTED]\"}"
            ]

    it "redacts JSON-escaped credentials across OpenAI-compatible, ChatGPT Responses replay, Critic focus/transcript, and goal evaluator" $
      withSandbox $ \ws -> do
        let primarySecret = "sk-primary-secret-canary"
            escapedPrimary = "sk\\u002dprimary\\u002dsecret\\u002dcanary"
            escapedFocusArgs = "{\"focus\":\"inspect " <> escapedPrimary <> "\"}"
            escapedPrimaryReply = reply 200 $ LBS.fromStrict $ TE.encodeUtf8 $
              "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"Check\",\"tool_calls\":[{\"id\":\"c1\",\"type\":\"function\",\"function\":{\"name\":\"critic\",\"arguments\":"
              <> TE.decodeUtf8 (LBS.toStrict (Aeson.encode escapedFocusArgs))
              <> "}}]},\"finish_reason\":\"tool_calls\"}]}"
        withInferenceFixture [escapedPrimaryReply, completion "Primary done"] $ \primaryFx ->
          withInferenceFixture [completion "Independent critic reply"] $ \criticFx -> do
            primaryConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl primaryFx) (Just primarySecret))
            criticConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl criticFx) (Just "sk-critic-other-key"))
            env0 <- newIOEnvWithPermissions defaultIOEnvPermissions primaryConn "primary-m" ws False
            let env = env0 { ioCriticPlan = CriticExplicitTarget criticConn "critic-m" Nothing EffortDefaulted Nothing }
                cfg = AgentConfig "primary-m" (Just "Sys") (Just 4) Nothing Nothing
            (res, hist, _) <- foldAgentProgram (ioAlgebra env) (agentLoop cfg allToolDefs [SystemMsg "Sys", UserMsg "Review"])
            res `shouldBe` AgentCompleted "Primary done"
            criticReqs <- fixtureRequests criticFx
            case criticReqs of
              [cReq] -> do
                let cBody = TE.decodeUtf8 (crBody cReq)
                cBody `shouldNotSatisfy` (primarySecret `T.isInfixOf`)
                cBody `shouldNotSatisfy` (escapedPrimary `T.isInfixOf`)
                cBody `shouldSatisfy` ("[REDACTED]" `T.isInfixOf`)
              other -> expectationFailure ("Expected 1 critic request, got " <> show (length other))
            let renderedHist = renderTranscriptForReview 10000 hist
            renderedHist `shouldNotSatisfy` (primarySecret `T.isInfixOf`)
            renderedHist `shouldNotSatisfy` (escapedPrimary `T.isInfixOf`)

        let oauthSecret = "oauth-bearer-secret-canary"
            escapedOauth = "oauth\\u002dbearer\\u002dsecret\\u002dcanary"
            escapedArgsJson = "{\"focus\":\"audit " <> escapedOauth <> "\"}"
            sse1 = "event: response.completed\ndata: " <> Aeson.encode (object
              [ "type" .= ("response.completed" :: Text)
              , "response" .= object
                  [ "status" .= ("completed" :: Text)
                  , "output" .=
                      [ object
                          [ "type" .= ("function_call" :: Text)
                          , "status" .= ("completed" :: Text)
                          , "call_id" .= ("fc_1" :: Text)
                          , "name" .= ("critic" :: Text)
                          , "arguments" .= escapedArgsJson
                          ]
                      ]
                  ]
              ]) <> "\n\n"
            sse2 = "event: response.completed\ndata: " <> Aeson.encode (object
              [ "type" .= ("response.completed" :: Text)
              , "response" .= object
                  [ "status" .= ("completed" :: Text)
                  , "output" .=
                      [ object
                          [ "type" .= ("message" :: Text)
                          , "role" .= ("assistant" :: Text)
                          , "content" .= [object ["type" .= ("output_text" :: Text), "text" .= ("Done" :: Text)]]
                          ]
                      ]
                  ]
              ]) <> "\n\n"
        withInferenceFixture
          [ Reply 200 [("Content-Type", "text/event-stream")] sse1
          , Reply 200 [("Content-Type", "text/event-stream")] sse2
          ] $ \chatFx -> do
            mgr <- newInferenceManager
            let endpoint = fixtureBaseUrl chatFx <> "/responses"
            r1 <- sendResponsesToEndpoint endpoint oauthSecret [] Nothing Nothing mgr "gpt-5" [UserMsg "review"] [] Nothing Nothing
            case r1 of
              Right (resp1, replay1) -> do
                let rawArgs = map callArgsRaw (respToolCalls resp1)
                forM_ rawArgs $ \arg -> do
                  arg `shouldNotSatisfy` (oauthSecret `T.isInfixOf`)
                  arg `shouldNotSatisfy` (escapedOauth `T.isInfixOf`)
                  arg `shouldSatisfy` ("[REDACTED]" `T.isInfixOf`)
                let nextMsgs = [UserMsg "review", AssistantMsg (respContent resp1) (respToolCalls resp1), ToolMsg "fc_1" "critic" "ok"]
                _ <- sendResponsesToEndpoint endpoint oauthSecret [] Nothing (Just replay1) mgr "gpt-5" nextMsgs [] Nothing Nothing
                chatReqs <- fixtureRequests chatFx
                case chatReqs of
                  [_, req2] -> do
                    let body2 = TE.decodeUtf8 (crBody req2)
                    body2 `shouldNotSatisfy` (oauthSecret `T.isInfixOf`)
                    body2 `shouldNotSatisfy` (escapedOauth `T.isInfixOf`)
                  other -> expectationFailure ("Expected 2 ChatGPT requests, got " <> show (length other))
              Left (err, _) -> expectationFailure ("Expected ChatGPT turn 1 to succeed, got " <> T.unpack err)

        let evalSecret = "eval-secret-canary"
            escapedEvalSecret = "eval\\u002dsecret\\u002dcanary"
            evalReply = reply 200 $ LBS.fromStrict $ TE.encodeUtf8 $
              "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"Verdict: {\\\"ok\\\":true,\\\"reason\\\":\\\"saw "
              <> escapedEvalSecret
              <> "\\\"}\"},\"finish_reason\":\"stop\"}]}"
        withInferenceFixture [evalReply] $ \evalFx -> do
          evalConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl evalFx) (Just evalSecret))
          evalEnv <- newIOEnvWithPermissions defaultIOEnvPermissions evalConn "eval-m" ws False
          evalRes <- interpEvaluate (ioAlgebra evalEnv) "done" [UserMsg "work"]
          case evalRes of
            GoalEvaluation GoalMet reason _ -> do
              reason `shouldNotSatisfy` (evalSecret `T.isInfixOf`)
              reason `shouldNotSatisfy` (escapedEvalSecret `T.isInfixOf`)
              reason `shouldSatisfy` ("[REDACTED]" `T.isInfixOf`)
            other -> expectationFailure ("Expected redacted GoalEvaluation, got " <> show other)

    it "rejects credential-contaminated catalog entries across OpenRouter cache and ChatGPT selection and prioritizes real IDs over canonical_slug" $
      withSandbox $ \ws -> do
        let orKey = "sk-or-catalog-canary"
            contaminatedOrPayload = Aeson.encode $ object
              [ "data" .=
                  [ object ["id" .= orKey, "context_length" .= (4096 :: Int)]
                  , object ["id" .= ("safe/alias-leak" :: Text), "canonical_slug" .= orKey, "context_length" .= (8192 :: Int)]
                  , object ["id" .= ("safe/model-ok" :: Text), "canonical_slug" .= ("safe/model-slug" :: Text), "context_length" .= (16384 :: Int)]
                  ]
              ]
        case parseOpenRouterModelsWithCredential (Just orKey) contaminatedOrPayload of
          Right limits -> do
            Map.lookup orKey limits `shouldBe` Nothing
            Map.lookup "safe/alias-leak" limits `shouldBe` Nothing
            Map.lookup "safe/model-ok" limits `shouldBe` Just 16384
            Map.lookup "safe/model-slug" limits `shouldBe` Just 16384
          Left err -> expectationFailure ("Expected OpenRouter catalog parse, got " <> err)

        let cacheDir = ws </> "cache"
        bracket
          (lookupEnv "HACH_CACHE_DIR" <* setEnv "HACH_CACHE_DIR" cacheDir)
          (maybe (unsetEnv "HACH_CACHE_DIR") (setEnv "HACH_CACHE_DIR")) $ \_ ->
          withInferenceFixture [reply 200 contaminatedOrPayload] $ \fx -> do
            mgr <- newInferenceManager
            conn <- either fail pure (mkInferenceConnection InterfaceOpenRouter (fixtureBaseUrl fx) (Just orKey))
            fetchedLimits <- fetchOpenRouterModels mgr conn
            fetchedLimits `shouldBe` Just (Map.fromList [("safe/model-ok", 16384), ("safe/model-slug", 16384)])
            let cachePath = cacheDir </> "openrouter-models.json"
            saveOpenRouterModelsCache cachePath (fromMaybe Map.empty fetchedLimits)
            reloaded <- loadOpenRouterModelsCache cachePath
            reloaded `shouldBe` Just (Map.fromList [("safe/model-ok", 16384), ("safe/model-slug", 16384)])
            fmap (Map.member orKey) reloaded `shouldBe` Just False

        let chatBearer = "chatgpt-bearer-canary"
            contaminatedChatPayload = object
              [ "models" .=
                  [ object
                      [ "visibility" .= ("list" :: Text)
                      , "slug" .= chatBearer
                      , "display_name" .= ("Bad Slug" :: Text)
                      ]
                  , object
                      [ "visibility" .= ("list" :: Text)
                      , "slug" .= ("bad-label-model" :: Text)
                      , "display_name" .= ("Label " <> chatBearer)
                      ]
                  , object
                      [ "visibility" .= ("list" :: Text)
                      , "slug" .= ("gpt-5-clean" :: Text)
                      , "display_name" .= ("GPT-5 Clean" :: Text)
                      ]
                  ]
              ]
        modelOptionsWithCredential (Just chatBearer) contaminatedChatPayload
          `shouldBe` Right [("gpt-5-clean", Nothing)]
        let selectedChatModel = maybe "" fst (either (const Nothing) (foldr (\x _ -> Just x) Nothing) (modelOptionsWithCredential (Just chatBearer) contaminatedChatPayload))
        selectedChatModel `shouldBe` "gpt-5-clean"
        let formattedFeedback = formatCriticToolOutput "chatgpt" selectedChatModel "Looks solid"
        formattedFeedback `shouldNotSatisfy` (chatBearer `T.isInfixOf`)
        let telemetryPath = ws </> "chatgpt-catalog-usage.jsonl"
        sink <- newUsageTelemetrySink telemetryPath
        recordTelemetryEvent sink "chatgpt" selectedChatModel
          (EvCriticUsage "chatgpt" selectedChatModel (TokenUsage 10 5 15 0 Nothing))
        telemetryBytes <- TE.decodeUtf8 <$> BS.readFile telemetryPath
        telemetryBytes `shouldNotSatisfy` (chatBearer `T.isInfixOf`)
        telemetryBytes `shouldSatisfy` ("gpt-5-clean" `T.isInfixOf`)

        let shadowPayload = Aeson.encode $ object
              [ "data" .=
                  [ object ["id" .= ("model-A" :: Text), "canonical_slug" .= ("model-B" :: Text), "context_length" .= (8192 :: Int)]
                  , object ["id" .= ("model-B" :: Text), "context_length" .= (512 :: Int)]
                  ]
              ]
        case parseOpenRouterModels shadowPayload of
          Right limits -> do
            Map.lookup "model-A" limits `shouldBe` Just 8192
            Map.lookup "model-B" limits `shouldBe` Just 512
          Left err -> expectationFailure ("Expected shadow payload parse, got " <> err)
        case parseModelCatalog Nothing shadowPayload of
          Just infos -> do
            projectCatalogLimits infos `shouldBe` Map.fromList [("model-A", 8192), ("model-B", 512)]
            conn <- either fail pure (mkInferenceConnection InterfaceOpenRouter openRouterBaseUrl (Just "k-or"))
            let cat = catalogEntriesFor conn infos
            (lookupModelCatalog conn "model-B" cat >>= miContext) `shouldBe` Just 512
            (lookupModelCatalog conn "model-A" cat >>= miContext) `shouldBe` Just 8192
          Nothing -> expectationFailure "Expected parseModelCatalog to decode shadowPayload"

    it "parses exact pico-dollar budgets and rejects huge exponents safely without OOM" $ do
      parseExactUsdPico "8192.000000000001" `shouldBe` Just (MkFixed 8192000000000001)
      parseExactUsdPico "4096" `shouldBe` Just (MkFixed 4096000000000000)
      parseExactUsdPico "4096.000000000001" `shouldBe` Just (MkFixed 4096000000000001)
      parseExactUsdPico "1e1000000" `shouldBe` Nothing
      parseExactUsdPico "1e400" `shouldBe` Nothing
      parseExactUsdPico "-0.01" `shouldBe` Nothing
      parseExactUsdPico "NaN" `shouldBe` Nothing
      parseExactUsdPico "Infinity" `shouldBe` Nothing
      case parseCliArgs ["--max-budget-usd", "8192.000000000001"] of
        Right opts -> optMaxBudgetUsd opts `shouldBe` Just (MkFixed 8192000000000001)
        Left err -> expectationFailure ("Expected exact CLI budget parse, got " <> err)
      parseCliArgs ["--max-budget-usd", "1e1000000"] `shouldSatisfy` isLeft

    it "preserves admitted prompts across >4 visible items, /compact, interruption, save, resume, and Critic consultation" $
      withSandbox $ \ws -> do
        let checkResume compactBeforeEsc = do
              let priorMsgs =
                    [ UserMsg "turn-1", AssistantMsg (Just "reply-1") []
                    , UserMsg "turn-2", AssistantMsg (Just "reply-2") []
                    ]
                  priorItems =
                    [ TiUser "turn-1", TiAssistant "reply-1"
                    , TiUser "turn-2", TiAssistant "reply-2"
                    ]
                  effectivePrompt = "Expanded /review target.hs\n[Additional Context]: Policy-Check-42"
                  st0 = (initialTuiState "primary-m" Nothing)
                    { tsTranscript = transcriptFromList priorItems
                    , tsConversation = priorMsgs
                    , tsCriticHistory = priorMsgs
                    }
                  (stSub, _) = updateTui (EvSubmit "/review target.hs") st0
                  (stAdmitted, _) = updateTui (EvWorker 1 (WorkerAgent (EvPromptAdmitted effectivePrompt))) stSub
                  stPreEsc = if compactBeforeEsc
                    then fst (updateTui (EvSubmit "/compact") stAdmitted)
                    else stAdmitted
                  (stEsc, _) = updateTui (EvUserKey KeyEsc) stPreEsc
                  cancelCount msgs = length [() | AssistantMsg (Just txt) [] <- msgs, txt == "[Turn cancelled by user.]"]
              cancelCount (tsConversation stEsc) `shouldBe` 1
              tsConversation stEsc `shouldContain` [UserMsg effectivePrompt]
              tsCriticHistory stEsc `shouldContain` [UserMsg effectivePrompt]

              (dest, _) <- resolveSessionLoad ws SessionNone >>= either fail pure
              withInferenceFixture
                [ toolCallCompletion [toolCall "c_resume" "critic" (object [])] Nothing
                , completion "Resumed critic verified admitted prompt."
                , completion "Resumed turn done."
                ] $ \fx -> do
                  conn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl fx) (Just "k-resume"))
                  let sid = if compactBeforeEsc then "sess-admit-compact" else "sess-admit-direct"
                  slotRef <- newIORef (TuiSessionSlot sid Nothing 0 (conn, "primary-m", Nothing))
                  saveTuiSessionSlot dest slotRef saveRunSession stEsc
                  mLoaded <- loadWorkspaceSession ws sid
                  loadedMsgs <- maybe (expectationFailure "Expected saved session" >> fail "missing") (pure . snd) mLoaded
                  loadedMsgs `shouldContain` [UserMsg effectivePrompt]
                  cancelCount loadedMsgs `shouldBe` 1

                  env <- newIOEnvWithPermissions defaultIOEnvPermissions conn "primary-m" ws False
                  let cfg = AgentConfig "primary-m" (Just "Sys") (Just 4) Nothing Nothing
                  doneRef <- newIORef Nothing
                  runAgentWorkerWithCriticHistory StandardTools (ioAlgebra env) cfg "Follow up with critic" loadedMsgs loadedMsgs $ \_ ev ->
                    writeIORef doneRef (Just ev)
                  readIORef doneRef `shouldReturn` Just (EvDone "Resumed turn done.")
                  reqs <- fixtureRequests fx
                  case reqs of
                    [_, criticReq, _] -> do
                      case requestJson criticReq >>= jsonAt ["messages"] of
                        Just (Aeson.Array messages) -> do
                          let prompt = T.concat
                                [ txt | msg <- V.toList messages
                                , jsonAt ["role"] msg == Just (Aeson.String "user")
                                , Just (Aeson.String txt) <- [jsonAt ["content"] msg]
                                ]
                          T.count effectivePrompt prompt `shouldBe` 1
                          T.count "[Turn cancelled by user.]" prompt `shouldBe` 1
                        _ -> expectationFailure "Expected messages in the Critic request"
                    other -> expectationFailure ("Expected 3 requests on resumed turn, got " <> show (length other))
        checkResume False
        checkResume True

    it "refreshes active ChatGPT plan during normal /model discovery and fails closed locally when Critic model B is retired" $
      withSandbox $ \ws -> do
        chatConn <- either fail pure (mkInferenceConnection InterfaceChatGPT openAIBaseUrl Nothing)
        let modelA = ("gpt-5-a", Just [EffortLow, EffortMedium])
            modelB = ("gpt-5-b", Just [EffortLow, EffortMedium])
            infoA = ModelInfo "gpt-5-a" Nothing Nothing (Just [EffortLow, EffortMedium])
            infoB = ModelInfo "gpt-5-b" Nothing Nothing (Just [EffortLow, EffortMedium])
            pinnedB = CriticExplicitTarget chatConn "gpt-5-b" (Just EffortLow) EffortExplicit Nothing
        feedRef <- newIORef (Right [modelA, modelB])
        events <- newBChan 32
        env0 <- newIOEnvWithPermissions defaultIOEnvPermissions chatConn "gpt-5-a" ws False
        replaceIOModelCatalog env0 InterfaceChatGPT (icEndpoint chatConn) [infoA, infoB]
        let env = env0 { ioCriticPlan = pinnedB }
        runtime <- newTuiRuntime env "sys" defaultTuiRuntimeHooks
          { trhEvents = Just events
          , trhChatGPTModels = readIORef feedRef
          }
        let st0 = (initialTuiState "gpt-5-a" Nothing)
              { tsProvider = InterfaceChatGPT
              , tsProviderCaps = providerCapabilities InterfaceChatGPT
              , tsCatalogGeneration = 1
              , tsModelCatalogs = Map.singleton InterfaceChatGPT
                  (loadedProviderModels [infoA, infoB] False (icEndpoint chatConn))
              }
        writeIORef feedRef (Right [modelA])
        discoverModels runtime 1
        let drainUntilDone st = do
              mEv <- timeout 5000000 (readBChan events)
              case mEv of
                Nothing -> expectationFailure "Timed out waiting for ChatGPT discovery" >> pure st
                Just ev@(EvModelDiscoveryDone 1) -> applyDiscoveredEvent runtime st ev
                Just ev -> applyDiscoveredEvent runtime st ev >>= drainUntilDone
        stAfter <- drainUntilDone st0
        catAfter <- readIOModelCatalog env
        lookupModelCatalog chatConn "gpt-5-a" catAfter `shouldBe` Just infoA
        lookupModelCatalog chatConn "gpt-5-b" catAfter `shouldBe` Nothing
        let notices = [n | TiNotice n <- transcriptItems (tsTranscript stAfter)]
        any ("Critic model gpt-5-b is no longer available for this ChatGPT plan." `T.isInfixOf`) notices `shouldBe` True
        interpConsultCritic (ioAlgebra env) Nothing [UserMsg "verify local fail-closed after discovery"]
          `shouldReturn` CriticUnavailable "Critic model gpt-5-b is no longer available for this ChatGPT plan."

    it "unifies custom-endpoint OpenRouter TUI startup limits with live Critic resolution and never revives omitted context metadata" $
      withSandbox $ \ws -> do
        let smallCtxPayload = Aeson.encode $ object
              [ "data" .=
                  [ object
                      [ "id" .= ("custom/primary-m" :: Text)
                      , "context_length" .= (1024 :: Int)
                      ]
                  ]
              ]
            earlyMarker = "EARLY-1024-OMIT-MARKER-" <> T.replicate 2500 "a"
            lateMarker = "LATE-1024-KEEP-MARKER"
        withInferenceFixture [reply 200 smallCtxPayload, completion "Bounded 1024 critique"] $ \fx -> do
          conn <- either fail pure (mkInferenceConnection InterfaceOpenRouter (fixtureBaseUrl fx) (Just "k-or-custom"))
          env0 <- newIOEnvWithPermissions defaultIOEnvPermissions conn "custom/primary-m" ws False
          let env = env0 { ioCriticPlan = CriticInheritPrimary Nothing Nothing }
          (provCat, limits) <- initializeTuiCatalog Nothing env Nothing
          Map.lookup "custom/primary-m" limits `shouldBe` Just 1024
          pmEntries provCat `shouldBe` CatalogLoaded [ModelInfo "custom/primary-m" Nothing (Just 1024) Nothing]
          res <- interpConsultCritic (ioAlgebra env) Nothing [UserMsg earlyMarker, UserMsg lateMarker]
          case res of
            CriticFeedback txt _ _ _ -> txt `shouldBe` "Bounded 1024 critique"
            other -> expectationFailure ("Expected CriticFeedback, got " <> show other)
          reqs <- fixtureRequests fx
          case reqs of
            [modelsReq, criticReq] -> do
              crMethod modelsReq `shouldBe` "GET"
              crMethod criticReq `shouldBe` "POST"
              let bodyTxt = TE.decodeUtf8 (crBody criticReq)
              bodyTxt `shouldSatisfy` ("[earlier transcript omitted]" `T.isInfixOf`)
              bodyTxt `shouldNotSatisfy` ("EARLY-1024-OMIT-MARKER-" `T.isInfixOf`)
              bodyTxt `shouldSatisfy` (lateMarker `T.isInfixOf`)
            other -> expectationFailure ("Expected GET /models + POST critic, got " <> show (length other))

          let omittedCatalog = loadedProviderModels [ModelInfo "custom/primary-m" Nothing Nothing Nothing] True (icEndpoint conn)
              stStartup = (initialTuiState "custom/primary-m" Nothing)
                { tsProvider = InterfaceOpenRouter
                , tsModelCatalogs = Map.singleton InterfaceOpenRouter provCat
                , tsModelLimits = limits
                }
          rt <- newTuiRuntime env "sys" defaultTuiRuntimeHooks
          stRefreshed <- applyDiscoveredEvent rt stStartup (EvProviderModels 0 InterfaceOpenRouter omittedCatalog)
          Map.lookup "custom/primary-m" (tsModelLimits stRefreshed) `shouldBe` Nothing
          catRefreshed <- readIOModelCatalog env
          let explicitWithStaleStartupCtx = CriticExplicitTarget conn "custom/primary-m" Nothing EffortDefaulted (Just 1024)
          fmap rcContextWindow (resolveLiveCriticWithCatalog catRefreshed explicitWithStaleStartupCtx conn "custom/primary-m" Nothing)
            `shouldBe` Right Nothing

    it "restores cached effort constraints before validating a timed-out provider-switch probe" $
      withSandbox $ \ws ->
        withInferenceFixture [reply 503 "catalog unavailable"] $ \compatFx -> do
          orConn <- either fail pure (mkInferenceConnection InterfaceOpenRouter openRouterBaseUrl (Just "k-or"))
          compatConn <- either fail pure (mkInferenceConnection InterfaceOpenAICompatible (fixtureBaseUrl compatFx) (Just "k-compat"))
          let knownLowOnly = ModelInfo "critic-m" Nothing (Just 8192) (Just [EffortLow])
              explicitHigh = CriticExplicitTarget compatConn "critic-m" (Just EffortHigh) EffortExplicit Nothing
          envOr0 <- newIOEnvWithPermissions defaultIOEnvPermissions orConn "openrouter/m" ws False
          envCompat0 <- newIOEnvWithPermissions defaultIOEnvPermissions compatConn "critic-m" ws False
          let envOr = envOr0 { ioCriticPlan = explicitHigh }
              envCompat = envCompat0 { ioCriticPlan = explicitHigh }
          rt <- newTuiRuntime envOr "sys" defaultTuiRuntimeHooks
            { trhResolveTarget = Just $ \_ -> pure (Right envCompat)
            }
          let stWithCachedCompat = (initialTuiState "openrouter/m" Nothing)
                { tsProvider = InterfaceOpenRouter
                , tsProviderCaps = providerCapabilities InterfaceOpenRouter
                , tsModelCatalogs = Map.singleton InterfaceOpenAICompatible
                    (loadedProviderModels [knownLowOnly] True (icEndpoint compatConn))
                }
          stAfter <- switchModel rt stWithCachedCompat (ModelTarget InterfaceOpenAICompatible "critic-m")
          tsProvider stAfter `shouldBe` InterfaceOpenRouter
          let notices = [n | TiNotice n <- transcriptItems (tsTranscript stAfter)]
          any ("Critic model critic-m does not support effort high." `T.isInfixOf`) notices `shouldBe` True
