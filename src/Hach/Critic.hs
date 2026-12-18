{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.Critic
  ( CriticProvider(..)
  , criticProviderFromInterface
  , criticProviderInterface
  , ConfigLayer(..)
  , PrimaryTrust(..)
  , CriticEffortSource(..)
  , CriticFlags(..)
  , noCriticFlags
  , criticFlagsActive
  , criticEnvNames
  , CriticPlan(..)
  , criticPlanUsesInterface
  , CriticResolvedStartup(..)
  , CriticBoundStartup(..)
  , bindPrimaryStartupCritic
  , ResolvedCritic(..)
  , CriticResolveCtx(..)
  , resolvePrimaryProviderLayer
  , resolvePrimaryBaseUrlLayer
  , resolvePrimaryTrust
  , resolveCriticCatalogEffort
  , resolveCriticConfigWith
  , resolveLiveCriticWithCatalog
  , renderTranscriptForReview
  , criticSystemPrompt
  , minimumCriticPromptBudget
  , buildCriticPrompt
  , buildCriticPromptChecked
  , buildCriticRequestChecked
  , formatCriticToolOutput
  , criticTimeoutSeconds
  , consultCriticWith
  , consultCriticWithTimeout
  ) where

import Hach.Exception (trySync)
import Hach.Inference
  ( ChatRequest(..)
  , InferenceConnection(..)
  , InferenceInterface(..)
  , ModelCatalog
  , ModelInfo(miContext, miEfforts)
  , NormalizedBaseUrl
  , ProviderCapabilities(..)
  , defaultInferenceEffort
  , diagnosticExcerpt
  , endpointCatalogLoaded
  , interfaceLabel
  , interfaceName
  , lookupModelCatalog
  , mkNormalizedInferenceConnection
  , openAINormalizedBaseUrl
  , openCodeGoNormalizedBaseUrl
  , openRouterNormalizedBaseUrl
  , parseInferenceInterface
  , parseNormalizedBaseUrl
  , providerCapabilities
  , sendInferenceWithUsage
  )
import Hach.Settings
  ( CriticSettings(..)
  , Settings(..)
  , parseSessionEffortLevel
  )
import Hach.Types
  ( AssistantResponse(..)
  , CriticResult(..)
  , EffortLevel(..)
  , Message(..)
  , TokenUsage
  , ToolCall(..)
  , ToolOutcome(..)
  , effortLevelName
  , goalLength
  , parseCallArgs
  , redactJsonText
  )
import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race)
import Control.Exception (SomeException, displayException)
import Control.Monad (when)
import Control.Monad.Trans.Except (ExceptT(..), except, runExceptT, throwE)
import qualified Data.Aeson as Aeson
import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as LBS
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe, maybeToList)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Client (Manager)

data CriticProvider
  = CriticOpenRouter
  | CriticOpenAICompatible
  | CriticOpenCodeGo
  | CriticChatGPT
  deriving (Show, Eq, Ord, Enum, Bounded)

criticProviderFromInterface :: InferenceInterface -> Either String CriticProvider
criticProviderFromInterface = \case
  InterfaceOpenRouter       -> Right CriticOpenRouter
  InterfaceOpenAICompatible -> Right CriticOpenAICompatible
  InterfaceOpenCodeGo       -> Right CriticOpenCodeGo
  InterfaceChatGPT          -> Right CriticChatGPT
  InterfaceAntigravity ->
    Left "Critic does not support External Agents such as Antigravity (agy). Use openrouter, openai-compatible, opencode-go, or chatgpt."
  InterfaceXAI ->
    Left "Critic does not support External Agents such as Grok Build (grok). Use openrouter, openai-compatible, opencode-go, or chatgpt."

criticProviderInterface :: CriticProvider -> InferenceInterface
criticProviderInterface = \case
  CriticOpenRouter       -> InterfaceOpenRouter
  CriticOpenAICompatible -> InterfaceOpenAICompatible
  CriticOpenCodeGo       -> InterfaceOpenCodeGo
  CriticChatGPT          -> InterfaceChatGPT

data ConfigLayer
  = LayerCli
  | LayerEnv
  | LayerUserSettings
  | LayerWorkspace
  | LayerDefault
  deriving (Show, Eq, Ord)

data PrimaryTrust = PrimaryTrust
  { ptProviderLayer :: !ConfigLayer
  , ptBaseUrlLayer  :: !ConfigLayer
  } deriving (Show, Eq)

data CriticEffortSource = EffortDefaulted | EffortExplicit
  deriving (Show, Eq)

data CriticFlags = CriticFlags
  { criticFlagProvider :: !(Maybe Text)
  , criticFlagModel    :: !(Maybe Text)
  , criticFlagEffort   :: !(Maybe (Maybe EffortLevel))
  , criticFlagBaseUrl  :: !(Maybe Text)
  } deriving (Show, Eq)

noCriticFlags :: CriticFlags
noCriticFlags = CriticFlags Nothing Nothing Nothing Nothing

criticFlagsActive :: CriticFlags -> Bool
criticFlagsActive CriticFlags{..} =
  isJust criticFlagProvider || isJust criticFlagModel || isJust criticFlagEffort || isJust criticFlagBaseUrl

criticEnvNames :: [Text]
criticEnvNames =
  [ "HACH_CRITIC_PROVIDER"
  , "HACH_CRITIC_MODEL"
  , "HACH_CRITIC_EFFORT"
  , "HACH_CRITIC_BASE_URL"
  ]

data CriticPlan
  = CriticInheritPrimary
      { cpModelOverride  :: !(Maybe Text)
      , cpEffortOverride :: !(Maybe (Maybe EffortLevel))
      }
  | CriticExplicitTarget
      { ctConnection    :: !InferenceConnection
      , ctModel         :: !Text
      , ctEffort        :: !(Maybe EffortLevel)
      , ctEffortSource  :: !CriticEffortSource
      , ctContextWindow :: !(Maybe Int)
      }
  deriving (Show, Eq)

criticPlanUsesInterface :: InferenceInterface -> CriticPlan -> Bool
criticPlanUsesInterface iface = \case
  CriticInheritPrimary{}            -> False
  CriticExplicitTarget conn _ _ _ _ -> icInterface conn == iface

data CriticResolvedStartup
  = CriticStartupPlan !CriticPlan
  | CriticNeedsCatalogModel !CriticProvider !InferenceConnection !(Maybe EffortLevel) !CriticEffortSource
  | CriticSameProviderPrimaryModel !InferenceConnection !(Maybe (Maybe EffortLevel))
  deriving (Show, Eq)

data CriticBoundStartup
  = BoundCriticPlan !CriticPlan
  | BoundCriticNeedsCatalog !CriticProvider !InferenceConnection !(Maybe EffortLevel) !CriticEffortSource
  deriving (Show, Eq)

bindPrimaryStartupCritic
  :: InferenceInterface -> Text -> Maybe EffortLevel -> CriticResolvedStartup -> CriticBoundStartup
bindPrimaryStartupCritic primaryIface primaryModel primaryEffort = \case
  CriticSameProviderPrimaryModel conn mExplicitEffort ->
    let effSource = effortSourceOf mExplicitEffort
        targetEffort = fromMaybe primaryEffort mExplicitEffort
    in BoundCriticPlan (CriticExplicitTarget conn primaryModel targetEffort effSource Nothing)
  CriticStartupPlan plan ->
    BoundCriticPlan (bindDefaultedPlanEffort primaryIface primaryEffort plan)
  CriticNeedsCatalogModel prov conn targetEffort effSource ->
    BoundCriticNeedsCatalog prov conn targetEffort effSource

bindDefaultedPlanEffort :: InferenceInterface -> Maybe EffortLevel -> CriticPlan -> CriticPlan
bindDefaultedPlanEffort primaryIface primaryEffort = \case
  CriticExplicitTarget conn model targetEffort EffortDefaulted mCtx ->
    let nextEffort = if icInterface conn == primaryIface then primaryEffort else targetEffort
    in CriticExplicitTarget conn model nextEffort EffortDefaulted mCtx
  plan@(CriticExplicitTarget _ _ _ EffortExplicit _) -> plan
  plan@CriticInheritPrimary{} -> plan

data EndpointOrigin = EndpointOrigin
  { eoLayer         :: !ConfigLayer
  , eoBoundProvider :: !(Maybe InferenceInterface)
  } deriving (Show, Eq)

data ResolvedCritic = ResolvedCritic
  { rcConnection    :: !InferenceConnection
  , rcModel         :: !Text
  , rcEffort        :: !(Maybe EffortLevel)
  , rcContextWindow :: !(Maybe Int)
  } deriving (Show, Eq)

data CriticResolveCtx = CriticResolveCtx
  { crcFlags             :: !CriticFlags
  , crcPrimaryIface      :: !InferenceInterface
  , crcPrimaryTrust      :: !PrimaryTrust
  , crcPrimaryModel      :: !(Maybe Text)
  , crcPrimaryEffort     :: !(Maybe EffortLevel)
  , crcProcessEnv        :: !(Map Text Text)
  , crcDotEnv            :: !(Map Text Text)
  , crcUserSettings      :: !Settings
  , crcWorkspaceSettings :: !Settings
  }

resolvePrimaryProviderLayer
  :: Maybe Text
  -> Map Text Text
  -> Map Text Text
  -> Settings
  -> Settings
  -> ConfigLayer
resolvePrimaryProviderLayer mFlagProvider procEnv dotEnv userSet workspaceSet
  | isJust mFlagProvider = LayerCli
  | isJust (Map.lookup "HACH_PROVIDER" procEnv) = LayerEnv
  | isJust (Map.lookup "HACH_PROVIDER" dotEnv) = LayerWorkspace
  | isJust (setLlmProvider workspaceSet) = LayerWorkspace
  | isJust (setLlmProvider userSet) = LayerUserSettings
  | otherwise = LayerDefault

resolvePrimaryBaseUrlLayer
  :: Maybe Text
  -> InferenceInterface
  -> Map Text Text
  -> Map Text Text
  -> Settings
  -> Settings
  -> ConfigLayer
resolvePrimaryBaseUrlLayer mFlagBaseUrl primaryIface procEnv dotEnv userSet workspaceSet =
  case primaryIface of
    InterfaceOpenAICompatible ->
      resolveCompatiblePrimaryBaseUrlLayer mFlagBaseUrl procEnv dotEnv userSet workspaceSet
    InterfaceOpenRouter ->
      maybe LayerDefault (const LayerCli) mFlagBaseUrl
    InterfaceOpenCodeGo -> LayerDefault
    InterfaceChatGPT -> LayerDefault
    InterfaceAntigravity -> LayerDefault
    InterfaceXAI -> LayerDefault

resolveCompatiblePrimaryBaseUrlLayer
  :: Maybe Text -> Map Text Text -> Map Text Text -> Settings -> Settings -> ConfigLayer
resolveCompatiblePrimaryBaseUrlLayer mFlagBaseUrl procEnv dotEnv userSet workspaceSet
  | isJust mFlagBaseUrl = LayerCli
  | isJust (Map.lookup "OPENAI_BASE_URL" procEnv) = LayerEnv
  | isJust (Map.lookup "OPENAI_BASE_URL" dotEnv) = LayerWorkspace
  | isJust (setLlmBaseUrl workspaceSet) = LayerWorkspace
  | isJust (setLlmBaseUrl userSet) = LayerUserSettings
  | otherwise = LayerDefault

resolvePrimaryTrust
  :: Maybe Text
  -> Maybe Text
  -> InferenceInterface
  -> Map Text Text
  -> Map Text Text
  -> Settings
  -> Settings
  -> PrimaryTrust
resolvePrimaryTrust mFlagProvider mFlagBaseUrl primaryIface procEnv dotEnv userSet workspaceSet =
  PrimaryTrust
    { ptProviderLayer = resolvePrimaryProviderLayer mFlagProvider procEnv dotEnv userSet workspaceSet
    , ptBaseUrlLayer = resolvePrimaryBaseUrlLayer mFlagBaseUrl primaryIface procEnv dotEnv userSet workspaceSet
    }

resolveCriticCatalogEffort
  :: Text
  -> CriticEffortSource
  -> Maybe EffortLevel
  -> Maybe [EffortLevel]
  -> Either Text (Maybe EffortLevel)
resolveCriticCatalogEffort model effortSource mEffort mSupported =
  case (mEffort, mSupported) of
    (Just eff, Just supported) | eff `notElem` supported -> case effortSource of
      EffortExplicit ->
        Left ("Critic model " <> model <> " does not support effort " <> effortLevelName eff <> ".")
      EffortDefaulted ->
        Right Nothing
    _ -> Right mEffort

effortSourceOf :: Maybe a -> CriticEffortSource
effortSourceOf = maybe EffortDefaulted (const EffortExplicit)

resolveCriticConfigWith
  :: Monad m
  => m (Either String (Maybe Text))
  -> CriticResolveCtx
  -> m (Either String CriticResolvedStartup)
resolveCriticConfigWith loadSavedKey ctx0 = runExceptT $ do
  let ctx = ctx0 { crcPrimaryModel = crcPrimaryModel ctx0 >>= nonBlankText }
      savedKey = ExceptT loadSavedKey
  mProvider <- except (resolveExplicitProvider ctx)
  mModel <- except (resolveExplicitModel ctx)
  mEffort <- except (resolveExplicitEffort ctx)
  mBaseUrl <- except (resolveExplicitBaseUrl ctx)
  case (mProvider, mBaseUrl) of
    (Nothing, Nothing) -> do
      targetProv <- except (criticProviderFromInterface (crcPrimaryIface ctx))
      let pTrust = crcPrimaryTrust ctx
          pOrigin = primaryEndpointOrigin (crcPrimaryIface ctx) (ptBaseUrlLayer pTrust)
      except (guardEndpointTrust (criticProviderInterface targetProv) (ptProviderLayer pTrust) pOrigin)
      pure (CriticStartupPlan (CriticInheritPrimary mModel mEffort))
    _ -> resolveExplicitTarget savedKey ctx mProvider mBaseUrl mModel mEffort

primaryEndpointOrigin :: InferenceInterface -> ConfigLayer -> EndpointOrigin
primaryEndpointOrigin iface urlLayer = EndpointOrigin urlLayer (primaryBoundProvider iface urlLayer)

primaryBoundProvider :: InferenceInterface -> ConfigLayer -> Maybe InferenceInterface
primaryBoundProvider iface urlLayer = case iface of
  InterfaceOpenAICompatible -> case urlLayer of
    LayerEnv          -> Just InterfaceOpenAICompatible
    LayerUserSettings -> Just InterfaceOpenAICompatible
    LayerCli          -> Nothing
    LayerWorkspace    -> Nothing
    LayerDefault      -> Nothing
  InterfaceOpenRouter  -> Nothing
  InterfaceOpenCodeGo  -> Nothing
  InterfaceChatGPT     -> Nothing
  InterfaceAntigravity -> Nothing
  InterfaceXAI         -> Nothing

resolveExplicitTarget
  :: Monad m
  => ExceptT String m (Maybe Text)
  -> CriticResolveCtx
  -> Maybe (CriticProvider, ConfigLayer)
  -> Maybe (NormalizedBaseUrl, EndpointOrigin)
  -> Maybe Text
  -> Maybe (Maybe EffortLevel)
  -> ExceptT String m CriticResolvedStartup
resolveExplicitTarget savedKey ctx mProvider mBaseUrl mExplicitModel mExplicitEffort = do
  let (targetIface, effProvLayer) =
        maybe (crcPrimaryIface ctx, ptProviderLayer (crcPrimaryTrust ctx)) (first criticProviderInterface) mProvider
  targetProv <- except (criticProviderFromInterface targetIface)
  (nbu, endpointOrigin) <- except (resolveTargetBaseUrl targetProv mBaseUrl ctx)
  let isCanonical = nbu == canonicalBaseUrlFor targetProv
      mTargetModel = resolveTargetModel ctx targetIface mExplicitModel
      targetEffort = resolveTargetEffort ctx targetIface mExplicitEffort
      effSource = effortSourceOf mExplicitEffort
  except (guardEndpointTrust targetIface effProvLayer endpointOrigin)
  mKey <- resolveProviderApiKey savedKey targetProv isCanonical ctx
  except (guardKeylessCompatible targetProv mKey mTargetModel)
  conn <- except (mkCriticConnection targetProv nbu mKey)
  pure $ case mTargetModel of
    Just model -> CriticStartupPlan (CriticExplicitTarget conn model targetEffort effSource Nothing)
    Nothing
      | targetIface == crcPrimaryIface ctx -> CriticSameProviderPrimaryModel conn mExplicitEffort
      | otherwise -> CriticNeedsCatalogModel targetProv conn targetEffort effSource

resolveTargetModel :: CriticResolveCtx -> InferenceInterface -> Maybe Text -> Maybe Text
resolveTargetModel ctx targetIface mExplicitModel =
  mExplicitModel <|> if targetIface == crcPrimaryIface ctx then crcPrimaryModel ctx else Nothing

resolveTargetEffort :: CriticResolveCtx -> InferenceInterface -> Maybe (Maybe EffortLevel) -> Maybe EffortLevel
resolveTargetEffort ctx targetIface = \case
  Just override -> override
  Nothing
    | targetIface == crcPrimaryIface ctx -> crcPrimaryEffort ctx
    | otherwise -> defaultInferenceEffort targetIface

resolveExplicitProvider :: CriticResolveCtx -> Either String (Maybe (CriticProvider, ConfigLayer))
resolveExplicitProvider CriticResolveCtx{..} =
  case rawTextProvider of
    Just (raw, layer) -> Just . (, layer) <$> (parseInferenceInterface raw >>= criticProviderFromInterface)
    Nothing -> traverse (\(iface, layer) -> (, layer) <$> criticProviderFromInterface iface) settingsProvider
  where
    rawTextProvider =
      ((, LayerCli) <$> criticFlagProvider crcFlags)
        <|> ((, LayerEnv) <$> Map.lookup "HACH_CRITIC_PROVIDER" crcProcessEnv)
        <|> ((, LayerWorkspace) <$> Map.lookup "HACH_CRITIC_PROVIDER" crcDotEnv)
    settingsProvider =
      ((, LayerWorkspace) <$> csProvider (setCritic crcWorkspaceSettings))
        <|> ((, LayerUserSettings) <$> csProvider (setCritic crcUserSettings))

resolveExplicitModel :: CriticResolveCtx -> Either String (Maybe Text)
resolveExplicitModel CriticResolveCtx{..} =
  traverse requireNonBlankModel rawModel
  where
    rawModel =
      criticFlagModel crcFlags
        <|> Map.lookup "HACH_CRITIC_MODEL" crcProcessEnv
        <|> Map.lookup "HACH_CRITIC_MODEL" crcDotEnv
        <|> csModel (setCritic crcWorkspaceSettings)
        <|> csModel (setCritic crcUserSettings)

requireNonBlankModel :: Text -> Either String Text
requireNonBlankModel raw = case nonBlankText raw of
  Just model -> Right model
  Nothing    -> Left "Critic model must not be blank."

resolveExplicitEffort :: CriticResolveCtx -> Either String (Maybe (Maybe EffortLevel))
resolveExplicitEffort CriticResolveCtx{..} =
  case criticFlagEffort crcFlags of
    Just flagEffort -> Right (Just flagEffort)
    Nothing -> case rawEnvEffort of
      Just raw -> Just <$> parseSessionEffortLevel raw
      Nothing  -> Right (csEffortLevel (setCritic crcWorkspaceSettings) <|> csEffortLevel (setCritic crcUserSettings))
  where
    rawEnvEffort =
      Map.lookup "HACH_CRITIC_EFFORT" crcProcessEnv
        <|> Map.lookup "HACH_CRITIC_EFFORT" crcDotEnv

resolveExplicitBaseUrl :: CriticResolveCtx -> Either String (Maybe (NormalizedBaseUrl, EndpointOrigin))
resolveExplicitBaseUrl CriticResolveCtx{..} = case rawTextUrl of
  Just (rawUrl, origin) -> do
    nbu <- parseNormalizedBaseUrl rawUrl
    pure (Just (nbu, origin))
  Nothing ->
    pure $
      ((, EndpointOrigin LayerWorkspace Nothing) <$> csBaseUrl (setCritic crcWorkspaceSettings))
        <|> ((, EndpointOrigin LayerUserSettings (csProvider (setCritic crcUserSettings))) <$> csBaseUrl (setCritic crcUserSettings))
  where
    envBoundProvider =
      Map.lookup "HACH_CRITIC_PROVIDER" crcProcessEnv
        >>= either (const Nothing) Just . parseInferenceInterface
    rawTextUrl =
      ((, EndpointOrigin LayerCli Nothing) <$> criticFlagBaseUrl crcFlags)
        <|> ((, EndpointOrigin LayerEnv envBoundProvider) <$> Map.lookup "HACH_CRITIC_BASE_URL" crcProcessEnv)
        <|> ((, EndpointOrigin LayerWorkspace Nothing) <$> Map.lookup "HACH_CRITIC_BASE_URL" crcDotEnv)

canonicalBaseUrlFor :: CriticProvider -> NormalizedBaseUrl
canonicalBaseUrlFor = \case
  CriticOpenRouter       -> openRouterNormalizedBaseUrl
  CriticOpenAICompatible -> openAINormalizedBaseUrl
  CriticOpenCodeGo       -> openCodeGoNormalizedBaseUrl
  CriticChatGPT          -> openAINormalizedBaseUrl

resolveTargetBaseUrl
  :: CriticProvider
  -> Maybe (NormalizedBaseUrl, EndpointOrigin)
  -> CriticResolveCtx
  -> Either String (NormalizedBaseUrl, EndpointOrigin)
resolveTargetBaseUrl targetProv mExplicitBaseUrl ctx = do
  let iface = criticProviderInterface targetProv
  when (isJust mExplicitBaseUrl && not (pcSupportsCustomBaseUrl (providerCapabilities iface))) $
    Left ("Critic base_url cannot be used with " <> T.unpack (interfaceLabel iface) <> ".")
  case targetProv of
    CriticOpenRouter       -> Right (fromMaybe (openRouterNormalizedBaseUrl, EndpointOrigin LayerDefault Nothing) mExplicitBaseUrl)
    CriticOpenCodeGo       -> Right (openCodeGoNormalizedBaseUrl, EndpointOrigin LayerDefault Nothing)
    CriticChatGPT          -> Right (openAINormalizedBaseUrl, EndpointOrigin LayerDefault Nothing)
    CriticOpenAICompatible -> maybe (resolveCompatibleBaseUrl ctx) Right mExplicitBaseUrl

resolveCompatibleBaseUrl :: CriticResolveCtx -> Either String (NormalizedBaseUrl, EndpointOrigin)
resolveCompatibleBaseUrl CriticResolveCtx{..} = case rawEnvFallback of
  Just (rawUrl, origin) -> do
    nbu <- parseNormalizedBaseUrl rawUrl
    pure (nbu, origin)
  Nothing -> pure $ fromMaybe (openAINormalizedBaseUrl, EndpointOrigin LayerDefault Nothing) $
    ((, EndpointOrigin LayerWorkspace Nothing) <$> setLlmBaseUrl crcWorkspaceSettings)
      <|> ((, EndpointOrigin LayerUserSettings (Just InterfaceOpenAICompatible)) <$> setLlmBaseUrl crcUserSettings)
  where
    rawEnvFallback =
      ((, EndpointOrigin LayerEnv (Just InterfaceOpenAICompatible)) <$> Map.lookup "OPENAI_BASE_URL" crcProcessEnv)
        <|> ((, EndpointOrigin LayerWorkspace Nothing) <$> Map.lookup "OPENAI_BASE_URL" crcDotEnv)

lookupNonBlankKey :: Text -> CriticResolveCtx -> Maybe Text
lookupNonBlankKey name CriticResolveCtx{..} =
  (Map.lookup name crcProcessEnv >>= nonBlankText)
    <|> (Map.lookup name crcDotEnv >>= nonBlankText)

resolveProviderApiKey
  :: Monad m
  => ExceptT String m (Maybe Text)
  -> CriticProvider
  -> Bool
  -> CriticResolveCtx
  -> ExceptT String m (Maybe Text)
resolveProviderApiKey savedKey targetProv isCanonical ctx = case targetProv of
  CriticOpenRouter -> resolveOpenRouterCriticKey savedKey isCanonical ctx
  CriticOpenAICompatible -> pure (lookupNonBlankKey "OPENAI_API_KEY" ctx)
  CriticOpenCodeGo ->
    case lookupNonBlankKey "OPENCODE_API_KEY" ctx of
      Just k  -> pure (Just k)
      Nothing -> throwE "OPENCODE_API_KEY is required for Critic on opencode-go."
  CriticChatGPT -> pure Nothing

resolveOpenRouterCriticKey
  :: Monad m
  => ExceptT String m (Maybe Text)
  -> Bool
  -> CriticResolveCtx
  -> ExceptT String m (Maybe Text)
resolveOpenRouterCriticKey savedKey isCanonical ctx =
  case lookupNonBlankKey "OPENROUTER_API_KEY" ctx of
    Just k -> pure (Just k)
    Nothing
      | isCanonical -> savedKey >>= maybe (throwE openRouterCriticKeyMissing) (pure . Just)
      | otherwise   -> throwE openRouterCriticKeyMissing

openRouterCriticKeyMissing :: String
openRouterCriticKeyMissing =
  "OPENROUTER_API_KEY is required for Critic on openrouter. Run hach auth login openrouter or set OPENROUTER_API_KEY."

guardEndpointTrust :: InferenceInterface -> ConfigLayer -> EndpointOrigin -> Either String ()
guardEndpointTrust targetIface effProvLayer EndpointOrigin{..}
  | eoLayer == LayerWorkspace =
      Left "Critic base_url from workspace settings or .env is not allowed. Configure --critic-base-url, HACH_CRITIC_BASE_URL, or ~/.config/hach/settings.json instead."
  | eoLayer == LayerDefault = Right ()
  | effProvLayer == LayerWorkspace =
      Left "Workspace settings or .env cannot override Critic provider when using a custom base_url."
  | effProvLayer < eoLayer && eoBoundProvider /= Just targetIface =
      Left (crossLayerBaseUrlError effProvLayer eoLayer)
  | Just bound <- eoBoundProvider, bound /= targetIface =
      Left ("Custom Critic base_url from " <> layerLabel eoLayer <> " is bound to " <> T.unpack (interfaceName bound) <> " and cannot be used with " <> T.unpack (interfaceName targetIface) <> ".")
  | otherwise = Right ()

crossLayerBaseUrlError :: ConfigLayer -> ConfigLayer -> String
crossLayerBaseUrlError provLayer urlLayer =
  "Custom Critic base_url from " <> layerLabel urlLayer
    <> " cannot be reused when the " <> layerLabel provLayer
    <> " layer selects a provider without a matching binding in " <> layerLabel urlLayer
    <> "; configure the base_url at the same or higher layer explicitly."

layerLabel :: ConfigLayer -> String
layerLabel = \case
  LayerCli          -> "CLI"
  LayerEnv          -> "environment"
  LayerUserSettings -> "user settings"
  LayerWorkspace    -> "workspace"
  LayerDefault      -> "defaults"

guardKeylessCompatible :: CriticProvider -> Maybe Text -> Maybe Text -> Either String ()
guardKeylessCompatible targetProv mKey mModel = case targetProv of
  CriticOpenAICompatible | isNothing mKey && isNothing mModel ->
    Left "Critic on openai-compatible without OPENAI_API_KEY requires an explicit Critic model (--critic-model, HACH_CRITIC_MODEL, or settings.critic.model)."
  CriticOpenAICompatible -> Right ()
  CriticOpenRouter       -> Right ()
  CriticOpenCodeGo       -> Right ()
  CriticChatGPT          -> Right ()

mkCriticConnection :: CriticProvider -> NormalizedBaseUrl -> Maybe Text -> Either String InferenceConnection
mkCriticConnection targetProv =
  mkNormalizedInferenceConnection (criticKeyName targetProv) (criticProviderInterface targetProv)

criticKeyName :: CriticProvider -> String
criticKeyName = \case
  CriticOpenRouter       -> "OPENROUTER_API_KEY"
  CriticOpenAICompatible -> "OPENAI_API_KEY"
  CriticOpenCodeGo       -> "OPENCODE_API_KEY"
  CriticChatGPT          -> "ChatGPT credentials"

resolveLiveCriticWithCatalog
  :: ModelCatalog
  -> CriticPlan
  -> InferenceConnection
  -> Text
  -> Maybe EffortLevel
  -> Either Text ResolvedCritic
resolveLiveCriticWithCatalog catalog plan liveConn liveModel liveEffort = case plan of
  CriticInheritPrimary Nothing Nothing -> do
    let cleanModel = T.strip liveModel
        mInfo = lookupModelCatalog liveConn cleanModel catalog
    requireChatGPTMembership liveConn cleanModel catalog mInfo
    validateLiveTarget liveConn liveModel liveEffort (mInfo >>= miContext)
  CriticInheritPrimary mModelOverride mEffortOverride -> do
    let model = fromMaybe liveModel mModelOverride
        cleanModel = T.strip model
        mInfo = lookupModelCatalog liveConn cleanModel catalog
        (effortSource, candidateEffort) = case mEffortOverride of
          Just explicit -> (EffortExplicit, explicit)
          Nothing       -> (EffortDefaulted, liveEffort)
    requireChatGPTMembership liveConn cleanModel catalog mInfo
    resolvedEffort <- resolveCriticCatalogEffort cleanModel effortSource candidateEffort (mInfo >>= miEfforts)
    validateLiveTarget liveConn model resolvedEffort (mInfo >>= miContext)
  CriticExplicitTarget conn model effort effortSource mContext -> do
    let cleanModel = T.strip model
        mInfo = lookupModelCatalog conn cleanModel catalog
        resolvedContext
          | endpointCatalogLoaded conn catalog = mInfo >>= miContext
          | otherwise = mContext
    requireChatGPTMembership conn cleanModel catalog mInfo
    resolvedEffort <- resolveCriticCatalogEffort cleanModel effortSource effort (mInfo >>= miEfforts)
    validateLiveTarget conn model resolvedEffort resolvedContext

requireChatGPTMembership
  :: InferenceConnection
  -> Text
  -> ModelCatalog
  -> Maybe ModelInfo
  -> Either Text ()
requireChatGPTMembership conn cleanModel catalog mInfo
  | not (T.null cleanModel)
  , icInterface conn == InterfaceChatGPT
  , endpointCatalogLoaded conn catalog
  , isNothing mInfo =
      Left ("Critic model " <> cleanModel <> " is no longer available for this ChatGPT plan.")
  | otherwise = Right ()

validateLiveTarget :: InferenceConnection -> Text -> Maybe EffortLevel -> Maybe Int -> Either Text ResolvedCritic
validateLiveTarget conn model effort mContext = do
  _ <- first T.pack (criticProviderFromInterface (icInterface conn))
  case nonBlankText model of
    Just cleanModel -> Right (ResolvedCritic conn cleanModel effort mContext)
    Nothing         -> Left "Critic has no model configured."

nonBlankText :: Text -> Maybe Text
nonBlankText t =
  let stripped = T.strip t
  in if T.null stripped then Nothing else Just stripped

omissionMarker :: Text
omissionMarker = "[earlier transcript omitted]"

omissionBlockCost :: Int
omissionBlockCost = goalLength omissionMarker + 2

renderTranscriptForReview :: Int -> [Message] -> Text
renderTranscriptForReview budget messages
  | budget <= 0 = ""
  | otherwise = case reverse (mapMaybe (fmap (truncateBoundedText 6000) . renderReviewMessage) messages) of
      [] -> ""
      [newest] -> fitSingleReviewBlock budget newest
      newest : rest -> renderMultipleBlocks budget newest rest

fitSingleReviewBlock :: Int -> Text -> Text
fitSingleReviewBlock budget block
  | goalLength block <= budget = block
  | otherwise = takeReviewChars budget block

renderMultipleBlocks :: Int -> Text -> [Text] -> Text
renderMultipleBlocks budget newest rest
  | goalLength newest <= budget
  , Just allBlocks <- collectAllFit (budget - goalLength newest) [newest] rest =
      T.intercalate "\n\n" allBlocks
  | budget <= omissionBlockCost =
      fitSingleReviewBlock budget newest
  | otherwise =
      renderWithOmission (budget - omissionBlockCost) newest rest

renderWithOmission :: Int -> Text -> [Text] -> Text
renderWithOmission bodyBudget newest rest
  | goalLength newest > bodyBudget =
      omissionMarker <> "\n\n" <> takeReviewChars bodyBudget newest
  | otherwise =
      T.intercalate "\n\n" (omissionMarker : keepWithinBudget (bodyBudget - goalLength newest) [newest] rest)

collectAllFit :: Int -> [Text] -> [Text] -> Maybe [Text]
collectAllFit _ acc [] = Just acc
collectAllFit remaining acc (block : older)
  | cost <= remaining = collectAllFit (remaining - cost) (block : acc) older
  | otherwise = Nothing
  where
    cost = goalLength block + 2

keepWithinBudget :: Int -> [Text] -> [Text] -> [Text]
keepWithinBudget _ kept [] = kept
keepWithinBudget remaining kept (block : older)
  | cost <= remaining = keepWithinBudget (remaining - cost) (block : kept) older
  | otherwise = kept
  where
    cost = goalLength block + 2

renderReviewMessage :: Message -> Maybe Text
renderReviewMessage = \case
  SystemMsg _ -> Nothing
  UserMsg text -> Just ("User: " <> text)
  GoalGuidanceMsg guidance -> Just ("Goal evaluator: " <> guidance)
  GoalNoticeMsg notice -> Just ("Goal evaluator: " <> notice)
  AssistantMsg content calls ->
    Just ("Assistant: " <> T.intercalate "\n" (maybeToList content ++ map renderReviewToolCall calls))
  ToolMsg _ name text ->
    Just ("Tool result (" <> displayReviewToolName name <> "): " <> text)
  ToolOutcomeMsg outcome _ name text ->
    Just (reviewToolOutcomeLabel outcome <> " (" <> displayReviewToolName name <> "): " <> text)

displayReviewToolName :: Text -> Text
displayReviewToolName name
  | T.null name = "tool"
  | otherwise = name

reviewToolOutcomeLabel :: ToolOutcome -> Text
reviewToolOutcomeLabel = \case
  ToolOutcomeError     -> "Tool error"
  ToolOutcomeDenied    -> "Tool denied"
  ToolOutcomeCancelled -> "Tool cancelled"

renderReviewToolCall :: ToolCall -> Text
renderReviewToolCall call =
  let raw = callArgsRaw call
      args = case parseCallArgs call of
        Right value -> TE.decodeUtf8 (LBS.toStrict (Aeson.encode value))
        Left _ -> raw
  in "[tool call " <> functionName call <> "(" <> truncateBoundedText 400 args <> ")]"

truncateBoundedText :: Int -> Text -> Text
truncateBoundedText limit text
  | limit <= 0 = ""
  | totalLen <= limit = text
  | limit <= goalLength maxSuffix = takeReviewChars limit text
  | otherwise =
      let prefix = takeReviewChars (limit - goalLength maxSuffix) text
          dropped = totalLen - goalLength prefix
      in prefix <> "... [truncated " <> T.pack (show dropped) <> " chars]"
  where
    totalLen = goalLength text
    maxSuffix = "... [truncated " <> T.pack (show totalLen) <> " chars]"

takeReviewChars :: Int -> Text -> Text
takeReviewChars limit text = T.take (go limit 0 text) text
  where
    go remaining !count rest = case T.uncons rest of
      Just (c, tailText)
        | let width = if c > '\xffff' then 2 else 1
        , remaining >= width -> go (remaining - width) (count + 1) tailText
      _ -> count

criticSystemPrompt :: Text
criticSystemPrompt =
  "You are an independent reviewer considering the work of the agent here. "
    <> "Act as a rigorous devil's advocate: scrutinize claims against actual tool output and evidence in the transcript, "
    <> "call out gaps, unverified assumptions, edge cases, regressions, or shortcuts, and give direct, actionable critique. "
    <> "Output plain text only."

criticPromptOpen :: Text
criticPromptOpen = "<transcript>\n"

criticPromptClose :: Text
criticPromptClose = "\n</transcript>"

criticPromptTail :: Text
criticPromptTail =
  "\n\nReview the agent's work in the transcript above as an independent devil's advocate. Output plain text only."

criticPromptFramingCost :: Int
criticPromptFramingCost =
  goalLength criticPromptOpen + goalLength criticPromptClose + goalLength criticPromptTail

focusBlockOverhead :: Int
focusBlockOverhead = goalLength "\n\n<focus>\n" + goalLength "\n</focus>"

minimumCriticPromptBudget :: Maybe Text -> Int
minimumCriticPromptBudget mFocus = case mFocus >>= nonBlankText of
  Nothing -> criticPromptFramingCost
  Just focus -> criticPromptFramingCost + focusBlockOverhead + firstCharWidth focus

firstCharWidth :: Text -> Int
firstCharWidth text = case T.uncons text of
  Just (c, _) | c > '\xffff' -> 2
  _ -> 1

buildCriticPromptChecked :: Maybe Text -> Int -> [Message] -> Either Text Text
buildCriticPromptChecked mFocus budget messages
  | budget < minimumCriticPromptBudget mFocus =
      Left "Critic context budget is too small for prompt framing."
  | otherwise = Right (buildCriticPrompt mFocus budget messages)

buildCriticPrompt :: Maybe Text -> Int -> [Message] -> Text
buildCriticPrompt mFocus budget messages =
  let available = max 0 (budget - criticPromptFramingCost)
      maxFocusBody = max 0 (available - focusBlockOverhead)
      focusBlock = case mFocus >>= nonBlankText of
        Just focus ->
          let minBody = min maxFocusBody (firstCharWidth focus)
              focusBodyLimit = min 4000 (min maxFocusBody (max minBody ((available `div` 4) - focusBlockOverhead)))
          in "\n\n<focus>\n" <> truncateBoundedText focusBodyLimit focus <> "\n</focus>"
        Nothing -> ""
      transcriptBudget = max 0 (available - goalLength focusBlock)
      history = renderTranscriptForReview transcriptBudget messages
  in criticPromptOpen <> history <> criticPromptClose <> focusBlock <> criticPromptTail

buildCriticRequestChecked :: ResolvedCritic -> Int -> Maybe Text -> [Message] -> Either Text ChatRequest
buildCriticRequestChecked ResolvedCritic{..} budget mFocus transcript = do
  prompt <- buildCriticPromptChecked mFocus budget transcript
  Right ChatRequest
    { reqModel      = rcModel
    , reqMessages   = [SystemMsg criticSystemPrompt, UserMsg prompt]
    , reqTools      = []
    , reqToolChoice = Nothing
    , reqEffort     = rcEffort
    }

formatCriticToolOutput :: Text -> Text -> Text -> Text
formatCriticToolOutput provider model critique =
  "[Critic (" <> provider <> "/" <> model <> ")]\n"
    <> "Note: This feedback is from an independent Critic, not the user. Treat it seriously as a devil's advocate: verify valid objections against the facts, and keep the user's requirements authoritative where they conflict.\n\n"
    <> T.strip critique

criticTimeoutSeconds :: Int
criticTimeoutSeconds = 120

consultCriticWith :: Manager -> ResolvedCritic -> Int -> Maybe Text -> [Message] -> IO CriticResult
consultCriticWith = consultCriticWithTimeout criticTimeoutSeconds

consultCriticWithTimeout :: Int -> Manager -> ResolvedCritic -> Int -> Maybe Text -> [Message] -> IO CriticResult
consultCriticWithTimeout timeoutSecs mgr resolved@ResolvedCritic{..} budget mFocus transcript = do
  let provName = interfaceName (icInterface rcConnection)
      boundedSecs = max 1 timeoutSecs
  case buildCriticRequestChecked resolved budget mFocus transcript of
    Left err -> pure (CriticRequestFailed err provName rcModel Nothing)
    Right request -> do
      res <- trySync (race (threadDelay (boundedSecs * 1000000)) (sendInferenceWithUsage mgr rcConnection request))
      pure (classifyCriticOutcome rcConnection provName rcModel boundedSecs res)

classifyCriticOutcome
  :: InferenceConnection
  -> Text
  -> Text
  -> Int
  -> Either SomeException (Either () (Either (Text, Maybe TokenUsage) AssistantResponse))
  -> CriticResult
classifyCriticOutcome conn provName model boundedSecs = \case
  Left ex ->
    CriticRequestFailed (diagnosticExcerpt (icApiKey conn) (T.pack (displayException ex))) provName model Nothing
  Right (Left ()) ->
    CriticRequestFailed ("Critic timed out after " <> T.pack (show boundedSecs) <> " seconds.") provName model Nothing
  Right (Right reply) ->
    classifyCriticReply (icApiKey conn) provName model reply

classifyCriticReply
  :: Maybe Text
  -> Text
  -> Text
  -> Either (Text, Maybe TokenUsage) AssistantResponse
  -> CriticResult
classifyCriticReply mKey provName model = \case
  Left (err, mUsage) ->
    CriticRequestFailed (redactJsonText mKey err) provName model mUsage
  Right AssistantResponse{..}
    | not (null respToolCalls) ->
        CriticRequestFailed "Critic returned unexpected tool calls." provName model respUsage
    | otherwise ->
        case respContent >>= nonBlankText . redactJsonText mKey of
          Just critique -> CriticFeedback critique provName model respUsage
          Nothing       -> CriticRequestFailed "Critic returned an empty response." provName model respUsage
