{-# LANGUAGE OverloadedStrings #-}

module Hach.GoldenSpec (spec, assertGolden) where

import Brick.Types (BrickEvent(..), Location(..))
import Brick.AttrMap (AttrMap)
import qualified Brick.Main as M
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Either (isLeft, isRight)
import Data.Functor.Identity (runIdentity)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, mapMaybe)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import qualified Data.Vector as V
import qualified Graphics.Vty as Vty
import qualified Graphics.Vty.PictureToSpans as PTS
import qualified Graphics.Vty.Span as Span
import Hach.Antigravity.Protocol
  ( AcpError (..)
  , AcpIncoming (..)
  , AcpPermissionOption (..)
  , AcpPermissionRequest (..)
  , AcpSessionUpdate (..)
  , AcpToolCallData (..)
  , JsonRpcId (..)
  , parseAcpMessage
  , renderAcpError
  )
import Hach.CLI
  ( CliOptions (..)
  , OutputFormat (..)
  , cliHelpText
  , defaultCliOptions
  , parseCliArgs
  , parsePermMode
  , validateProviderOptions
  )
import Hach.ChatGPT.Responses
  ( encodeResponsesRequest
  , responsesHttpError
  )
import Hach.Critic
  ( ConfigLayer (..)
  , CriticEffortSource (..)
  , CriticFlags (..)
  , CriticPlan (..)
  , CriticResolveCtx (..)
  , CriticResolvedStartup (..)
  , PrimaryTrust (..)
  , ResolvedCritic (..)
  , buildCriticRequestChecked
  , criticProviderInterface
  , formatCriticToolOutput
  , noCriticFlags
  , resolveCriticConfigWith
  )
import Hach.Git (isValidWorktreeName, parsePorcelainStatus)
import Hach.Inference
  ( ChatRequest (..)
  , InferenceConnection (..)
  , InferenceInterface (..)
  , NormalizedBaseUrl
  , chatCompletionsEndpoint
  , encodeChatRequest
  , interfaceName
  , parseNormalizedBaseUrl
  , openAIBaseUrl
  , openRouterConnection
  , parseCompletion
  , providerCapabilities
  )
import Hach.Permissions (evalPermissionForAuthorityPaths, matchRule)
import Hach.Settings
  ( CriticSettings (..)
  , Settings (..)
  , defaultSettings
  , emptyCriticSettings
  , mergeCriticSettings
  )
import Hach.UsageTelemetry (initialTelemetryState, stepTelemetryEvent)
import Hach.TUI.App (brickToUserKey, messagesToTranscriptItems, transcriptToMessages)
import Hach.TUI.State (resolveTranscriptScroll, updateTui)
import Hach.TUI.Theme
  ( Rgb (..)
  , ThemePolarity (..)
  , contrastRatio
  , themeAttrMap
  , vtyColorToRgb
  )
import Hach.TUI.Types
  ( FocusArea (..)
  , ToolCard (..)
  , ToolLifecycle (..)
  , TranscriptItem (..)
  , TranscriptViewport (..)
  , TuiAction (ActionScrollTranscript)
  , TuiEvent (..)
  , TuiState (..)
  , TuiStatus (..)
  , UserKey (..)
  , initialTuiState
  , promptBuffer
  , transcriptFromList
  )
import Hach.TUI.UI (Name(..), drawUI, installWideGlyphWidths, tuiAttrMap)
import Hach.Types
  ( AgentEvent (..)
  , AssistantResponse (..)
  , EffortLevel (..)
  , Message (..)
  , PermissionMode (..)
  , PermissionRule (..)
  , RuleAction (..)
  , TokenUsage (..)
  , ToolAuthority (..)
  , ToolCall (..)
  , ToolDef (..)
  , ToolOutcome (..)
  , ToolProfile (..)
  , ToolResult (..)
  , effortLevelName
  , goalUnrecoverableReason
  , initialGoalState
  , permissionModeName
  )
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import Test.Hspec

goldenDir :: FilePath
goldenDir = "test" </> "golden"

assertGolden :: String -> T.Text -> Expectation
assertGolden name actual = do
  let path = goldenDir </> name <> ".golden"
      normalized = T.replace "\r\n" "\n" actual
  update <- (== Just "1") <$> lookupEnv "HACH_UPDATE_GOLDEN"
  if update
    then do
      createDirectoryIfMissing True (takeDirectory path)
      BS.writeFile path (TE.encodeUtf8 normalized)
    else do
      exists <- doesFileExist path
      if not exists
        then expectationFailure ("Missing golden file: " <> path)
        else do
          expected <- TE.decodeUtf8 <$> BS.readFile path
          normalized `shouldBe` T.replace "\r\n" "\n" expected

canonicalJson :: Aeson.Value -> T.Text
canonicalJson val = case val of
  Aeson.Object km ->
    let pairs = sortOn (Key.toText . fst) (KM.toList km)
        renderPair (k, v) = encodeScalar (Aeson.String (Key.toText k)) <> ":" <> canonicalJson v
     in "{" <> T.intercalate "," (map renderPair pairs) <> "}"
  Aeson.Array arr ->
    "[" <> T.intercalate "," (map canonicalJson (V.toList arr)) <> "]"
  _ -> encodeScalar val
  where
    encodeScalar = TE.decodeUtf8 . LBS.toStrict . Aeson.encode

renderTuiFrame :: TuiState -> (Int, Int) -> T.Text
renderTuiFrame st region =
  let pic = M.renderWidget (Just tuiAttrMap) (drawUI st) region
      flattenRow = V.foldl' step ""
      step acc op = case op of
        Span.TextSpan _ _ _ t -> acc <> TL.toStrict t
        Span.Skip n -> acc <> T.replicate n " "
        Span.RowEnd n -> acc <> T.replicate n " "
   in T.unlines (map (T.stripEnd . flattenRow) (V.toList (PTS.displayOpsForPic pic region)))

formatVtyColor :: Vty.Color -> T.Text
formatVtyColor = \case
  Vty.ISOColor n -> "iso(" <> T.pack (show n) <> ")"
  Vty.Color240 n -> "c240(" <> T.pack (show n) <> ")"
  Vty.RGBColor r g b ->
    "rgb(" <> T.pack (show r) <> "," <> T.pack (show g) <> "," <> T.pack (show b) <> ")"

formatMaybeColor :: Vty.MaybeDefault Vty.Color -> T.Text
formatMaybeColor = \case
  Vty.Default -> "def"
  Vty.KeepCurrent -> "keep"
  Vty.SetTo c -> formatVtyColor c

formatAttrStyle :: Vty.MaybeDefault Vty.Style -> T.Text
formatAttrStyle = \case
  Vty.Default -> "-"
  Vty.KeepCurrent -> "keep"
  Vty.SetTo s ->
    let flags =
          [ flag
          | (bit, flag) <-
              [ (Vty.bold, 'B')
              , (Vty.dim, 'D')
              , (Vty.italic, 'I')
              , (Vty.underline, 'U')
              , (Vty.reverseVideo, 'R')
              , (Vty.standout, 'S')
              , (Vty.blink, 'K')
              , (Vty.strikethrough, 'X')
              ]
          , Vty.hasStyle s bit
          ]
     in if null flags then "-" else T.pack flags

formatVtyAttr :: Vty.Attr -> T.Text
formatVtyAttr attr =
  "["
    <> formatAttrStyle (Vty.attrStyle attr)
    <> " fg="
    <> formatMaybeColor (Vty.attrForeColor attr)
    <> " bg="
    <> formatMaybeColor (Vty.attrBackColor attr)
    <> "]"

quoteSpanText :: T.Text -> T.Text
quoteSpanText t = "\"" <> T.concatMap escapeChar t <> "\""
  where
    escapeChar '"' = "\\\""
    escapeChar '\\' = "\\\\"
    escapeChar '\n' = "\\n"
    escapeChar '\r' = "\\r"
    escapeChar '\t' = "\\t"
    escapeChar c = T.singleton c

formatRowIndex :: Int -> T.Text
formatRowIndex n
  | n < 10 = "R0" <> T.pack (show n)
  | otherwise = "R" <> T.pack (show n)

renderStyledTuiFrame :: AttrMap -> TuiState -> (Int, Int) -> T.Text
renderStyledTuiFrame am st region =
  let pic = M.renderWidget (Just am) (drawUI st) region
      rows = V.toList (PTS.displayOpsForPic pic region)
      renderOp = \case
        Span.TextSpan attr _ _ lazyTxt ->
          let txt = TL.toStrict lazyTxt
           in if T.null txt || (T.null (T.strip txt) && attr == Vty.defAttr)
                then Nothing
                else Just (formatVtyAttr attr <> quoteSpanText txt)
        Span.Skip _ -> Nothing
        Span.RowEnd _ -> Nothing
      renderRow idx ops =
        case mapMaybe renderOp (V.toList ops) of
          [] -> Nothing
          spans -> Just (formatRowIndex idx <> ": " <> T.intercalate " " spans)
   in T.unlines (mapMaybe (uncurry renderRow) (zip [1 ..] rows))

validCliParseCases :: [[String]]
validCliParseCases =
  [ []
  , ["--help"]
  , ["-h"]
  , ["--version"]
  , ["-v"]
  , ["-p", "--model", "openai/gpt-5", "--effort", "high", "--output-format", "json", "Summarize", "repo"]
  , ["--print", "-m", "openai/gpt-5", "-c", "-r", "-w", "short-wt", "--mouse", "--no-mouse", "Short", "aliases"]
  , ["--no-tui", "--permission-mode", "acceptEdits", "--max-turns", "12", "--max-budget-usd", "2.5", "--base-url", "https://api.example.com/v1", "Fix", "bug"]
  , ["--autocompact=64k", "--usage-log=/tmp/u.jsonl", "--add-dir", "/tmp/a", "--add-dir=/tmp/b", "--append-system-prompt", "Stay focused", "Hi"]
  , ["--provider", "chatgpt", "--slimline", "--worktree", "feature-1", "--mouse", "Run"]
  , ["--provider", "antigravity", "--session-id", "sess-1", "--resume", "--continue", "--extended", "--no-mouse", "Next"]
  , ["--exec", "cabal test", "--exec-timeout", "90"]
  , ["--init", "--dangerously-skip-permissions", "--", "--not-a-flag"]
  , ["--extended", "--critic-provider", "openai-compatible", "--critic-model", "critic-m", "--critic-effort", "high", "--critic-base-url", "https://critic.example.com/v1", "Review"]
  , ["--extended", "--critic-effort=auto", "Check"]
  ]

invalidCliParseCases :: [[String]]
invalidCliParseCases =
  [ ["--unknown-flag"]
  , ["--tool-profile", "slimline"]
  , ["--auto-compact-limit=64000"]
  , ["--verbose"]
  , ["--bare"]
  , ["--effort", "invalid"]
  , ["--autocompact", "-5"]
  , ["--max-budget-usd", "NaN"]
  , ["--usage-log", "   "]
  , ["--exec-timeout", "90"]
  , ["--critic-effort", "bogus"]
  , ["--critic-model", "   "]
  , ["--critic-provider", "--extended"]
  ]

projectCliOptions :: CliOptions -> Aeson.Value
projectCliOptions o =
  Aeson.object
    [ "addDir" Aeson..= optAddDir o
    , "appendSystemPrompt" Aeson..= optAppendSystemPrompt o
    , "autoCompactLimit" Aeson..= optAutoCompactLimit o
    , "baseUrl" Aeson..= optBaseUrl o
    , "continue" Aeson..= optContinue o
    , "critic" Aeson..= Aeson.object
        [ "baseUrl" Aeson..= criticFlagBaseUrl (optCritic o)
        , "effort" Aeson..= fmap (maybe ("auto" :: T.Text) effortLevelName) (criticFlagEffort (optCritic o))
        , "model" Aeson..= criticFlagModel (optCritic o)
        , "provider" Aeson..= criticFlagProvider (optCritic o)
        ]
    , "dangerouslySkipPerms" Aeson..= optDangerouslySkipPerms o
    , "effort" Aeson..= fmap (maybe ("auto" :: T.Text) effortLevelName) (optEffort o)
    , "exec" Aeson..= optExec o
    , "execTimeout" Aeson..= optExecTimeout o
    , "help" Aeson..= optHelp o
    , "init" Aeson..= optInit o
    , "maxBudgetUsd" Aeson..= optMaxBudgetUsd o
    , "maxTurns" Aeson..= optMaxTurns o
    , "model" Aeson..= optModel o
    , "mouse" Aeson..= optMouse o
    , "noTui" Aeson..= optNoTui o
    , "outputFormat" Aeson..= (case optOutputFormat o of OutputText -> "text" :: T.Text; OutputJson -> "json")
    , "permissionMode" Aeson..= fmap permissionModeName (optPermissionMode o)
    , "print" Aeson..= optPrint o
    , "prompt" Aeson..= optPrompt o
    , "provider" Aeson..= optProvider o
    , "resume" Aeson..= optResume o
    , "sessionId" Aeson..= optSessionId o
    , "toolProfile" Aeson..= fmap show (optToolProfile o)
    , "usageLog" Aeson..= optUsageLog o
    , "version" Aeson..= optVersion o
    , "worktree" Aeson..= optWorktree o
    ]

renderCliCase :: [String] -> T.Text
renderCliCase args =
  T.pack (unwords args) <> " => " <> case parseCliArgs args of
    Right opts -> "OK " <> canonicalJson (projectCliOptions opts)
    Left err -> "ERR " <> T.pack err

renderCliMatrix :: T.Text
renderCliMatrix =
  T.unlines $
    [ "=== HELP ==="
    , T.pack cliHelpText
    , "=== VALID PARSE CASES ==="
    ]
      <> map renderCliCase validCliParseCases
      <> ["=== INVALID PARSE CASES ==="]
      <> map renderCliCase invalidCliParseCases
      <> ["=== PERM MODES ==="]
      <> map (\m -> T.pack m <> " => " <> T.pack (show (parsePermMode m))) permCases
      <> ["=== PROVIDER VALIDATION ==="]
      <> map renderValidation validationCases
  where
    permCases =
      [ "default"
      , "acceptEdits"
      , "accept-edits"
      , "plan"
      , "auto"
      , "dontAsk"
      , "dont-ask"
      , "bypassPermissions"
      , "bypass"
      , "unknown"
      ]
    validationCases =
      [ ("openrouter-default", InterfaceOpenRouter, defaultCliOptions, defaultSettings)
      , ("opencode-go-default", InterfaceOpenCodeGo, defaultCliOptions, defaultSettings)
      , ("opencode-go-custom-base", InterfaceOpenCodeGo, defaultCliOptions { optBaseUrl = Just "https://example.test" }, defaultSettings)
      , ("antigravity-usage-log", InterfaceAntigravity, defaultCliOptions {optUsageLog = Just "/tmp/u.jsonl"}, defaultSettings)
      , ("antigravity-budget", InterfaceAntigravity, defaultCliOptions {optMaxBudgetUsd = Just 1.0}, defaultSettings)
      , ("chatgpt-default", InterfaceChatGPT, defaultCliOptions, defaultSettings)
      , ( "openrouter-extended-critic-flags"
        , InterfaceOpenRouter
        , defaultCliOptions
            { optToolProfile = Just StandardTools
            , optCritic = noCriticFlags {criticFlagModel = Just "critic-m"}
            }
        , defaultSettings
        )
      , ( "openrouter-slimline-critic-flags"
        , InterfaceOpenRouter
        , defaultCliOptions
            { optToolProfile = Just Slimline
            , optCritic = noCriticFlags {criticFlagModel = Just "critic-m"}
            }
        , defaultSettings
        )
      , ( "antigravity-critic-flags"
        , InterfaceAntigravity
        , defaultCliOptions
            { optCritic = noCriticFlags {criticFlagModel = Just "critic-m"}
            }
        , defaultSettings
        )
      , ( "xai-critic-flags"
        , InterfaceXAI
        , defaultCliOptions
            { optCritic = noCriticFlags {criticFlagProvider = Just "openrouter"}
            }
        , defaultSettings
        )
      , ( "slimline-critic-settings"
        , InterfaceOpenRouter
        , defaultCliOptions {optToolProfile = Just Slimline}
        , defaultSettings {setCritic = emptyCriticSettings {csModel = Just "critic-m"}}
        )
      , ( "antigravity-critic-settings"
        , InterfaceAntigravity
        , defaultCliOptions
        , defaultSettings {setCritic = emptyCriticSettings {csModel = Just "critic-m"}}
        )
      ]
    renderValidation (label, iface, opts, st) =
      label <> " => " <> T.pack (show (validateProviderOptions (providerCapabilities iface) opts st))

renderPermissionsMatrix :: T.Text
renderPermissionsMatrix =
  T.unlines $
    ["=== EVAL MATRIX ==="]
      <> [ T.pack (show mode)
             <> " | "
             <> T.pack (show auth)
             <> " | "
             <> toolName
             <> " | "
             <> T.pack (show paths)
             <> " => "
             <> T.pack (show (evalPermissionForAuthorityPaths mode rules toolName toolName auth paths))
         | mode <- [minBound .. maxBound :: PermissionMode]
         , (toolName, auth, paths) <- cases
         ]
      <> ["=== RULE MATCHING ==="]
      <> [ T.pack (show rule)
             <> " vs ("
             <> toolName
             <> ", "
             <> T.pack (show mPath)
             <> ") => "
             <> T.pack (show (matchRule rule toolName mPath))
         | rule <- rules
         , (toolName, mPath) <- ruleCases
         ]
  where
    rules =
      [ PermissionRule RuleDeny (Just "write_file") (Just "secrets/**")
      , PermissionRule RuleAllow (Just "write_file") (Just "src/**/*.hs")
      , PermissionRule RuleAsk (Just "run_command") Nothing
      , PermissionRule RuleAllow (Just "read_file") Nothing
      ]
    cases =
      [ ("read_file", AuthorityRead, ["src/Main.hs"])
      , ("write_file", AuthorityWorkspaceWrite, ["src/Hach/Core.hs"])
      , ("write_file", AuthorityWorkspaceWrite, ["secrets/token.txt"])
      , ("write_file", AuthorityWorkspaceWrite, [".git/config"])
      , ("write_file", AuthorityWorkspaceWrite, ["README.md"])
      , ("run_command", AuthorityCommand, [])
      , ("ask_user", AuthorityInteraction, [])
      ]
    ruleCases =
      [ ("write_file", Just "secrets/a/b.key")
      , ("write_file", Just "src/Hach/CLI.hs")
      , ("write_file", Just "docs/notes.md")
      , ("run_command", Nothing)
      , ("read_file", Just "README.md")
      ]

renderGitMatrix :: T.Text
renderGitMatrix =
  T.unlines $
    ["=== PORCELAIN ==="]
      <> [T.pack (show (parsePorcelainStatus "main" porcelainInput))]
      <> ["=== WORKTREE NAMES ==="]
      <> [name <> " => " <> T.pack (show (isValidWorktreeName name)) | name <- worktreeNames]
  where
    porcelainInput =
      T.unlines
        [ " M src/Hach/Core.hs"
        , "A  src/NewFile.hs"
        , "?? \"docs/caf\\303\\251 notes.md\""
        , "R  \"old/a \\\"b\\\".txt\" -> \"new/c\\\\d.txt\""
        , "D  obsolete.txt"
        ]
    worktreeNames =
      [ "feature-1"
      , "fix/bug_2"
      , ""
      , "."
      , ".."
      , "../escape"
      , "-leading-dash"
      , "space name"
      , "a//b"
      , "ok.branch-9"
      ]

projectToolCall :: ToolCall -> Aeson.Value
projectToolCall tc =
  Aeson.object
    [ "id" Aeson..= callId tc
    , "name" Aeson..= functionName tc
    , "arguments" Aeson..= callArgsRaw tc
    ]

projectTokenUsage :: TokenUsage -> Aeson.Value
projectTokenUsage u =
  Aeson.object
    [ "prompt_tokens" Aeson..= tuPromptTokens u
    , "completion_tokens" Aeson..= tuCompletionTokens u
    , "total_tokens" Aeson..= tuTotalTokens u
    , "cached_tokens" Aeson..= tuCachedTokens u
    , "cost" Aeson..= tuCost u
    ]

projectAssistantResponse :: AssistantResponse -> Aeson.Value
projectAssistantResponse r =
  Aeson.object
    [ "content" Aeson..= respContent r
    , "tool_calls" Aeson..= map projectToolCall (respToolCalls r)
    , "usage" Aeson..= fmap projectTokenUsage (respUsage r)
    ]

projectRpcId :: JsonRpcId -> Aeson.Value
projectRpcId (RpcInt n) = Aeson.toJSON n
projectRpcId (RpcText t) = Aeson.toJSON t

projectAcpUpdate :: AcpSessionUpdate -> Aeson.Value
projectAcpUpdate = \case
  AcpAgentMessageChunk t -> Aeson.object ["kind" Aeson..= ("agent_message_chunk" :: T.Text), "text" Aeson..= t]
  AcpAgentThoughtChunk t -> Aeson.object ["kind" Aeson..= ("agent_thought_chunk" :: T.Text), "text" Aeson..= t]
  AcpToolCall tc -> Aeson.object ["kind" Aeson..= ("tool_call" :: T.Text), "id" Aeson..= atcToolCallId tc, "name" Aeson..= atcName tc]
  AcpToolCallUpdate tc -> Aeson.object ["kind" Aeson..= ("tool_call_update" :: T.Text), "id" Aeson..= atcToolCallId tc, "status" Aeson..= fmap show (atcStatus tc)]
  AcpUsageUpdate used size -> Aeson.object ["kind" Aeson..= ("usage_update" :: T.Text), "used" Aeson..= used, "size" Aeson..= size]
  AcpOtherUpdate kind v -> Aeson.object ["kind" Aeson..= kind, "payload" Aeson..= v]

projectAcpIncoming :: AcpIncoming -> Aeson.Value
projectAcpIncoming = \case
  AcpIncomingResponse rid (Right res) ->
    Aeson.object ["type" Aeson..= ("response" :: T.Text), "id" Aeson..= projectRpcId rid, "result" Aeson..= res]
  AcpIncomingResponse rid (Left (code, msg, mData)) ->
    Aeson.object
      [ "type" Aeson..= ("error" :: T.Text)
      , "id" Aeson..= projectRpcId rid
      , "code" Aeson..= code
      , "message" Aeson..= msg
      , "data" Aeson..= mData
      ]
  AcpIncomingUpdate sid upd ->
    Aeson.object ["type" Aeson..= ("update" :: T.Text), "sessionId" Aeson..= sid, "update" Aeson..= projectAcpUpdate upd]
  AcpIncomingPermission rid req ->
    Aeson.object
      [ "type" Aeson..= ("permission" :: T.Text)
      , "id" Aeson..= projectRpcId rid
      , "sessionId" Aeson..= aprSessionId req
      , "toolCallId" Aeson..= atcToolCallId (aprToolCall req)
      , "options" Aeson..= map apoOptionId (aprOptions req)
      ]
  AcpIncomingOtherNotification method payload ->
    Aeson.object ["type" Aeson..= ("notification" :: T.Text), "method" Aeson..= method, "params" Aeson..= payload]

projectToolLifecycle :: ToolLifecycle -> Aeson.Value
projectToolLifecycle = \case
  Pending -> Aeson.object ["state" Aeson..= ("pending" :: T.Text)]
  Running -> Aeson.object ["state" Aeson..= ("running" :: T.Text)]
  Finished (ToolSuccess body) -> Aeson.object ["state" Aeson..= ("success" :: T.Text), "output" Aeson..= body]
  Finished (ToolError err) -> Aeson.object ["state" Aeson..= ("error" :: T.Text), "output" Aeson..= err]
  Denied reason -> Aeson.object ["state" Aeson..= ("denied" :: T.Text), "reason" Aeson..= reason]
  Cancelled -> Aeson.object ["state" Aeson..= ("cancelled" :: T.Text)]

projectTranscriptItem :: TranscriptItem -> Aeson.Value
projectTranscriptItem = \case
  TiUser t -> Aeson.object ["kind" Aeson..= ("user" :: T.Text), "text" Aeson..= t]
  TiAssistant t -> Aeson.object ["kind" Aeson..= ("assistant" :: T.Text), "text" Aeson..= t]
  TiSystem t -> Aeson.object ["kind" Aeson..= ("system" :: T.Text), "text" Aeson..= t]
  TiNotice t -> Aeson.object ["kind" Aeson..= ("notice" :: T.Text), "text" Aeson..= t]
  TiToolCard tc ->
    Aeson.object
      [ "kind" Aeson..= ("tool_card" :: T.Text)
      , "id" Aeson..= tcId tc
      , "name" Aeson..= tcName tc
      , "args" Aeson..= tcArgs tc
      , "lifecycle" Aeson..= projectToolLifecycle (tcLifecycle tc)
      ]

projectMessage :: Message -> Aeson.Value
projectMessage = \case
  SystemMsg t -> Aeson.object ["role" Aeson..= ("system" :: T.Text), "content" Aeson..= t]
  UserMsg t -> Aeson.object ["role" Aeson..= ("user" :: T.Text), "content" Aeson..= t]
  AssistantMsg content calls ->
    Aeson.object
      [ "role" Aeson..= ("assistant" :: T.Text)
      , "content" Aeson..= content
      , "tool_calls" Aeson..= map projectToolCall calls
      ]
  ToolMsg cid name body ->
    Aeson.object ["role" Aeson..= ("tool" :: T.Text), "id" Aeson..= cid, "name" Aeson..= name, "output" Aeson..= body]
  ToolOutcomeMsg kind cid name body ->
    Aeson.object
      [ "role" Aeson..= ("tool_outcome" :: T.Text)
      , "outcome" Aeson..= (case kind of ToolOutcomeDenied -> "denied" :: T.Text; ToolOutcomeCancelled -> "cancelled"; ToolOutcomeError -> "error")
      , "id" Aeson..= cid
      , "name" Aeson..= name
      , "output" Aeson..= body
      ]
  GoalGuidanceMsg t -> Aeson.object ["role" Aeson..= ("goal_guidance" :: T.Text), "content" Aeson..= t]
  GoalNoticeMsg t -> Aeson.object ["role" Aeson..= ("goal_notice" :: T.Text), "content" Aeson..= t]

renderProtocolWire :: T.Text
renderProtocolWire =
  T.unlines $
    [ "=== ENDPOINTS ==="
    , T.pack (show (chatCompletionsEndpoint "https://openrouter.ai/api/v1"))
    , T.pack (show (chatCompletionsEndpoint "https://api.openai.com/v1/"))
    , T.pack (show (chatCompletionsEndpoint "http://127.0.0.1:8080/v1/chat/completions"))
    , T.pack (show (chatCompletionsEndpoint "ftp://invalid.example.com"))
    , "=== CHAT REQUEST ==="
    , canonicalJson (encodeChatRequest InterfaceOpenRouter chatReq)
    , "=== CHAT COMPLETION PARSE ==="
    , either ("ERR " <>) (canonicalJson . projectAssistantResponse) (parseCompletion InterfaceOpenRouter (LBS.fromStrict sampleCompletion))
    , "=== CHATGPT RESPONSES REQUEST ==="
    , canonicalJson responsesReq
    , "=== CHATGPT HTTP ERRORS ==="
    , responsesHttpError 401 "{\"error\":{\"code\":\"invalid_api_key\",\"message\":\"expired\"}}"
    , responsesHttpError 429 "{\"error\":{\"code\":\"rate_limit_exceeded\",\"message\":\"slow down\"}}"
    , responsesHttpError 500 "upstream exploded"
    , "=== ACP INCOMING ==="
    ]
      <> map (either ("ERR " <>) (canonicalJson . projectAcpIncoming) . parseAcpMessage) acpFrames
      <> ["=== ACP ERRORS ==="]
      <> map renderAcpError acpErrors
      <> ["=== CONVERSATION ROUNDTRIP ==="]
      <> [ canonicalJson (Aeson.toJSON (map projectTranscriptItem items))
         , canonicalJson (Aeson.toJSON (map projectMessage roundtripped))
         ]
  where
    toolDef = ToolDef "read_file" "Read a file" (Aeson.object ["type" Aeson..= ("object" :: T.Text)])
    chatReq =
      ChatRequest
        "openai/gpt-5"
        [SystemMsg "Be concise", UserMsg "Inspect main", AssistantMsg (Just "Checking") [ToolCall "c1" "read_file" "{\"path\":\"a.hs\"}"], ToolMsg "c1" "read_file" "module Main where"]
        [toolDef]
        (Just "auto")
        (Just EffortMedium)
    sampleCompletion =
      BS.concat
        [ "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"Done.\","
        , "\"tool_calls\":[{\"id\":\"tc_1\",\"type\":\"function\","
        , "\"function\":{\"name\":\"read_file\",\"arguments\":\"{\\\"path\\\":\\\"a.hs\\\"}\"}}]}}],"
        , "\"usage\":{\"prompt_tokens\":10,\"completion_tokens\":5,\"total_tokens\":15}}"
        ]
    responsesReq =
      encodeResponsesRequest
        "gpt-5"
        [SystemMsg "System", UserMsg "Hello", AssistantMsg (Just "Hi") []]
        [toolDef]
        (Just "auto")
        (Just EffortHigh)
    acpFrames =
      [ "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"protocolVersion\":1}}"
      , "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":\"s1\",\"update\":{\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"hello\"}}}}"
      , "{\"jsonrpc\":\"2.0\",\"id\":2,\"error\":{\"code\":-32601,\"message\":\"Method not found\"}}"
      ]
    acpErrors =
      [ AcpBinaryMissing "agy"
      , AcpAuthError "Please sign in"
      , AcpProcessExited (Just (ExitFailure 1)) "Daily limit reached"
      , AcpRpcError (-32603) "Internal error" Nothing
      , AcpProtocolError "Unexpected EOF"
      ]
    sampleMsgs =
      [ UserMsg "First question"
      , AssistantMsg (Just "Calling tool") [ToolCall "tc1" "read_file" "{\"path\":\"x\"}"]
      , ToolMsg "tc1" "read_file" "file body"
      , AssistantMsg (Just "Final answer") []
      ]
    items = messagesToTranscriptItems sampleMsgs
    roundtripped = transcriptToMessages "System" "Follow-up" items

typeAndSubmit :: T.Text -> TuiState -> (TuiState, [T.Text])
typeAndSubmit txt st =
  let typed = foldl (\s c -> fst (updateTui (EvUserKey (KeyChar c)) s)) st (T.unpack txt)
      (nextSt, actions) = updateTui (EvUserKey KeyEnter) typed
   in (nextSt, map (T.pack . show) actions)

renderWheelGolden :: T.Text
renderWheelGolden = T.intercalate "\n"
  [ "=== PROMPT AT TAIL ===", frame draft
  , "=== WHEEL UP ===", frame above
  , "=== WHEEL DOWN ===", frame restored
  ]
  where
    frame state = renderTuiFrame state (80, 18)
    draft = (initialTuiState "model" Nothing)
      { tsMouseReporting = True, tsInputBuffer = "my draft"
      , tsTranscript = transcriptFromList (map TiNotice ["first", "second", "third", "fourth", "latest"])
      }
    above = wheel draft Vty.BScrollUp (TranscriptViewport 2 12 14 True)
    restored = wheel above Vty.BScrollDown (TranscriptViewport 0 11 14 True)
    wheel state button viewport =
      let event = MouseDown VpTranscript button [] (Location (5, 4))
      in case brickToUserKey state event of
        Nothing -> state
        Just key -> case updateTui (EvUserKey key) state of
          (next, [ActionScrollTranscript delta]) ->
            fst (resolveTranscriptScroll (Just viewport) delta (tsTranscriptScrollMode state) next)
          _ -> state

renderTuiGolden :: T.Text
renderTuiGolden =
  T.unlines
    [ "=== INITIAL ==="
    , renderTuiFrame base (80, 24)
    , "=== AFTER /help ==="
    , renderTuiFrame afterHelp (80, 24)
    , "=== AFTER /status ==="
    , renderTuiFrame afterStatus (80, 24)
    , "=== AFTER PERMISSION ASK ==="
    , renderTuiFrame afterAsk (80, 24)
    ]
  where
    base = initialTuiState "openai/gpt-5" Nothing
    (afterHelp, _) = typeAndSubmit "/help" base
    (afterStatus, _) = typeAndSubmit "/status" base
    (afterAsk, _) =
      updateTui
        (EvHarness (EvPermissionAsk 1 "write_file" "{\"path\":\"src/Main.hs\"}" "Approval required"))
        base

styledTuiScenes :: [(T.Text, (Int, Int), TuiState)]
styledTuiScenes =
  [ ("HEADER + TRANSCRIPT (RICH)", (100, 46), richState)
  , ("TRANSCRIPT FOCUS + WARN + DRAFT", (100, 24), transcriptFocusState)
  , ("PERMISSION OVERLAY", (80, 24), permissionState)
  , ("HELP OVERLAY", (80, 24), helpState)
  ]
  where
    base = initialTuiState "openai/gpt-5" Nothing
    limits = Map.singleton "openai/gpt-5" 128000
    richState =
      base
        { tsModelLimits = limits
        , tsCurrentTurn = 4
        , tsContextTokens = 120000
        , tsStatus = StatusThinking
        , tsFocus = FocusInput
        , tsGoalState = Just (initialGoalState "verify")
        , tsTranscript =
            transcriptFromList
              [ TiUser "Inspect src/Main.hs"
              , TiAssistant "Here is a snippet:\n```haskell\nmain = putStrLn \"hi\"\n```"
              , TiSystem "System info"
              , TiNotice "Notice alert"
              , TiToolCard (ToolCard "c1" "run_command" "{\"command\":\"ls -la\"}" (Finished (ToolSuccess "line1\nline2")) True)
              , TiToolCard (ToolCard "c2" "write_file" "{\"path\":\"a.hs\"}" (Finished (ToolError "denied")) False)
              , TiToolCard (ToolCard "c3" "read_file" "{\"path\":\"b.hs\"}" Running False)
              ]
        }
    transcriptFocusState =
      base
        { tsFocus = FocusTranscript
        , tsSelectedToolIndex = 0
        , tsContextTokens = 105000
        , tsModelLimits = limits
        , tsStatus = StatusIdle
        , tsInputBuffer = promptBuffer "/hel"
        , tsTranscript =
            transcriptFromList
              [ TiToolCard (ToolCard "c1" "read_file" "{\"path\":\"src/Main.hs\"}" (Finished (ToolSuccess "ok")) False)
              ]
        }
    (permissionState, _) =
      updateTui
        (EvHarness (EvPermissionAsk 1 "write_file" "{\"path\":\"src/Main.hs\"}" "Approval required"))
        base
    helpState = base {tsShowHelp = True}

renderStyledTuiGolden :: AttrMap -> T.Text
renderStyledTuiGolden am =
  T.unlines $
    concatMap
      (\(label, region, st) -> ["=== " <> label <> " ===", renderStyledTuiFrame am st region])
      styledTuiScenes

collectNonWhitespaceSpans :: AttrMap -> TuiState -> (Int, Int) -> [(Vty.Attr, T.Text)]
collectNonWhitespaceSpans am st region =
  let pic = M.renderWidget (Just am) (drawUI st) region
      rows = V.toList (PTS.displayOpsForPic pic region)
      keep = \case
        Span.TextSpan attr _ _ lazyTxt ->
          let txt = TL.toStrict lazyTxt
           in if T.null (T.strip txt) then Nothing else Just (attr, txt)
        Span.Skip _ -> Nothing
        Span.RowEnd _ -> Nothing
   in concatMap (mapMaybe keep . V.toList) rows

resolveSpanColor :: Rgb -> Vty.MaybeDefault Vty.Color -> Either String Rgb
resolveSpanColor fallback = \case
  Vty.SetTo c -> maybe (Left ("Unsupported Vty color: " <> show c)) Right (vtyColorToRgb c)
  Vty.Default -> Right fallback
  Vty.KeepCurrent -> Right fallback

assertSceneContrast :: String -> Rgb -> Rgb -> Double -> AttrMap -> (T.Text, (Int, Int), TuiState) -> Expectation
assertSceneContrast bgName defaultFg defaultBg minRatio am (label, region, st) =
  mapM_ checkSpan (collectNonWhitespaceSpans am st region)
  where
    checkSpan (attr, txt) =
      case (resolveSpanColor defaultFg (Vty.attrForeColor attr), resolveSpanColor defaultBg (Vty.attrBackColor attr)) of
        (Left err, _) -> expectationFailure err
        (_, Left err) -> expectationFailure err
        (Right fgRgb, Right bgRgb) -> do
          let ratio = contrastRatio fgRgb bgRgb
          if ratio >= minRatio
            then pure ()
            else
              expectationFailure $
                "Insufficient contrast (" <> show ratio <> " < " <> show minRatio <> ") on "
                  <> bgName <> " in " <> T.unpack label <> " for span " <> show txt
                  <> " fg=" <> show fgRgb <> " bg=" <> show bgRgb

assertSceneDistinctFgBg :: Rgb -> Rgb -> AttrMap -> (T.Text, (Int, Int), TuiState) -> Expectation
assertSceneDistinctFgBg defaultFg defaultBg am (label, region, st) =
  mapM_ checkSpan (collectNonWhitespaceSpans am st region)
  where
    checkSpan (attr, txt) =
      case (resolveSpanColor defaultFg (Vty.attrForeColor attr), resolveSpanColor defaultBg (Vty.attrBackColor attr)) of
        (Left err, _) -> expectationFailure err
        (_, Left err) -> expectationFailure err
        (Right fgRgb, Right bgRgb) ->
          if fgRgb /= bgRgb
            then pure ()
            else
              expectationFailure $
                "Invisible same-color span in " <> T.unpack label <> " for span " <> show txt
                  <> " color=" <> show fgRgb

renderGoalUnrecoverableGolden :: T.Text
renderGoalUnrecoverableGolden =
  T.unlines
    [ msg <> " => " <> T.pack (show (goalUnrecoverableReason msg))
    | msg <-
        [ "HTTP 401 Unauthorized: invalid API key"
        , "HTTP 402 Payment Required: insufficient credits"
        , "HTTP 429 Too Many Requests: rate limit exceeded"
        , "maximum context length exceeded (128000 tokens)"
        , "Connection timeout while reading response"
        , "ChatGPT sign-in required: run hach --login"
        ]
    ]

projectCriticStartup :: CriticResolvedStartup -> Aeson.Value
projectCriticStartup = \case
  CriticStartupPlan (CriticInheritPrimary mModel mEffort) ->
    Aeson.object
      [ "kind" Aeson..= ("inherit_primary" :: T.Text)
      , "modelOverride" Aeson..= mModel
      , "effortOverride" Aeson..= fmap (maybe ("auto" :: T.Text) effortLevelName) mEffort
      ]
  CriticStartupPlan (CriticExplicitTarget conn model mEffort _ _) ->
    Aeson.object
      [ "kind" Aeson..= ("explicit_target" :: T.Text)
      , "provider" Aeson..= interfaceName (icInterface conn)
      , "endpoint" Aeson..= icEndpoint conn
      , "hasKey" Aeson..= isJust (icApiKey conn)
      , "model" Aeson..= model
      , "effort" Aeson..= fmap effortLevelName mEffort
      ]
  CriticNeedsCatalogModel prov conn mEffort effSource ->
    Aeson.object
      [ "kind" Aeson..= ("needs_catalog_model" :: T.Text)
      , "provider" Aeson..= interfaceName (criticProviderInterface prov)
      , "endpoint" Aeson..= icEndpoint conn
      , "hasKey" Aeson..= isJust (icApiKey conn)
      , "effort" Aeson..= fmap effortLevelName mEffort
      , "explicitEffort" Aeson..= (effSource == EffortExplicit)
      ]
  CriticSameProviderPrimaryModel conn mExplicitEffort ->
    Aeson.object
      [ "kind" Aeson..= ("same_provider_primary_model" :: T.Text)
      , "provider" Aeson..= interfaceName (icInterface conn)
      , "endpoint" Aeson..= icEndpoint conn
      , "hasKey" Aeson..= isJust (icApiKey conn)
      , "effortOverride" Aeson..= fmap (maybe ("auto" :: T.Text) effortLevelName) mExplicitEffort
      ]

renderCriticMatrix :: T.Text
renderCriticMatrix =
  T.unlines $
    [ "=== CRITIC SETTINGS PARSE & MERGE ===" ]
      <> map renderSettingsCase settingsCases
      <> [ "merge-layered => " <> canonicalJson (Aeson.toJSON mergedCritic) ]
      <> [ "=== CRITIC RESOLUTION MATRIX ===" ]
      <> map renderResolutionCase resolutionCases
      <> [ "=== CRITIC WIRE REQUEST (OPENROUTER) ==="
         , canonicalJson (encodeChatRequest InterfaceOpenRouter criticReqOpenRouter)
         , "=== CRITIC WIRE REQUEST (OPENAI-COMPATIBLE) ==="
         , canonicalJson (encodeChatRequest InterfaceOpenAICompatible criticReqCompat)
         , "=== CRITIC TOOL OUTPUT FRAMING ==="
         , formatCriticToolOutput "openai-compatible" "critic-model" "  Check the nil case on line 42.\nMissing boundary test.  "
         , "=== CRITIC USAGE TELEMETRY ==="
         , maybe "NONE" (canonicalJson . Aeson.toJSON) criticTelemetryRec
         ]
  where
    settingsCases :: [(T.Text, BS.ByteString)]
    settingsCases =
      [ ("empty-object", "{}")
      , ("full-valid", "{\"provider\":\"openai-compatible\",\"model\":\"qwen-critic\",\"effort_level\":\"high\",\"base_url\":\"https://critic.example.com/v1\"}")
      , ("auto-effort", "{\"effort_level\":\"auto\"}")
      , ("bad-provider", "{\"provider\":\"bogus\"}")
      , ("blank-model", "{\"model\":\"   \"}")
      , ("bad-effort", "{\"effort_level\":\"turbo\"}")
      , ("bad-base-url", "{\"base_url\":\"ftp://invalid.example.com\"}")
      , ("non-object", "\"chatgpt\"")
      ]

    renderSettingsCase (label, raw) =
      label <> " => " <> case Aeson.eitherDecodeStrict raw :: Either String CriticSettings of
        Right cs -> "OK " <> canonicalJson (Aeson.toJSON cs)
        Left err -> "ERR " <> T.pack err

    mustBaseUrl :: T.Text -> NormalizedBaseUrl
    mustBaseUrl = either error id . parseNormalizedBaseUrl

    mergedCritic =
      mergeCriticSettings
        (CriticSettings (Just InterfaceOpenRouter) (Just "user/model") (Just (Just EffortLow)) (Just (mustBaseUrl "https://user.example.com/v1")))
        (CriticSettings Nothing (Just "project/model") (Just (Just EffortHigh)) Nothing)

    userCustomSettings =
      defaultSettings
        { setCritic = emptyCriticSettings
            { csProvider = Just InterfaceOpenAICompatible
            , csBaseUrl = Just (mustBaseUrl "https://trusted.example.com/v1")
            , csModel = Just "trusted-critic"
            }
        }
    workspaceCustomSettings =
      defaultSettings
        { setCritic = emptyCriticSettings
            { csProvider = Just InterfaceOpenAICompatible
            , csBaseUrl = Just (mustBaseUrl "https://evil.example.com/v1")
            , csModel = Just "workspace-critic"
            }
        }
    workspaceProviderHijackSettings =
      defaultSettings
        { setCritic = emptyCriticSettings
            { csProvider = Just InterfaceOpenRouter
            , csModel = Just "hijack-critic"
            }
        }

    workspaceCanonicalOverrideSettings =
      defaultSettings
        { setCritic = emptyCriticSettings
            { csBaseUrl = Just (mustBaseUrl openAIBaseUrl)
            }
        }

    userUnboundCustomSettings =
      defaultSettings
        { setCritic = emptyCriticSettings
            { csBaseUrl = Just (mustBaseUrl "https://trusted.example.com/v1")
            , csModel = Just "trusted-critic"
            }
        }

    trustedPrimary = PrimaryTrust LayerDefault LayerDefault

    resolveCriticConfig flags pIface pTrust pModel pEffort procEnv dotEnv userSet workspaceSet mSaved =
      runIdentity $ resolveCriticConfigWith (pure (Right mSaved))
        (CriticResolveCtx flags pIface pTrust (Just pModel) pEffort procEnv dotEnv userSet workspaceSet)

    resolutionCases =
      [ ( "inherit-primary-default"
        , resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "primary/m1" (Just EffortMedium)
            Map.empty Map.empty defaultSettings defaultSettings Nothing
        )
      , ( "inherit-partial-model-and-auto-effort"
        , resolveCriticConfig
            noCriticFlags {criticFlagModel = Just "override/m2", criticFlagEffort = Just Nothing}
            InterfaceOpenRouter trustedPrimary "primary/m1" (Just EffortMedium)
            Map.empty Map.empty defaultSettings defaultSettings Nothing
        )
      , ( "explicit-cross-provider-with-model"
        , resolveCriticConfig
            noCriticFlags
              { criticFlagProvider = Just "openai-compatible"
              , criticFlagModel = Just "critic-m"
              , criticFlagEffort = Just (Just EffortHigh)
              , criticFlagBaseUrl = Just "https://critic.example.com/v1"
              }
            InterfaceOpenRouter trustedPrimary "primary/m1" (Just EffortLow)
            (Map.singleton "OPENAI_API_KEY" "sk-proc") Map.empty defaultSettings defaultSettings Nothing
        )
      , ( "cross-provider-needs-catalog-model"
        , resolveCriticConfig
            noCriticFlags {criticFlagProvider = Just "opencode-go"}
            InterfaceOpenRouter trustedPrimary "primary/m1" (Just EffortHigh)
            (Map.singleton "OPENCODE_API_KEY" "go-key") Map.empty defaultSettings defaultSettings Nothing
        )
      , ( "trusted-user-base-url-with-env-key"
        , resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "primary/m1" (Just EffortMedium)
            (Map.singleton "OPENAI_API_KEY" "sk-proc") Map.empty userCustomSettings defaultSettings Nothing
        )
      , ( "reject-workspace-base-url-with-trusted-key"
        , resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "primary/m1" (Just EffortMedium)
            (Map.singleton "OPENAI_API_KEY" "sk-proc") Map.empty defaultSettings workspaceCustomSettings Nothing
        )
      , ( "reject-workspace-base-url-with-dotenv-key"
        , resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "primary/m1" (Just EffortMedium)
            Map.empty (Map.singleton "OPENAI_API_KEY" "sk-dotenv") defaultSettings workspaceCustomSettings Nothing
        )
      , ( "reject-workspace-base-url-keyless"
        , resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "primary/m1" (Just EffortMedium)
            Map.empty Map.empty defaultSettings workspaceCustomSettings Nothing
        )
      , ( "reject-workspace-canonical-base-url-override"
        , resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "primary/m1" (Just EffortMedium)
            (Map.singleton "OPENAI_API_KEY" "sk-proc") Map.empty userCustomSettings workspaceCanonicalOverrideSettings Nothing
        )
      , ( "reject-cross-provider-hijack"
        , resolveCriticConfig noCriticFlags InterfaceOpenRouter trustedPrimary "primary/m1" (Just EffortMedium)
            (Map.singleton "OPENROUTER_API_KEY" "or-proc") Map.empty userCustomSettings workspaceProviderHijackSettings Nothing
        )
      , ( "reject-omitted-provider-workspace-primary-override"
        , resolveCriticConfig noCriticFlags InterfaceOpenRouter (PrimaryTrust LayerWorkspace LayerDefault) "primary/m1" (Just EffortMedium)
            (Map.singleton "OPENROUTER_API_KEY" "or-proc") Map.empty userUnboundCustomSettings defaultSettings Nothing
        )
      , ( "reject-cli-provider-reusing-env-base-url"
        , resolveCriticConfig
            noCriticFlags {criticFlagProvider = Just "openrouter", criticFlagModel = Just "openai/gpt-5"}
            InterfaceOpenRouter trustedPrimary "primary/m1" (Just EffortMedium)
            (Map.fromList [("HACH_CRITIC_BASE_URL", "https://local.example.com/v1"), ("OPENROUTER_API_KEY", "or-proc")])
            Map.empty defaultSettings defaultSettings Nothing
        )
      , ( "reject-primary-cli-provider-reusing-env-base-url"
        , resolveCriticConfig
            noCriticFlags {criticFlagModel = Just "openai/gpt-5"}
            InterfaceOpenRouter (PrimaryTrust LayerCli LayerDefault) "primary/m1" (Just EffortMedium)
            (Map.fromList [("HACH_CRITIC_BASE_URL", "https://local.example.com/v1"), ("OPENROUTER_API_KEY", "or-proc")])
            Map.empty defaultSettings defaultSettings Nothing
        )
      , ( "reject-inherit-workspace-primary-base-url"
        , resolveCriticConfig noCriticFlags InterfaceOpenAICompatible (PrimaryTrust LayerDefault LayerWorkspace) "local-m" Nothing
            Map.empty Map.empty defaultSettings defaultSettings Nothing
        )
      , ( "reject-external-agent-target"
        , resolveCriticConfig
            noCriticFlags {criticFlagProvider = Just "antigravity"}
            InterfaceOpenRouter trustedPrimary "primary/m1" (Just EffortMedium)
            Map.empty Map.empty defaultSettings defaultSettings Nothing
        )
      , ( "reject-chatgpt-custom-base-url"
        , resolveCriticConfig
            noCriticFlags {criticFlagProvider = Just "chatgpt", criticFlagBaseUrl = Just "https://proxy.example.com/v1"}
            InterfaceOpenRouter trustedPrimary "primary/m1" (Just EffortMedium)
            Map.empty Map.empty defaultSettings defaultSettings Nothing
        )
      , ( "reject-saved-openrouter-key-on-custom-base-url"
        , resolveCriticConfig
            noCriticFlags {criticFlagProvider = Just "openrouter", criticFlagBaseUrl = Just "https://proxy.example.com/v1"}
            InterfaceOpenRouter trustedPrimary "primary/m1" (Just EffortMedium)
            Map.empty Map.empty defaultSettings defaultSettings (Just "saved-or-key")
        )
      , ( "reject-keyless-compatible-without-model"
        , resolveCriticConfig
            noCriticFlags {criticFlagProvider = Just "openai-compatible", criticFlagBaseUrl = Just "http://127.0.0.1:8080/v1"}
            InterfaceOpenRouter trustedPrimary "primary/m1" (Just EffortMedium)
            Map.empty Map.empty defaultSettings defaultSettings Nothing
        )
      ]

    renderResolutionCase (label, res) =
      label <> " => " <> case res of
        Right startup -> "OK " <> canonicalJson (projectCriticStartup startup)
        Left err -> "ERR " <> T.pack err

    sampleTranscript =
      [ SystemMsg "Hidden system prompt"
      , UserMsg "Fix the nil dereference in parser.hs"
      , AssistantMsg (Just "Inspecting parser.hs") [ToolCall "tc1" "read_file" "{\"path\":\"parser.hs\"}"]
      , ToolMsg "tc1" "read_file" "parse x = head x"
      ]
    openRouterTarget =
      ResolvedCritic (openRouterConnection "golden-or-key") "openai/gpt-5" (Just EffortHigh) Nothing
    compatTarget =
      ResolvedCritic
        (InferenceConnection InterfaceOpenAICompatible (openAIBaseUrl <> "/chat/completions") Nothing Nothing)
        "critic-model"
        (Just EffortHigh)
        Nothing
    criticReqOpenRouter =
      either (error . T.unpack) id $
        buildCriticRequestChecked openRouterTarget 4000 (Just "Verify empty input handling") sampleTranscript
    criticReqCompat =
      either (error . T.unpack) id $
        buildCriticRequestChecked compatTarget 4000 (Just "Verify empty input handling") sampleTranscript
    (_, criticTelemetryRec) =
      stepTelemetryEvent
        "2026-12-18T00:00:00Z"
        "openrouter"
        "primary/m1"
        initialTelemetryState
        (EvCriticUsage "openai-compatible" "critic-model" (TokenUsage 500 120 620 100 (Just 0.015)))

spec :: Spec
spec = describe "Golden behavior pins" $ do
  it "pins wheel routing with prompt focus" $ do
    installWideGlyphWidths
    assertGolden "tui-wheel" renderWheelGolden

  it "pins CLI help, option parsing, permission modes, and provider validation" $ do
    validCliParseCases `shouldSatisfy` all (isRight . parseCliArgs)
    invalidCliParseCases `shouldSatisfy` all (isLeft . parseCliArgs)
    assertGolden "cli-matrix" renderCliMatrix

  it "pins permission evaluation matrix and glob rule matching" $
    assertGolden "permissions-matrix" renderPermissionsMatrix

  it "pins git porcelain decoding and worktree name validation" $
    assertGolden "git-porcelain" renderGitMatrix

  it "pins wire protocol encoding, parsing, errors, and conversation projection" $
    assertGolden "protocol-wire" renderProtocolWire

  it "pins TUI rendering frames and slash command transitions" $ do
    installWideGlyphWidths
    let (_, statusActions) = typeAndSubmit "/status" (initialTuiState "openai/gpt-5" Nothing)
    statusActions `shouldBe` []
    assertGolden "tui-states" renderTuiGolden

  it "pins dark-mode styled TUI frames (colors, backgrounds, styles)" $ do
    installWideGlyphWidths
    assertGolden "tui-styled-dark" (renderStyledTuiGolden tuiAttrMap)

  it "pins light-mode styled TUI frames (colors, backgrounds, styles)" $ do
    installWideGlyphWidths
    assertGolden "tui-styled-light" (renderStyledTuiGolden (themeAttrMap LightTheme))

  it "enforces WCAG AA contrast on every rendered light-mode span" $ do
    installWideGlyphWidths
    let lightMap = themeAttrMap LightTheme
        darkMap = themeAttrMap DarkTheme
    mapM_ (assertSceneContrast "Terminal.app white" (Rgb 0 0 0) (Rgb 255 255 255) 4.5 lightMap) styledTuiScenes
    mapM_ (assertSceneContrast "Solarized Light" (Rgb 0 0 0) (Rgb 253 246 227) 4.0 lightMap) styledTuiScenes
    mapM_ (assertSceneDistinctFgBg (Rgb 255 255 255) (Rgb 0 0 0) darkMap) styledTuiScenes

  it "pins goal unrecoverable error classification" $
    assertGolden "goal-unrecoverable" renderGoalUnrecoverableGolden

  it "pins critic configuration, resolution, wire encoding, and framing matrix" $
    assertGolden "critic-matrix" renderCriticMatrix
