{-# LANGUAGE OverloadedStrings #-}

module Hach.GoldenSpec (spec) where

import qualified Brick.Main as M
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.List (intercalate)
import Data.Maybe (isJust)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import qualified Data.Text.Lazy as TL
import qualified Data.Vector as V
import qualified Graphics.Vty.PictureToSpans as PTS
import qualified Graphics.Vty.Span as Span
import Hach.Antigravity.Protocol
  ( AcpError (..)
  , parseAcpMessage
  , renderAcpError
  )
import Hach.CLI
  ( CliOptions (..)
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
import Hach.Git (isValidWorktreeName, parsePorcelainStatus)
import Hach.Inference
  ( ChatRequest (..)
  , InferenceInterface (..)
  , chatCompletionsEndpoint
  , encodeChatRequest
  , parseCompletion
  , providerCapabilities
  )
import Hach.Permissions (evalPermissionForAuthorityPaths, matchRule)
import Hach.Settings (defaultSettings)
import Hach.TUI.App (messagesToTranscriptItems, transcriptToMessages)
import Hach.TUI.State (updateTui)
import Hach.TUI.Types
  ( TuiEvent (..)
  , TuiState (..)
  , UserKey (..)
  , initialTuiState
  )
import Hach.TUI.UI (drawUI, installWideGlyphWidths, tuiAttrMap)
import Hach.Types
  ( AgentEvent (..)
  , EffortLevel (..)
  , Message (..)
  , PermissionMode (..)
  , PermissionRule (..)
  , RuleAction (..)
  , ToolAuthority (..)
  , ToolCall (..)
  , ToolDef (..)
  , goalUnrecoverableReason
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
  update <- isJust <$> lookupEnv "HACH_UPDATE_GOLDEN"
  if update
    then do
      createDirectoryIfMissing True (takeDirectory path)
      TIO.writeFile path normalized
    else do
      exists <- doesFileExist path
      if not exists
        then expectationFailure ("Missing golden file: " <> path)
        else do
          expected <- TIO.readFile path
          normalized `shouldBe` T.replace "\r\n" "\n" expected

renderTuiFrame :: TuiState -> (Int, Int) -> T.Text
renderTuiFrame st region =
  let pic = M.renderWidget (Just tuiAttrMap) (drawUI st) region
      flattenRow = V.foldl' step ""
      step acc op = case op of
        Span.TextSpan _ _ _ t -> acc <> TL.toStrict t
        Span.Skip n -> acc <> T.replicate n " "
        Span.RowEnd n -> acc <> T.replicate n " "
   in T.unlines (map (T.stripEnd . flattenRow) (V.toList (PTS.displayOpsForPic pic region)))

renderCliMatrix :: T.Text
renderCliMatrix =
  T.unlines $
    [ "=== HELP ==="
    , T.pack cliHelpText
    , "=== PARSE CASES ==="
    ]
      <> map renderCase parseCases
      <> ["=== PERM MODES ==="]
      <> map (\m -> T.pack m <> " => " <> T.pack (show (parsePermMode m))) permCases
      <> ["=== PROVIDER VALIDATION ==="]
      <> map renderValidation validationCases
  where
    parseCases =
      [ []
      , ["--help"]
      , ["--version"]
      , ["-p", "--model", "openai/gpt-5", "--effort", "high", "Summarize repo"]
      , ["--no-tui", "--permission-mode", "acceptEdits", "--max-turns", "12", "--max-budget-usd", "2.5", "Fix bug"]
      , ["--auto-compact-limit=64000", "--usage-log=/tmp/u.jsonl", "--add-dir", "/tmp/a", "--add-dir=/tmp/b", "Hi"]
      , ["--provider", "chatgpt", "--tool-profile", "slimline", "--worktree", "feature-1", "Run"]
      , ["--provider", "antigravity", "--resume", "sess-1", "--continue", "Next"]
      , ["--output-format", "json", "--verbose", "--exec-timeout", "90", "--bare", "Check"]
      , ["--unknown-flag"]
      , ["--effort", "invalid"]
      , ["--auto-compact-limit", "-5"]
      , ["--max-budget-usd", "NaN"]
      , ["--usage-log", "   "]
      ]
    renderCase args =
      T.pack (intercalate " " args) <> " => " <> T.pack (show (parseCliArgs args))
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
      , ("antigravity-usage-log", InterfaceAntigravity, defaultCliOptions {optUsageLog = Just "/tmp/u.jsonl"}, defaultSettings)
      , ("antigravity-budget", InterfaceAntigravity, defaultCliOptions {optMaxBudgetUsd = Just 1.0}, defaultSettings)
      , ("chatgpt-default", InterfaceChatGPT, defaultCliOptions, defaultSettings)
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

renderProtocolWire :: T.Text
renderProtocolWire =
  T.unlines $
    [ "=== ENDPOINTS ==="
    , T.pack (show (chatCompletionsEndpoint "https://openrouter.ai/api/v1"))
    , T.pack (show (chatCompletionsEndpoint "https://api.openai.com/v1/"))
    , T.pack (show (chatCompletionsEndpoint "http://127.0.0.1:8080/v1/chat/completions"))
    , T.pack (show (chatCompletionsEndpoint "ftp://invalid.example.com"))
    , "=== CHAT REQUEST ==="
    , TE.decodeUtf8 (LBS.toStrict (Aeson.encode (encodeChatRequest InterfaceOpenRouter chatReq)))
    , "=== CHAT COMPLETION PARSE ==="
    , T.pack (show (parseCompletion InterfaceOpenRouter (LBS.fromStrict sampleCompletion)))
    , "=== CHATGPT RESPONSES REQUEST ==="
    , TE.decodeUtf8 (LBS.toStrict (Aeson.encode responsesReq))
    , "=== CHATGPT HTTP ERRORS ==="
    , responsesHttpError 401 "{\"error\":{\"code\":\"invalid_api_key\",\"message\":\"expired\"}}"
    , responsesHttpError 429 "{\"error\":{\"code\":\"rate_limit_exceeded\",\"message\":\"slow down\"}}"
    , responsesHttpError 500 "upstream exploded"
    , "=== ACP INCOMING ==="
    ]
      <> map (\raw -> T.pack (show (parseAcpMessage raw))) acpFrames
      <> ["=== ACP ERRORS ==="]
      <> map renderAcpError acpErrors
      <> ["=== CONVERSATION ROUNDTRIP ==="]
      <> [T.pack (show items), T.pack (show roundtripped)]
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

renderTuiGolden :: T.Text
renderTuiGolden =
  T.unlines
    [ "=== INITIAL ==="
    , renderTuiFrame base (80, 24)
    , "=== AFTER /help ==="
    , renderTuiFrame afterHelp (80, 24)
    , "=== AFTER PERMISSION ASK ==="
    , renderTuiFrame afterAsk (80, 24)
    , "=== SLASH /status ACTIONS ==="
    , T.pack (show statusActions)
    ]
  where
    base = initialTuiState "openai/gpt-5" Nothing
    typeAndSubmit txt st =
      let typed = foldl (\s c -> fst (updateTui (EvUserKey (KeyChar c)) s)) st (T.unpack txt)
       in updateTui (EvUserKey KeyEnter) typed
    (afterHelp, _) = typeAndSubmit "/help" base
    (_, statusActions) = typeAndSubmit "/status" base
    (afterAsk, _) =
      updateTui
        (EvHarness (EvPermissionAsk 1 "write_file" "{\"path\":\"src/Main.hs\"}" "Approval required"))
        base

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

spec :: Spec
spec = describe "Golden behavior pins" $ do
  it "pins CLI help, option parsing, permission modes, and provider validation" $
    assertGolden "cli-matrix" renderCliMatrix

  it "pins permission evaluation matrix and glob rule matching" $
    assertGolden "permissions-matrix" renderPermissionsMatrix

  it "pins git porcelain decoding and worktree name validation" $
    assertGolden "git-porcelain" renderGitMatrix

  it "pins wire protocol encoding, parsing, errors, and conversation projection" $
    assertGolden "protocol-wire" renderProtocolWire

  it "pins TUI rendering frames and slash command transitions" $ do
    installWideGlyphWidths
    assertGolden "tui-states" renderTuiGolden

  it "pins goal unrecoverable error classification" $
    assertGolden "goal-unrecoverable" renderGoalUnrecoverableGolden
