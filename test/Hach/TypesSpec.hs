{-# LANGUAGE OverloadedStrings #-}

module Hach.TypesSpec (spec) where

import Control.Monad (forM_)
import qualified Data.Text as T
import Hach.ChatGPT.Responses (responsesHttpError)
import Hach.Types
import Test.Hspec

spec :: Spec
spec = do
  goalSpec
  errorSpec

errorSpec :: Spec
errorSpec = describe "classifyError" $ do
  it "classifies transient timeout errors as transient" $ do
    let transientErrors =
          [ "504 Gateway Timeout: upstream request took too long"
          , "Temporary network error: connection took too long to establish"
          , "too long"
          ]
    forM_ transientErrors $ \err ->
      classifyError err `shouldBe` GoalErrTransient

  it "does not treat diagnostic context metadata as unrecoverable" $ do
    let transientErrors =
          [ "429 Rate limit exceeded: retry after 3s (context: tier-1 quota)"
          , "context: tier-1 provider"
          , "context"
          ]
    forM_ transientErrors $ \err ->
      classifyError err `shouldBe` GoalErrTransient

  it "retains unrecoverable classification for context overflow errors" $ do
    let unrecoverableErrors =
          [ "context length exceeded"
          , "context window exceeded"
          , "context overflow"
          , "maximum context length exceeded"
          , "prompt is too long"
          , "maximum context tokens exceeded"
          ]
    forM_ unrecoverableErrors $ \err ->
      classifyError err `shouldBe` GoalErrUnrecoverable

  it "does not treat unrelated overflow messages as unrecoverable" $ do
    classifyError "buffer overflow while reading response" `shouldBe` GoalErrTransient

  it "does not confuse a transient quota with exhausted credits or an embedded ID with a status" $ do
    classifyError "Rate limit: quota exceeded, request id 401900" `shouldBe` GoalErrTransient
    classifyError "OpenRouter API error: upstream timed out (request id 404)" `shouldBe` GoalErrTransient
    classifyError "OpenRouter API error: upstream timed out (request id HTTP 404)" `shouldBe` GoalErrTransient
    classifyError "OpenRouter API error: 404AB request timed out" `shouldBe` GoalErrTransient
    classifyError "OpenRouter API error: per-minute token limit exceeded" `shouldBe` GoalErrTransient
    classifyError "OpenRouter API error: too many tokens per minute" `shouldBe` GoalErrTransient
    classifyError "OpenRouter API error: Too many tokens" `shouldBe` GoalErrTransient

  it "recognizes ChatGPT authentication statuses even when the response detail omits sign-in" $ do
    let body = "{\"error\":{\"code\":\"subscription_sharing_usage_unavailable\"}}"
    forM_ [401, 403] $ \status ->
      goalUnrecoverableReason (responsesHttpError status body) `shouldBe` Just "authentication"

  it "recognizes sign-in and scope failures from a ChatGPT stream or credential refresh" $ do
    let failures =
          [ "ChatGPT sign-in was rejected. Sign in again."
          , "The ChatGPT connection lacks permission for this request. Check the granted permissions."
          , "This ChatGPT account or workspace is ineligible for plan sharing."
          , "Sign in with ChatGPT before using your plan."
          , "ChatGPT sign-in returned an invalid access token. Sign in again."
          , "OpenAI rejected the ChatGPT authorization grant. Sign in with ChatGPT again."
          , "ChatGPT token exchange was denied by OpenAI. Check your ChatGPT plan permissions."
          , "ChatGPT did not grant the permissions Hach needs to use your plan."
          , "ChatGPT returned a different account. Sign in to the original account again."
          ]
    forM_ failures $ \err -> goalUnrecoverableReason err `shouldBe` Just "authentication"

  it "keeps ChatGPT rate limits and temporary credential failures transient" $ do
    let failures =
          [ responsesHttpError 429 "{}"
          , responsesHttpError 429 "{\"error\":{\"code\":\"invalid_token\"}}"
          , "ChatGPT rate limited this request. Check your plan usage or try again later."
          , "ChatGPT sign-in discovery was rate limited. Try again shortly."
          , "ChatGPT identity verification could not reach OpenAI. Try again shortly."
          , "The ChatGPT access token expired before it could be used. Try again shortly."
          ]
    forM_ failures $ \err -> classifyError err `shouldBe` GoalErrTransient

  it "describes the unrecoverable error category to the user" $ do
    goalUnrecoverableReason "OpenRouter API error: 403 Forbidden" `shouldBe` Just "authentication"
    goalUnrecoverableReason "OpenRouter API error: 402 Payment required" `shouldBe` Just "credits"
    goalUnrecoverableReason "Maximum input length exceeded" `shouldBe` Just "context overflow"
    goalUnrecoverableReason "The model foo is not available" `shouldBe` Just "model unavailable"

  describe "headlessAskDeniedReason" $ do
    it "describes acceptEdits for file edits in default mode" $ do
      let reason = headlessAskDeniedReason ModeDefault AuthorityWorkspaceWrite
      reason `shouldSatisfy` T.isInfixOf "--permission-mode acceptEdits allows file edits"
      reason `shouldNotSatisfy` T.isInfixOf "run_command"
      isHeadlessAskDeniedReason reason `shouldBe` True

    forM_ [ModeDefault, ModeAcceptEdits] $ \mode ->
      it ("names the canonical Bash rule in " <> show mode) $ do
        let reason = headlessAskDeniedReason mode AuthorityCommand
        reason `shouldSatisfy` T.isInfixOf "permission_rules"
        reason `shouldSatisfy` T.isInfixOf "run_command"
        reason `shouldNotSatisfy` T.isInfixOf "--permission-mode acceptEdits"
        isHeadlessAskDeniedReason reason `shouldBe` True

    it "does not suggest dontAsk again when an explicit rule still requires approval" $ do
      forM_ [headlessAskDeniedReason ModeDontAsk AuthorityCommand,
             headlessAskBlockedMessage ModeDontAsk [AuthorityCommand]] $ \message -> do
        message `shouldSatisfy` T.isInfixOf "permission_rules"
        message `shouldNotSatisfy` T.isInfixOf "--permission-mode dontAsk"

    it "does not repeat the active acceptEdits mode for a denied file edit" $ do
      let reason = headlessAskDeniedReason ModeAcceptEdits AuthorityWorkspaceWrite
      reason `shouldSatisfy` T.isInfixOf "permission_rules"
      reason `shouldNotSatisfy` T.isInfixOf "--permission-mode acceptEdits"
      isHeadlessAskDeniedReason reason `shouldBe` True

    forM_ [AuthorityRead, AuthorityInteraction] $ \authority ->
      it ("gives tool-specific rule guidance without a Bash example for " <> show authority) $ do
        let reason = headlessAskDeniedReason ModeDefault authority
        reason `shouldSatisfy` T.isInfixOf "permission_rules"
        reason `shouldNotSatisfy` T.isInfixOf "run_command"
        reason `shouldNotSatisfy` T.isInfixOf "--permission-mode acceptEdits"

  describe "headlessAskBlockedMessage" $ do
    it "describes acceptEdits when all approval denials were file edits in default mode" $ do
      let message = headlessAskBlockedMessage ModeDefault [AuthorityWorkspaceWrite]
      message `shouldSatisfy` T.isInfixOf "--permission-mode acceptEdits allows file edits"
      message `shouldNotSatisfy` T.isInfixOf "run_command"

    forM_ [ModeDefault, ModeAcceptEdits] $ \mode ->
      forM_ [[AuthorityCommand], [AuthorityWorkspaceWrite, AuthorityCommand]] $ \authorities ->
        it ("names the canonical Bash rule for " <> show authorities <> " in " <> show mode) $ do
          let message = headlessAskBlockedMessage mode authorities
          message `shouldSatisfy` T.isInfixOf "permission_rules"
          message `shouldSatisfy` T.isInfixOf "run_command"
          message `shouldNotSatisfy` T.isInfixOf "--permission-mode acceptEdits"

    it "does not repeat the active acceptEdits mode when all file edits require approval" $ do
      let message = headlessAskBlockedMessage ModeAcceptEdits [AuthorityWorkspaceWrite]
      message `shouldSatisfy` T.isInfixOf "permission_rules"
      message `shouldNotSatisfy` T.isInfixOf "--permission-mode acceptEdits"

goalSpec :: Spec
goalSpec = describe "/goal text" $ do
  it "counts UTF-16 code units at the condition limit" $ do
    let atLimit = T.replicate 2000 "\x1F680"
    goalLength atLimit `shouldBe` 4000
    goalLengthError (atLimit <> "!") `shouldBe`
      "Goal condition is limited to 4000 characters (got 4001)"
    goalLength "a\x0301" `shouldBe` 2

  it "sends the condition itself as the kickoff directive" $ do
    goalKickoff "Keep the build green" `shouldBe`
      "A session-scoped Stop hook is now active with condition: \"Keep the build green\". Briefly acknowledge the goal, then immediately start (or continue) working toward it: treat the condition itself as your directive and do not pause to ask the user what to do. The hook will block stopping until the condition holds. It auto-clears once the condition is met, so do not tell the user to run `/goal clear` after success; that is only for clearing a goal early."

  it "reports no goal and an unevaluated goal differently" $ do
    goalStatusText Nothing `shouldBe` "No goal set. Usage: /goal <condition>"
    goalStatusText (Just (initialGoalState "Keep the build green")) `shouldBe`
      "Goal active: Keep the build green (not yet evaluated)\nRunning for 0s · 0 tokens\n/goal clear to stop early"

  it "shows the last check for an active goal and freezes the achieved summary" $ do
    let fresh = goalStateAt 10 (initialGoalState "Keep the build green")
        active = (goalStateAt 69.5 fresh)
          { gsTurnCount = 1, gsTokens = 1150, gsLastReason = Just "Run checks." }
        achieved = goalStateAt 1000 (active { gsStatus = GoalAchieved })
    goalStatusText (Just active) `shouldBe`
      "Goal active: Keep the build green (1 turn)\nRunning for 1m 0s · 1.1k tokens\nLast check: Run checks.\n/goal clear to stop early"
    goalStatusText (Just achieved) `shouldBe`
      "Goal achieved: Keep the build green (1m 0s · 1 turn · 1.1k tokens)\n/goal <condition> to set another"
    goalSummaryText (active { gsElapsedSeconds = 3905, gsTokens = 2500000, gsTurnCount = 2 })
      `shouldBe` "1h 5m · 2 turns · 2.5M tokens"
    goalStatusText (Just (active { gsStatus = GoalFailed })) `shouldBe`
      "No goal set. Usage: /goal <condition>"
