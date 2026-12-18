{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Hach.CoreSpec (spec) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import Hach.Core
import Hach.CLI (isHeadlessGoalSuccess, resolveHeadlessExitCode)
import Hach.Interpreter.Pure
import Hach.Sessions (buildSessionHistory)
import Hach.Tools
import Hach.Types
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode(..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.Hspec
import Test.QuickCheck (choose, forAll)

spec :: Spec
spec = do
  describe "typed headless approval outcomes (Issue #288)" $ do
    let headless = ToolPermissionDenied (HeadlessAskDenied ModeDefault AuthorityWorkspaceWrite)
    it "ignores policy and hook denials as evidence of execution" $ do
      outcomesBlockedByHeadlessAsks
        [headless, ToolPermissionDenied (PolicyDenied "arbitrary wording"), ToolHookBlocked]
        `shouldBe` True
    it "does not let a read count as a mutation, but counts any executed mutation" $ do
      outcomesBlockedByHeadlessAsks [headless, ToolExecuted AuthorityRead] `shouldBe` True
      outcomesBlockedByHeadlessAsks [headless, ToolExecuted AuthorityInteraction] `shouldBe` True
      outcomesBlockedByHeadlessAsks [headless, ToolExecuted AuthorityWorkspaceWrite] `shouldBe` False
      outcomesBlockedByHeadlessAsks [headless, ToolExecuted AuthorityCommand] `shouldBe` False
    it "does not report denied interactions as blocked writes" $ do
      let deniedInteraction = ToolPermissionDenied (HeadlessAskDenied ModeDefault AuthorityInteraction)
      outcomesBlockedByHeadlessAsks [deniedInteraction, ToolExecuted AuthorityInteraction] `shouldBe` False
      outcomesBlockedByHeadlessAsks [deniedInteraction] `shouldBe` False
      outcomesBlockedByHeadlessAsks [deniedInteraction, headless] `shouldBe` True
      headlessAskBlockedMessageForOutcomes [deniedInteraction, headless]
        `shouldBe` headlessAskBlockedMessage ModeDefault [AuthorityWorkspaceWrite]
    it "does not infer headless approval failures from diagnostic text" $ do
      outcomesBlockedByHeadlessAsks
        [ToolPermissionDenied (PolicyDenied (headlessAskDeniedReason ModeDefault AuthorityWorkspaceWrite))]
        `shouldBe` False

  let baseConfig = AgentConfig
        { cfgModel = "test-model"
        , cfgSystemPrompt = Just "You are an assistant."
        , cfgMaxTurns = Just 20
        , cfgMaxBudgetUsd = Nothing
        , cfgAutoCompactLimit = Nothing
        }

  describe "automatic context compaction" $ do
    let config = baseConfig { cfgAutoCompactLimit = Just 150000 }
        usage tokens = Just (mkTokenUsage (tokens - 1) 1 tokens)
        start = T.replicate 1024 "α"
        end = T.replicate 1024 "ω"
        output = start <> T.replicate 6000 "x" <> end
        excerpt = start <> "\n[Middle of tool result omitted by Hach]\n" <> end
        call = ToolCall "read-1" "read_file" "{\"path\":\"report.txt\"}"
        callMsg = AssistantMsg (Just "Reading report") [call]
        resultMsg = ToolMsg "read-1" "read_file"
        prompt = [SystemMsg "Follow the project rules.", UserMsg "Check the report."]
        readReport tokens _ _ = Right (AssistantResponse (Just "Reading report") [call] tokens)
        answer = AssistantMsg (Just "Report checked.") []
        complete history =
          let env = emptyMockEnv
                { mockLLMSteps = [\_ _ -> Right (AssistantResponse (Just "Report checked.") [] (usage 150000))] }
              ((_, nextHistory, _), _) = runPure env (agentLoop config [] history)
          in nextHistory

    it "shortens a tool-heavy first turn at the threshold and preserves the final answer" $ do
      let nextCall = ToolCall "read-2" "read_file" "{\"path\":\"details.txt\"}"
          nextCallMsg = AssistantMsg Nothing [nextCall]
          nextResultMsg = ToolMsg "read-2" "read_file" output
          firstExchange = prompt ++ [callMsg, resultMsg excerpt]
          nextExchange = firstExchange ++ [nextCallMsg, nextResultMsg]
          steps =
            [ readReport (usage 150000)
            , \history _ ->
                if history == firstExchange
                  then Right (AssistantResponse Nothing [nextCall] Nothing)
                  else Left "The first tool exchange did not arrive compacted."
            , \history _ ->
                if history == nextExchange
                  then Right (AssistantResponse (Just "Report checked.") [] Nothing)
                  else Left "The response without usage changed the second tool result."
            ]
          env = emptyMockEnv
            { mockLLMSteps = steps
            , mockFiles = Map.fromList [("report.txt", output), ("details.txt", output)]
            }
          (result, _) = runPure env (agentLoop config allToolDefs prompt)
      result `shouldBe` (AgentCompleted "Report checked.", nextExchange ++ [answer], 0)

    it "publishes each raw result before its post-hook and compacts after the batch" $ do
      let hookNote = "\n[Additional Context]: hook receipt"
          nextCall = ToolCall "read-2" "read_file" "{\"path\":\"absent.txt\"}"
          hookStart = EvHookTriggered "PostToolUse" "starting"
          markPostHook program = case program of
            Free op@(RunHook HookPostToolUse _ _) -> logEvent hookStart >> Free (markPostHook <$> op)
            Free op -> Free (markPostHook <$> op)
            Pure result -> Pure result
          env = emptyMockEnv
            { mockFiles = Map.singleton "report.txt" output
            , mockHooks = \event _ -> if event == HookPostToolUse
                then defaultHookResult { hrAdditionalContext = Just "hook receipt" } else defaultHookResult
            , mockLLMSteps =
                [ \_ _ -> Right (AssistantResponse Nothing [call, nextCall] (usage 150000))
                , \_ _ -> Right (AssistantResponse (Just "Report checked.") [] Nothing)
                ]
            }
          ((_, history, _), endEnv) = runPure env (markPostHook (agentLoop config allToolDefs prompt))
          relevant = \case
            EvToolResult{} -> True
            EvPostToolContext{} -> True
            EvContextCompacted -> True
            event -> event == hookStart
          failure = ToolError "File not found: absent.txt"
          failureWithHook = toolResultToText failure <> hookNote
      filter relevant (mockEvents endEnv) `shouldBe`
        [ EvToolResult "read_file" (ToolSuccess output)
        , hookStart
        , EvPostToolContext (output <> hookNote)
        , EvToolResult "read_file" failure
        , hookStart
        , EvPostToolContext failureWithHook
        , EvContextCompacted
        ]
      [text | m <- history, Just text <- [case m of ToolMsg _ _ t -> Just t; ToolOutcomeMsg ToolOutcomeError _ _ t -> Just t; _ -> Nothing]] `shouldBe`
        [ start <> "\n[Middle of tool result omitted by Hach]\n" <> T.takeEnd 1024 (output <> hookNote)
        , failureWithHook
        ]

    it "leaves history intact below the threshold even when session usage crosses it, and when disabled" $ do
      let full = prompt ++ [callMsg, resultMsg output]
          run cfg tokens = fst $ runPure
            emptyMockEnv
              { mockLLMSteps =
                  [readReport tokens, \_ _ -> Right (AssistantResponse (Just "Report checked.") [] tokens)]
              , mockFiles = Map.singleton "report.txt" output
              }
            (agentLoop cfg allToolDefs prompt)
          expected = (AgentCompleted "Report checked.", full ++ [answer], 0)
      run config (usage 149999) `shouldBe` expected
      run baseConfig (usage 150000) `shouldBe` expected

    it "compacts multi-turn history for follow-up even when the threshold response is a final answer" $ do
      let full = prompt ++ [callMsg, resultMsg output, answer, UserMsg "What was the conclusion?"]
          followUp _ _ = Right (AssistantResponse (Just "The report passed.") [] (usage 150001))
          ((result, history, spent), _) = runPure emptyMockEnv { mockLLMSteps = [followUp] }
            (agentLoop config [] full)
          resumed = buildSessionHistory "New system prompt" (Just history) "Check again."
      result `shouldBe` AgentCompleted "The report passed."
      spent `shouldBe` 0
      resumed `shouldBe`
        [ SystemMsg "New system prompt", UserMsg "Check the report.", callMsg, resultMsg excerpt
        , answer, UserMsg "What was the conclusion?", AssistantMsg (Just "The report passed.") []
        , UserMsg "Check again."
        ]

    it "keeps 4,096 characters and shortens a result one character longer" $ do
      forM_ [(2048, False), (2049, True)] $ \(middleLength, shortens) -> do
        let toolText = start <> T.replicate middleLength "x" <> end
            full = prompt ++ [callMsg, resultMsg toolText]
            expected = prompt ++ [callMsg, resultMsg (if shortens then excerpt else toolText), answer]
        complete full `shouldBe` expected

    it "preserves already-short results and compacts longer ones only once" $
      forAll (choose (0, 6000)) $ \middleLength ->
        let toolText = start <> T.replicate middleLength "x" <> end
            full = prompt ++ [callMsg, resultMsg toolText]
            expected = prompt ++ [callMsg, resultMsg (if middleLength > 2048 then excerpt else toolText)]
            firstHistory = complete full
            secondHistory = complete firstHistory
        in (firstHistory, secondHistory) == (expected ++ [answer], expected ++ [answer, answer])

    it "preserves history on an inference error" $ do
      let full = prompt ++ [callMsg, resultMsg output, answer, UserMsg "Check again."]
          env = emptyMockEnv { mockLLMSteps = [\_ _ -> Left "inference unavailable"] }
          (result, _) = runPure env (agentLoop config [] full)
      result `shouldBe` (AgentFailed "inference unavailable", full, 0)

    it "does not add a model call or any spend when the tool response reaches the budget" $ do
      let budgetConfig = config { cfgMaxBudgetUsd = Just 1 }
          billed = (mkTokenUsage 149999 1 150000) { tuCost = Just 1 }
          env = emptyMockEnv
            { mockLLMSteps = [readReport (Just billed), \_ _ -> error "unexpected model request"]
            , mockFiles = Map.singleton "report.txt" output
            }
          (result, _) = runPure env (agentLoop budgetConfig allToolDefs prompt)
      result `shouldBe` (AgentBudgetExceeded 1 1, prompt ++ [callMsg, resultMsg excerpt], 1)

    it "uses main-model usage while preserving the active goal, evaluator evidence, and outcome" $ do
      let condition = "The report passes."
          env = emptyMockEnv
            { mockLLMSteps =
                [ readReport (usage 149999)
                , \_ _ -> Right (AssistantResponse (Just "Report checked.") [] (usage 149999))
                , \history _ ->
                    if resultMsg output `elem` history && any hasGoalGuidance history
                      then Right (AssistantResponse (Just "The report passed.") [] (usage 150000))
                      else Left "Evaluator usage changed model history or goal guidance was lost."
                ]
            , mockFiles = Map.singleton "report.txt" output
            , mockGoalEvaluations =
                [ \_ _ -> GoalEvaluation GoalNotYetMet "State the conclusion." (usage 200000)
                , \goal history ->
                    if goal == condition && resultMsg output `elem` history && answer `elem` history
                      then GoalEvaluation GoalMet "The report passed." Nothing
                      else GoalEvaluatorError "Compaction lost goal evidence." Nothing
                ]
            }
          hasGoalGuidance (GoalGuidanceMsg message) = ("\nGoal: " <> condition) `T.isSuffixOf` message
          hasGoalGuidance _ = False
          ((result, history, goal, _), _) = runPure env (goalLoop config allToolDefs condition 8 prompt)
      result `shouldBe` AgentCompleted "The report passed."
      gsStatus goal `shouldBe` GoalAchieved
      gsLastReason goal `shouldBe` Just "The report passed."
      history `shouldContain` [resultMsg excerpt]
      history `shouldNotContain` [resultMsg output]
      history `shouldSatisfy` any (\case GoalNoticeMsg notice -> condition `T.isInfixOf` notice; _ -> False)

    it "keeps the full resumed user prompt across evaluator continuations with identical guidance" $ do
      let condition = "The report passes."
          reason = T.replicate 3000 "x"
          request = "Goal not yet met (turn 1 · 0s · 0 tokens): " <> reason <> "\nGoal: " <> condition
          initial = buildSessionHistory "Rules" (Just (prompt ++ [answer])) request
          reply tokens _ _ = Right (AssistantResponse (Just "Working.") [] tokens)
          checkIdenticalGuidance history tools = case reverse history of
            GoalGuidanceMsg guidance : _ | guidance == request -> reply Nothing history tools
            UserMsg guidance : _ | guidance == request -> reply Nothing history tools
            _ -> Left "The fixture did not produce guidance identical to the prompt."
          env = emptyMockEnv
            { mockLLMSteps =
                [ reply Nothing
                , checkIdenticalGuidance
                , reply Nothing
                , reply (usage 150000)
                , \history _ ->
                    if UserMsg request `elem` history
                      then Right (AssistantResponse (Just "The report passed.") [] (usage 150000))
                      else Left "The original request was shortened or removed."
                ]
            , mockGoalEvaluations =
                replicate 4 (\_ _ -> GoalEvaluation GoalNotYetMet reason Nothing) ++
                [\_ _ -> GoalEvaluation GoalMet "The report passed." Nothing]
            }
          ((result, history, goal, _), _) =
            runPure env (goalLoopFrom config [] (initialGoalState condition) 8 initial)
      result `shouldBe` AgentCompleted "The report passed."
      gsStatus goal `shouldBe` GoalAchieved
      [message | message@(UserMsg _) <- history] `shouldBe` [UserMsg "Check the report.", UserMsg request]

    it "shows fresh results to the model and retains evicted tool evidence for later goal checks" $ do
      let condition = "The report passes."
          evidence = start <> T.replicate 1450 "x" <> "PASS-MARKER" <> T.replicate 1450 "x" <> end
          detailsPath index = "details-" ++ show (index :: Int) ++ ".txt"
          detailsCall index =
            ToolCall (T.pack (detailsPath index)) "read_file"
              ("{\"path\":\"" <> T.pack (detailsPath index) <> "\"}")
          lastDetails = ToolMsg (callId (detailsCall unproductiveRepeatLimit)) "read_file"
          readDetails tool _ _ = Right (AssistantResponse Nothing [tool] (usage 150000))
          checkEvidence expected description index history tools =
            if expected `elem` history then readDetails (detailsCall index) history tools else Left description
          finalStep history _
            | any (\case ToolMsg "read-1" _ _ -> True; _ -> False) history =
                Left "The oldest tool batch was not evicted from the model history."
            | lastDetails output `notElem` history =
                Left "The final fresh tool result was already shortened."
            | otherwise = Right (AssistantResponse (Just "Report checked.") [] (usage 149999))
          env = emptyMockEnv
            { mockLLMSteps =
                [ readReport (usage 150000)
                , checkEvidence (resultMsg evidence) "Fresh evidence was already shortened." 1
                , checkEvidence (resultMsg excerpt) "Previously seen output was not shortened." 2
                ] ++ map (readDetails . detailsCall) [3 .. unproductiveRepeatLimit] ++
                [ finalStep
                , \_ _ -> Right (AssistantResponse (Just "The report passed.") [] (usage 149999))
                ]
            , mockFiles = Map.fromList
                (("report.txt", evidence) : [(detailsPath index, output) | index <- [1 .. unproductiveRepeatLimit]])
            , mockGoalEvaluations =
                [ \_ _ -> GoalEvaluation GoalNotYetMet "State the conclusion." Nothing
                , \_ history ->
                    if resultMsg evidence `elem` history
                      then GoalEvaluation GoalMet "Found PASS-MARKER." Nothing
                      else GoalEvaluatorError "The transcript lost PASS-MARKER." Nothing
                ]
            }
          ((result, history, goal, _), endEnv) = runPure env (goalLoop config allToolDefs condition 8 prompt)
          checkpoints = [saved | EvGoalCheckpoint gs saved _ <- mockEvents endEnv, gsStatus gs == GoalActive,
                                 AssistantMsg (Just answer) [] : _ <- [reverse saved],
                                 answer `elem` ["Report checked.", "The report passed."]]
      result `shouldBe` AgentCompleted "The report passed."
      gsStatus goal `shouldBe` GoalAchieved
      length checkpoints `shouldBe` 2
      forM_ checkpoints $ \saved -> do
        saved `shouldNotContain` [resultMsg evidence]
        saved `shouldContain` [lastDetails excerpt]
      history `shouldNotContain` [callMsg]
      history `shouldNotContain` [resultMsg evidence]
      history `shouldContain` [lastDetails excerpt]
      history `shouldNotContain` [lastDetails output]

    it "fills an evicted opening reply and keeps five read-only batches for the repeat guard" $ do
      let openingConfig = config { cfgMaxTurns = Just 1 }
          openingEnv = emptyMockEnv
            { mockLLMSteps = [readReport Nothing]
            , mockFiles = Map.singleton "report.txt" output
            }
          ((openingResult, openingHistory, _), _) = runPure openingEnv (agentLoop openingConfig allToolDefs prompt)
          resumed = buildSessionHistory "Rules" (Just openingHistory) "Read the details."
          repeatedCalls =
            [ ToolCall ("repeat-" <> T.pack (show index)) "read_file" "{\"path\":\"details.txt\"}"
            | index <- [1 .. unproductiveRepeatLimit]
            ]
          step tool _ _ = Right (AssistantResponse Nothing [tool] (usage 150000))
          env = emptyMockEnv
            { mockLLMSteps = map step repeatedCalls
            , mockFiles = Map.singleton "details.txt" output
            }
          ((result, history, _), endEnv) = runPure env (agentLoop config allToolDefs resumed)
          retainedBatch tool = [AssistantMsg Nothing [tool], ToolMsg (callId tool) "read_file" excerpt]
          expectedHistory =
            [ SystemMsg "Rules", UserMsg "Check the report."
            , AssistantMsg (Just "[Earlier reply omitted by Hach]") [], UserMsg "Read the details."
            ] ++ concatMap retainedBatch repeatedCalls
      openingResult `shouldBe` AgentMaxTurnsReached 1
      result `shouldSatisfy` \case
        AgentFailed err -> "Unproductive repeated tool call: read_file" `T.isPrefixOf` err
        _ -> False
      length [() | EvPromptingLLM _ <- mockEvents endEnv] `shouldBe` unproductiveRepeatLimit
      history `shouldBe` expectedHistory
      complete history `shouldBe` (history ++ [answer])

  describe "agentLoop with Pure Interpreter" $ do
    it "completes immediately when model returns direct answer" $ do
      let step1 _ _ = Right $ AssistantResponse (Just "Hello world!") [] Nothing
          env = emptyMockEnv { mockLLMSteps = [step1] }
          initHist = [UserMsg "Hi"]
          ((result, finalHist, _), endEnv) = runPure env (agentLoop baseConfig [] initHist)

      result `shouldBe` AgentCompleted "Hello world!"
      length finalHist `shouldBe` 2
      last finalHist `shouldBe` AssistantMsg (Just "Hello world!") []
      -- Verify event logging
      mockEvents endEnv `shouldContain` [EvDone "Hello world!"]

    it "executes a tool call and passes observation back to model in next turn" $ do
      let toolCall1 = ToolCall
            { callId = "call_1"
            , functionName = "read_file"
            , callArgsRaw = "{\"path\":\"hello.txt\"}"
            }
          -- Turn 1: model calls read_file
          step1 _ _ = Right $ AssistantResponse Nothing [toolCall1] Nothing
          -- Turn 2: model sees file content and completes
          step2 hist _ =
            case last hist of
              ToolMsg "call_1" "read_file" content ->
                Right $ AssistantResponse (Just ("The file says: " <> content)) [] Nothing
              _ ->
                Right $ AssistantResponse (Just "Failed to get tool output") [] Nothing

          env = emptyMockEnv
            { mockLLMSteps = [step1, step2]
            , mockFiles = Map.fromList [("hello.txt", "Functional Pearl")]
            }
          initHist = [UserMsg "Read hello.txt"]
          ((result, finalHist, _), endEnv) = runPure env (agentLoop baseConfig allToolDefs initHist)

      result `shouldBe` AgentCompleted "The file says: Functional Pearl"
      -- History should be: [UserMsg, AssistantMsg (with tool_calls), ToolMsg (result), AssistantMsg (final)]
      length finalHist `shouldBe` 4
      case finalHist of
        [ UserMsg _
          , AssistantMsg Nothing [tc]
          , ToolMsg "call_1" "read_file" "Functional Pearl"
          , AssistantMsg (Just ans) []
          ] -> do
            callId tc `shouldBe` "call_1"
            ans `shouldBe` "The file says: Functional Pearl"
        _ -> expectationFailure ("Unexpected final history shape: " <> show finalHist)

      -- Verify events contain tool execution
      mockEvents endEnv `shouldContain` [EvToolCall "read_file" "{\"path\":\"hello.txt\"}"]

    it "authorizes a read alias under its registry canonical name" $ do
      let call = ToolCall "glob-call" "Glob" "{\"pattern\":\"*.hs\"}"
          step1 _ _ = Right (AssistantResponse Nothing [call] Nothing)
          step2 _ _ = Right (AssistantResponse (Just "done") [] Nothing)
          env = emptyMockEnv
            { mockLLMSteps = [step1, step2]
            , mockFiles = Map.fromList [("src/Main.hs", "module Main where")]
            , mockPermissions = \tool _ -> tool == "find_files"
            }
          ((result, finalHistory, _), _) = runPure env (agentLoop baseConfig allToolDefs [UserMsg "Find Haskell files"])
      result `shouldBe` AgentCompleted "done"
      finalHistory `shouldSatisfy` \history ->
        any (\case ToolMsg "glob-call" "Glob" output -> "src/Main.hs" `T.isInfixOf` output; _ -> False) history

    it "authorizes interaction aliases under their registry canonical name" $ do
      let call = ToolCall "message-call" "send_message" "{\"agent_id\":\"agent-1\",\"message\":\"hello\"}"
          step1 _ _ = Right (AssistantResponse Nothing [call] Nothing)
          step2 _ _ = Right (AssistantResponse (Just "done") [] Nothing)
          env = emptyMockEnv
            { mockLLMSteps = [step1, step2]
            , mockPermissions = \tool _ -> tool /= "SendMessage"
            }
          ((result, finalHistory, _), _) = runPure env (agentLoop baseConfig allToolDefs [UserMsg "Message the agent"])
      result `shouldBe` AgentCompleted "done"
      finalHistory `shouldSatisfy` \history ->
        any (\case ToolOutcomeMsg ToolOutcomeDenied "message-call" "send_message" output -> "denied" `T.isInfixOf` output; _ -> False) history

    it "rejects unknown and unresolved calls before permissions and execution" $ do
      let unknown = ToolCall "unknown" "not_registered" "{}"
          unresolved = ToolCall "unresolved" "Bash" "{}"
          step1 _ _ = Right (AssistantResponse Nothing [unknown, unresolved] Nothing)
          step2 _ _ = Right (AssistantResponse (Just "done") [] Nothing)
          env = emptyMockEnv
            { mockLLMSteps = [step1, step2]
            , mockPermissions = \_ _ -> error "permissions must not run for rejected calls"
            }
          ((result, history, _), _) = runPure env (agentLoop baseConfig allToolDefs [UserMsg "Call tools"])
      result `shouldBe` AgentCompleted "done"
      history `shouldSatisfy` \messages ->
        any (\case ToolOutcomeMsg ToolOutcomeError "unknown" "not_registered" output -> output == "Error: Unknown tool function: not_registered"; _ -> False) messages
          && any (\case ToolOutcomeMsg ToolOutcomeError "unresolved" "Bash" output -> "Failed to parse run_command args" `T.isInfixOf` output; _ -> False) messages

    it "supports writing files purely" $ do
      let writeCall = ToolCall
            { callId = "call_write"
            , functionName = "write_file"
            , callArgsRaw = "{\"path\":\"out.txt\",\"content\":\"Pearls in Haskell\"}"
            }
          step1 _ _ = Right $ AssistantResponse Nothing [writeCall] Nothing
          step2 _ _ = Right $ AssistantResponse (Just "Wrote successfully!") [] Nothing
          env = emptyMockEnv { mockLLMSteps = [step1, step2] }
          initHist = [UserMsg "Write out.txt"]
          ((result, _, _), endEnv) = runPure env (agentLoop baseConfig allToolDefs initHist)

      result `shouldBe` AgentCompleted "Wrote successfully!"
      Map.lookup "out.txt" (mockFiles endEnv) `shouldBe` Just "Pearls in Haskell"

    it "propagates token usage metadata in EvLLMResponse" $ do
      let usage = mkTokenUsage 150 40 190
          step1 _ _ = Right $ AssistantResponse (Just "Tokens measured") [] (Just usage)
          env = emptyMockEnv { mockLLMSteps = [step1] }
          initHist = [UserMsg "Check tokens"]
          (_, endEnv) = runPure env (agentLoop baseConfig [] initHist)

      mockEvents endEnv `shouldContain` [EvLLMResponse (Just "Tokens measured") [] (Just usage)]

    it "terminates when maximum turns are reached" $ do
      let loopConfig = baseConfig { cfgMaxTurns = Just 2 }
      let infiniteToolCall = ToolCall
            { callId = "loop_call"
            , functionName = "read_file"
            , callArgsRaw = "{\"path\":\"hello.txt\"}"
            }
          stepLoop _ _ = Right $ AssistantResponse Nothing [infiniteToolCall] Nothing
          -- Model keeps calling the tool infinitely
          env = emptyMockEnv
            { mockLLMSteps = repeat stepLoop
            , mockFiles = Map.fromList [("hello.txt", "data")]
            }
          ((result, _, _), _) = runPure env (agentLoop loopConfig allToolDefs [UserMsg "Run forever"])

      result `shouldBe` AgentMaxTurnsReached 2

    it "aborts before any LLM call when the spending budget is 0" $ do
      let cfg = baseConfig { cfgMaxBudgetUsd = Just 0 }
          env = emptyMockEnv
            { mockLLMSteps =
                [\_ _ -> Right (AssistantResponse (Just "should not run") [] Nothing)]
            }
          ((result, _, _), endEnv) = runPure env (agentLoop cfg [] [UserMsg "Hi"])
      result `shouldBe` AgentBudgetExceeded 0 0
      mockEvents endEnv `shouldContain` [EvError "Budget exceeded"]
      mockEvents endEnv `shouldNotContain` [EvPromptingLLM 1]

    it "stops before the next billable turn once reported spend meets the budget" $ do
      let cfg = baseConfig { cfgMaxBudgetUsd = Just 0.5 }
          usage = (mkTokenUsage 10 5 15) { tuCost = Just 0.6 }
          toolCall = ToolCall
            { callId = "call_1"
            , functionName = "read_file"
            , callArgsRaw = "{\"path\":\"hello.txt\"}"
            }
          step1 _ _ = Right $ AssistantResponse Nothing [toolCall] (Just usage)
          step2 _ _ = Right $ AssistantResponse (Just "should not run") [] Nothing
          env = emptyMockEnv
            { mockLLMSteps = [step1, step2]
            , mockFiles = Map.fromList [("hello.txt", "data")]
            }
          ((result, _, _), endEnv) = runPure env (agentLoop cfg allToolDefs [UserMsg "Go"])
      result `shouldBe` AgentBudgetExceeded 0.6 0.5
      mockEvents endEnv `shouldNotContain` [EvDone "should not run"]

    it "does not enforce a budget when cfgMaxBudgetUsd is Nothing" $ do
      let usage = (mkTokenUsage 10 5 15) { tuCost = Just 9.99 }
          step1 _ _ = Right $ AssistantResponse (Just "done") [] (Just usage)
          env = emptyMockEnv { mockLLMSteps = [step1] }
          ((result, _, _), _) = runPure env (agentLoop baseConfig [] [UserMsg "Hi"])
      result `shouldBe` AgentCompleted "done"

    it "reports the summed spend of every request in the run (Issue #253)" $ do
      let usage c = (mkTokenUsage 10 5 15) { tuCost = Just c }
          toolCall = ToolCall "call_1" "read_file" "{\"path\":\"hello.txt\"}"
          step1 _ _ = Right $ AssistantResponse Nothing [toolCall] (Just (usage 0.25))
          step2 _ _ = Right $ AssistantResponse (Just "done") [] (Just (usage 0.5))
          env = emptyMockEnv
            { mockLLMSteps = [step1, step2]
            , mockFiles = Map.fromList [("hello.txt", "data")]
            }
          ((result, _, spent), _) = runPure env (agentLoop baseConfig allToolDefs [UserMsg "Go"])
      result `shouldBe` AgentCompleted "done"
      spent `shouldBe` 0.75

    it "still stops on max turns when a budget is also configured" $ do
      let cfg = baseConfig { cfgMaxTurns = Just 1, cfgMaxBudgetUsd = Just 100 }
          toolCall = ToolCall
            { callId = "loop_call"
            , functionName = "read_file"
            , callArgsRaw = "{\"path\":\"hello.txt\"}"
            }
          stepLoop _ _ = Right $ AssistantResponse Nothing [toolCall] Nothing
          env = emptyMockEnv
            { mockLLMSteps = repeat stepLoop
            , mockFiles = Map.fromList [("hello.txt", "data")]
            }
          ((result, _, _), _) = runPure env (agentLoop cfg allToolDefs [UserMsg "Run"])
      result `shouldBe` AgentMaxTurnsReached 1

    it "runs past the old default of 10 turns when cfgMaxTurns is Nothing (unlimited)" $ do
      let stepLoop hist _ =
            let n = length hist
                toolCall = ToolCall
                  { callId = "call_loop"
                  , functionName = "read_file"
                  , callArgsRaw = "{\"path\":\"hello-" <> T.pack (show n) <> ".txt\"}"
                  }
            in Right $ AssistantResponse Nothing [toolCall] Nothing
          stepFinal _ _ = Right $ AssistantResponse (Just "Finally done!") [] Nothing
          unlimitedConfig = baseConfig { cfgMaxTurns = Nothing }
          -- 12 tool-calling turns, then a final answer on turn 13.
          env = emptyMockEnv
            { mockLLMSteps = replicate 12 stepLoop ++ [stepFinal]
            , mockFiles = Map.fromList [("hello.txt", "data")]
            }
          ((result, _, _), _) = runPure env (agentLoop unlimitedConfig allToolDefs [UserMsg "Run long"])

      result `shouldBe` AgentCompleted "Finally done!"

    it "never terminates with AgentMaxTurnsReached when cfgMaxTurns is Nothing" $ do
      let stepLoop hist _ =
            let n = length hist
                toolCall = ToolCall
                  { callId = "call_loop"
                  , functionName = "read_file"
                  , callArgsRaw = "{\"path\":\"hello-" <> T.pack (show n) <> ".txt\"}"
                  }
            in Right $ AssistantResponse Nothing [toolCall] Nothing
          stepFinal _ _ = Right $ AssistantResponse (Just "Done") [] Nothing
          unlimitedConfig = baseConfig { cfgMaxTurns = Nothing }
          env = emptyMockEnv
            { mockLLMSteps = replicate 100 stepLoop ++ [stepFinal]
            , mockFiles = Map.fromList [("hello.txt", "data")]
            }
          ((result, _, _), _) = runPure env (agentLoop unlimitedConfig allToolDefs [UserMsg "Run very long"])

      result `shouldNotBe` AgentMaxTurnsReached 100
      result `shouldBe` AgentCompleted "Done"

    it "terminates with AgentFailed when model returns an error" $ do
      let stepError _ _ = Left "401 Unauthorized"
          env = emptyMockEnv { mockLLMSteps = [stepError] }
          initHist = [UserMsg "Fail please"]
          ((result, finalHist, _), endEnv) = runPure env (agentLoop baseConfig [] initHist)

      result `shouldBe` AgentFailed "401 Unauthorized"
      finalHist `shouldBe` initHist
      mockEvents endEnv `shouldContain` [EvError "401 Unauthorized"]

    it "fails fast when the same read-only tool and arguments repeat with no intervening edit" $ do
      let repeated = ToolCall
            { callId = "loop_call"
            , functionName = "grep_search"
            , callArgsRaw = "{\"query\":\"hach/0.1.9.0\",\"path\":\"src/Hach/Tools.hs\"}"
            }
          stepLoop _ _ = Right $ AssistantResponse Nothing [repeated] Nothing
          stepFinal _ _ = Right $ AssistantResponse (Just "never reached") [] Nothing
          unlimitedConfig = baseConfig { cfgMaxTurns = Nothing }
          env = emptyMockEnv
            { mockLLMSteps = replicate (unproductiveRepeatLimit + 3) stepLoop ++ [stepFinal]
            , mockFiles = Map.fromList [("src/Hach/Tools.hs", "module Hach.Tools")]
            }
          ((result, _, _), endEnv) =
            runPure env (agentLoop unlimitedConfig allToolDefs [UserMsg "Bump the version"])
          promptCount = length [() | EvPromptingLLM _ <- mockEvents endEnv]
      case result of
        AgentFailed err -> do
          T.toLower err `shouldSatisfy` T.isInfixOf "repeated"
          err `shouldSatisfy` T.isInfixOf "grep_search"
          mockEvents endEnv `shouldContain` [EvError err]
        other -> expectationFailure ("expected AgentFailed, got: " <> show other)
      promptCount `shouldBe` unproductiveRepeatLimit
      mockEvents endEnv `shouldNotContain` [EvDone "never reached"]

    it "does not flag repeated reads interleaved with edits" $ do
      let readCall = ToolCall "r" "read_file" "{\"path\":\"hello.txt\"}"
          writeCall = ToolCall "w" "write_file" "{\"path\":\"hello.txt\",\"content\":\"next\"}"
          stepRead _ _ = Right $ AssistantResponse Nothing [readCall] Nothing
          stepWrite _ _ = Right $ AssistantResponse Nothing [writeCall] Nothing
          stepFinal _ _ = Right $ AssistantResponse (Just "edited") [] Nothing
          env = emptyMockEnv
            { mockLLMSteps = concat (replicate 4 [stepRead, stepWrite]) ++ [stepFinal]
            , mockFiles = Map.fromList [("hello.txt", "data")]
            }
          ((result, _, _), _) = runPure env (agentLoop baseConfig allToolDefs [UserMsg "Edit foo"])
      result `shouldBe` AgentCompleted "edited"

    it "does not flag consecutive reads of different files" $ do
      let stepLoop hist _ =
            let n = length hist
                call = ToolCall "r" "read_file" ("{\"path\":\"file-" <> T.pack (show n) <> ".txt\"}")
            in Right $ AssistantResponse Nothing [call] Nothing
          stepFinal _ _ = Right $ AssistantResponse (Just "surveyed") [] Nothing
          env = emptyMockEnv
            { mockLLMSteps = replicate (unproductiveRepeatLimit + 2) stepLoop ++ [stepFinal]
            }
          ((result, _, _), _) = runPure env (agentLoop baseConfig allToolDefs [UserMsg "Read many"])
      result `shouldBe` AgentCompleted "surveyed"

    it "treats near-identical JSON arguments as the same call" $ do
      let stepA _ _ = Right $ AssistantResponse Nothing
            [ToolCall "a" "grep_search" "{\"query\":\"needle\",\"path\":\"src\"}"] Nothing
          stepB _ _ = Right $ AssistantResponse Nothing
            [ToolCall "b" "grep_search" "{\"path\":\"src\",\"query\":\"needle\"}"] Nothing
          env = emptyMockEnv
            { mockLLMSteps = take unproductiveRepeatLimit (cycle [stepA, stepB])
            }
          ((result, _, _), _) = runPure env (agentLoop baseConfig allToolDefs [UserMsg "Search"])
      case result of
        AgentFailed err -> err `shouldSatisfy` T.isInfixOf "grep_search"
        other -> expectationFailure ("expected AgentFailed, got: " <> show other)

    it "treats registry aliases of the same read tool as one call" $ do
      let mk name = \_ _ -> Right $ AssistantResponse Nothing
            [ToolCall "g" name "{\"query\":\"needle\"}"] Nothing
          env = emptyMockEnv
            { mockLLMSteps = take unproductiveRepeatLimit [mk "grep_search", mk "Grep", mk "grep", mk "Grep", mk "grep_search"]
            }
          ((result, _, _), _) = runPure env (agentLoop baseConfig allToolDefs [UserMsg "Search"])
      case result of
        AgentFailed err -> err `shouldSatisfy` T.isInfixOf "grep_search"
        other -> expectationFailure ("expected AgentFailed, got: " <> show other)

    it "allows repeats just under the unproductive limit" $ do
      let call = ToolCall "r" "read_file" "{\"path\":\"hello.txt\"}"
          stepLoop _ _ = Right $ AssistantResponse Nothing [call] Nothing
          stepFinal _ _ = Right $ AssistantResponse (Just "done") [] Nothing
          env = emptyMockEnv
            { mockLLMSteps = replicate (unproductiveRepeatLimit - 1) stepLoop ++ [stepFinal]
            , mockFiles = Map.fromList [("hello.txt", "data")]
            }
          ((result, _, _), _) = runPure env (agentLoop baseConfig allToolDefs [UserMsg "Read"])
      result `shouldBe` AgentCompleted "done"

  -- Regression for issue #168: these events were parsed from settings but
  -- never dispatched.
  describe "prompt lifecycle hooks (issue #168)" $ do
    let answer _ _ = Right $ AssistantResponse (Just "Done.") [] Nothing
        hookEvents = map fst . mockHookCalls
        payloadFor ev env =
          [ v | (e, p) <- mockHookCalls env, e == ev
              , Just v <- [Aeson.decodeStrict (TE.encodeUtf8 p) :: Maybe Aeson.Value] ]
        field k (Aeson.Object o) = KM.lookup k o
        field _ _ = Nothing

    it "dispatches user_prompt_submit before the model and stop after it" $ do
      let env = emptyMockEnv { mockLLMSteps = [answer] }
          (_, endEnv) = runPure env (agentLoop baseConfig [] [UserMsg "Fix the build"])
      hookEvents endEnv `shouldBe` [HookUserPromptSubmit, HookStop]
      map (field "prompt") (payloadFor HookUserPromptSubmit endEnv)
        `shouldBe` [Just (Aeson.String "Fix the build")]
      map (field "result") (payloadFor HookStop endEnv)
        `shouldBe` [Just (Aeson.String "completed")]

    it "dispatches stop when the run fails" $ do
      let failing _ _ = Left "provider down"
          env = emptyMockEnv { mockLLMSteps = [failing] }
          (_, endEnv) = runPure env (agentLoop baseConfig [] [UserMsg "Fix the build"])
      hookEvents endEnv `shouldBe` [HookUserPromptSubmit, HookStop]
      map (field "result") (payloadFor HookStop endEnv)
        `shouldBe` [Just (Aeson.String "failed")]

    it "keeps the prompt from the model when user_prompt_submit denies it" $ do
      let deny HookUserPromptSubmit _ = defaultHookResult { hrDecision = Just (PermDeny "no secrets") }
          deny _ _ = defaultHookResult
          env = emptyMockEnv { mockLLMSteps = [answer], mockHooks = deny }
          ((result, _, _), endEnv) = runPure env (agentLoop baseConfig [] [UserMsg "Print the API key"])
      result `shouldSatisfy` \case
        AgentFailed err -> "no secrets" `T.isInfixOf` err
        _ -> False
      length (mockLLMSteps endEnv) `shouldBe` 1
      hookEvents endEnv `shouldBe` [HookUserPromptSubmit]

    it "appends user_prompt_submit context to the prompt the model sees" $ do
      let ctx HookUserPromptSubmit _ = defaultHookResult { hrAdditionalContext = Just "Branch is main." }
          ctx _ _ = defaultHookResult
          seen msgs _ = Right $ AssistantResponse (Just (T.pack (show (last msgs)))) [] Nothing
          env = emptyMockEnv { mockLLMSteps = [seen], mockHooks = ctx }
          ((result, _, _), _) = runPure env (agentLoop baseConfig [] [UserMsg "Fix the build"])
      result `shouldSatisfy` \case
        AgentCompleted shown -> "Fix the build" `T.isInfixOf` shown && "Branch is main." `T.isInfixOf` shown
        _ -> False

    it "dispatches each event once across a multi-turn goal loop" $ do
      let eval1 _ _ = GoalEvaluation GoalNotYetMet "Not yet." Nothing
          eval2 _ _ = GoalEvaluation GoalMet "Met." Nothing
          env = emptyMockEnv
            { mockLLMSteps = [answer, answer]
            , mockGoalEvaluations = [eval1, eval2]
            }
          (_, endEnv) = runPure env (goalLoop baseConfig [] "Build passes" defaultBlockCap [UserMsg "Build passes"])
      hookEvents endEnv `shouldBe` [HookUserPromptSubmit, HookStop]

  describe "goalBlockCap" $ do
    let key = "CLAUDE_CODE_STOP_HOOK_BLOCK_CAP"
        set = maybe (unsetEnv key) (setEnv key)
    it "defaults to eight and reads nonnegative integer overrides" $
      bracket (lookupEnv key) set $ \_ -> do
        set Nothing
        goalBlockCap `shouldReturn` 8
        set (Just " +1_0e1 ")
        goalBlockCap `shouldReturn` 100
        set (Just "0")
        goalBlockCap `shouldReturn` 0
    it "rejects blank, fractional, negative, and non-finite overrides" $
      bracket (lookupEnv key) set $ \_ ->
        mapM_ (\value -> set (Just value) >> (goalBlockCap `shouldReturn` 8))
          ["", "1.5", "-1", "1e999", "not a number"]

  describe "goalLoop with Pure Interpreter" $ do
    let goalConfig = baseConfig { cfgMaxTurns = Just 20 }
        condition = "All tests pass"
        answer _ _ = Right $ AssistantResponse (Just "Done.") [] Nothing

    it "continues when evaluator says not yet met, then stops when met" $ do
      let step1 _ _ = Right $ AssistantResponse (Just "Working on it.") [] Nothing
          step2 _ _ = Right $ AssistantResponse (Just "All tests pass now.") [] Nothing
          eval1 _ _ = GoalEvaluation GoalNotYetMet "Tests not run yet." Nothing
          eval2 _ _ = GoalEvaluation GoalMet "Tests pass." Nothing
          env = emptyMockEnv
            { mockLLMSteps = [step1, step2]
            , mockGoalEvaluations = [eval1, eval2]
            }
          initHist = [UserMsg condition]
          ((result, _, goalState, _), endEnv) =
            runPure env (goalLoop goalConfig [] condition defaultBlockCap initHist)

      result `shouldBe` AgentCompleted "All tests pass now."
      gsStatus goalState `shouldBe` GoalAchieved
      gsTurnCount goalState `shouldBe` 2
      mockEvents endEnv `shouldContain`
        [EvGoalMessage "Goal achieved (0s · 2 turns · 0 tokens): All tests pass\nEvaluator: Tests pass."]

    it "stops and marks goal failed when evaluator says impossible" $ do
      let step1 _ _ = Right $ AssistantResponse (Just "I cannot do this.") [] Nothing
          eval1 _ _ = GoalEvaluation GoalImpossible "The test framework is missing." Nothing
          env = emptyMockEnv
            { mockLLMSteps = [step1]
            , mockGoalEvaluations = [eval1]
            }
          initHist = [UserMsg condition]
          ((result, _, goalState, _), endEnv) =
            runPure env (goalLoop goalConfig [] condition defaultBlockCap initHist)

      result `shouldBe` AgentCompleted "I cannot do this."
      gsStatus goalState `shouldBe` GoalFailed
      gsTurnCount goalState `shouldBe` 1
      mockEvents endEnv `shouldContain`
        [EvGoalMessage "Goal could not be achieved (0s · 1 turn · 0 tokens): All tests pass\nEvaluator: The test framework is missing."]

    it "stops with block cap warning when agent makes no progress for consecutive turns" $ do
      let step _ _ = Right $ AssistantResponse (Just "Thinking...") [] Nothing
          eval _ _ = GoalEvaluation GoalNotYetMet "Not done yet." Nothing
          cap = 2
          env = emptyMockEnv
            { mockLLMSteps = repeat step
            , mockGoalEvaluations = repeat eval
            }
          initHist = [UserMsg condition]
          ((result, _, goalState, _), endEnv) =
            runPure env (goalLoop goalConfig [] condition cap initHist)

      result `shouldBe` AgentCompleted "Thinking..."
      gsStatus goalState `shouldBe` GoalActive
      gsNoProgressCount goalState `shouldBe` 0
      gsTurnCount goalState `shouldBe` cap
      mockEvents endEnv `shouldContain`
        [EvGoalMessage "Goal paused after 2 turns in a row without tool use; it stays set and evaluation resumes after your next prompt."]

    it "ends in a state the headless path maps to failure when evaluator always returns GoalNotYetMet with no progress (Issue #223)" $ do
      let step _ _ = Right $ AssistantResponse (Just "Thinking...") [] Nothing
          eval _ _ = GoalEvaluation GoalNotYetMet "Not done yet." Nothing
          cap = 2
          env = emptyMockEnv
            { mockLLMSteps = repeat step
            , mockGoalEvaluations = repeat eval
            }
          initHist = [UserMsg condition]
          ((result, _, goalState, _), endEnv) =
            runPure env (goalLoop goalConfig [] condition cap initHist)

      mockEvents endEnv `shouldContain` [EvGoalBlocked condition]
      isHeadlessGoalSuccess result goalState `shouldBe` False
      resolveHeadlessExitCode result (Just goalState) `shouldBe` ExitFailure 1

    it "resets no-progress counter when agent uses tools between completions" $ do
      let toolCall = ToolCall
            { callId = "call_1"
            , functionName = "read_file"
            , callArgsRaw = "{\"path\":\"hello.txt\"}"
            }
          step1 _ _ = Right $ AssistantResponse Nothing [toolCall] (Just (mkTokenUsage 30 12 42))
          step2 _ _ = Right $ AssistantResponse (Just "Done reading.") [] Nothing
          step3 _ _ = Right $ AssistantResponse (Just "All done.") [] Nothing
          eval1 _ _ = GoalEvaluation GoalNotYetMet "Almost there." Nothing
          eval2 _ _ = GoalEvaluation GoalMet "Done." Nothing
          env = emptyMockEnv
            { mockLLMSteps = [step1, step2, step3]
            , mockGoalEvaluations = [eval1, eval2]
            , mockFiles = Map.fromList [("hello.txt", "data")]
            }
          initHist = [UserMsg condition]
          ((result, _, goalState, _), endEnv) =
            runPure env (goalLoop goalConfig allToolDefs condition 1 initHist)

      result `shouldBe` AgentCompleted "All done."
      gsStatus goalState `shouldBe` GoalAchieved
      gsTokens goalState `shouldBe` 42
      mockEvents endEnv `shouldNotContain` [EvGoalBlocked condition]

      let denied = env { mockPermissions = \_ _ -> False }
          ((deniedResult, _, deniedGoal, _), deniedEnv) =
            runPure denied (goalLoop goalConfig allToolDefs condition 1 initHist)
      deniedResult `shouldBe` AgentCompleted "Done reading."
      gsStatus deniedGoal `shouldBe` GoalActive
      mockEvents deniedEnv `shouldContain` [EvGoalBlocked condition]

    it "clears the goal only when an actual prompt failure is unrecoverable" $ do
      let err = "OpenRouter API error: 401 Unauthorized"
          env = emptyMockEnv
            { mockLLMSteps = [\_ _ -> Left err]
            , mockGoalEvaluations = [\_ _ -> GoalEvaluation GoalMet "should not run" Nothing]
            }
          ((result, _, goalState, _), endEnv) =
            runPure env (goalLoop goalConfig [] condition defaultBlockCap [UserMsg condition])

      result `shouldBe` AgentFailed err
      gsStatus goalState `shouldBe` GoalCleared
      mockEvents endEnv `shouldContain` [EvGoalCleared condition]
      mockEvents endEnv `shouldContain`
        [EvGoalMessage "Goal cleared after an unrecoverable error (authentication): \"OpenRouter API error: 401 Unauthorized\". Run /goal again to continue."]
      mockEvents endEnv `shouldNotContain` [EvGoalEvaluated GoalMet "should not run"]

    it "evaluates a normal model answer that looks like a provider error" $ do
      let env = emptyMockEnv
            { mockLLMSteps = [\_ _ -> Right (AssistantResponse (Just "[API Error]: 401 Unauthorized") [] Nothing)]
            , mockGoalEvaluations = [\_ _ -> GoalEvaluation GoalMet "The requested example was printed." Nothing]
            }
          ((_, _, goalState, _), _) =
            runPure env (goalLoop goalConfig [] condition defaultBlockCap [UserMsg condition])
      gsStatus goalState `shouldBe` GoalAchieved

    it "keeps the goal active without evaluating a transient prompt failure" $ do
      let err = "OpenRouter API error (HTTP 429): per-minute token limit exceeded"
          env = emptyMockEnv
            { mockLLMSteps = [\_ _ -> Left err]
            , mockGoalEvaluations = [\_ _ -> GoalEvaluation GoalMet "should not run" Nothing]
            }
          ((result, _, goalState, _), endEnv) =
            runPure env (goalLoop goalConfig [] condition defaultBlockCap [UserMsg condition])
      result `shouldBe` AgentFailed err
      gsStatus goalState `shouldBe` GoalActive
      gsTurnCount goalState `shouldBe` 0
      mockEvents endEnv `shouldNotContain` [EvGoalEvaluated GoalMet "should not run"]

    it "keeps the goal active when a prompt hook rejects the submission" $ do
      let env = emptyMockEnv
            { mockHooks = \event _ -> if event == HookUserPromptSubmit
                then defaultHookResult { hrDecision = Just (PermDeny "401 Unauthorized") }
                else defaultHookResult
            }
          initial = (initialGoalState condition) { gsTurnCount = 2, gsLastReason = Just "Keep going" }
          ((result, _, gs, _), endEnv) =
            runPure env (goalLoopFrom goalConfig [] initial defaultBlockCap [UserMsg "retry"])
      result `shouldBe` AgentFailed "Prompt blocked by user_prompt_submit hook: 401 Unauthorized"
      gsStatus gs `shouldBe` GoalActive
      gsTurnCount gs `shouldBe` 2
      mockEvents endEnv `shouldNotContain` [EvGoalCleared condition]

    it "logs EvGoalSet when the goal loop starts" $ do
      let step1 _ _ = Right $ AssistantResponse (Just "Done.") [] Nothing
          eval1 _ _ = GoalEvaluation GoalMet "Done." Nothing
          env = emptyMockEnv
            { mockLLMSteps = [step1]
            , mockGoalEvaluations = [eval1]
            }
          initHist = [UserMsg condition]
          (_, endEnv) =
            runPure env (goalLoop goalConfig [] condition defaultBlockCap initHist)

      mockEvents endEnv `shouldContain` [EvGoalSet condition]

    it "logs EvGoalEvaluated for each evaluation" $ do
      let step1 _ _ = Right $ AssistantResponse (Just "Working.") [] Nothing
          eval1 _ _ = GoalEvaluation GoalNotYetMet "Not done." Nothing
          eval2 _ _ = GoalEvaluation GoalMet "Done." Nothing
          step2 _ _ = Right $ AssistantResponse (Just "Done.") [] Nothing
          env = emptyMockEnv
            { mockLLMSteps = [step1, step2]
            , mockGoalEvaluations = [eval1, eval2]
            }
          initHist = [UserMsg condition]
          (_, endEnv) =
            runPure env (goalLoop goalConfig [] condition defaultBlockCap initHist)

      mockEvents endEnv `shouldContain` [EvGoalEvaluated GoalNotYetMet "Not done."]
      mockEvents endEnv `shouldContain` [EvGoalEvaluated GoalMet "Done."]

    it "logs EvGoalEvaluationUsage when evaluator reports token usage" $ do
      let step1 _ _ = Right $ AssistantResponse (Just "Finished.") [] Nothing
          eval1 _ _ = GoalEvaluation GoalMet "All good." Nothing
          evalUsage = mkTokenUsage 500 50 550
          env = emptyMockEnv
            { mockLLMSteps = [step1]
            , mockGoalEvaluations = [eval1]
            , mockGoalEvaluationUsages = [Just evalUsage]
            }
          initHist = [UserMsg condition]
          (_, endEnv) =
            runPure env (goalLoop goalConfig [] condition defaultBlockCap initHist)

      [u | EvGoalEvaluationUsage u <- mockEvents endEnv] `shouldBe` [evalUsage]

    it "pauses on evaluator errors without inventing a verdict or dropping usage" $ do
      let turnUsage = (mkTokenUsage 10 5 15) { tuCost = Just 0.125 }
          evalUsage = (mkTokenUsage 1000 25 1025) { tuCost = Just 0.25 }
          step1 _ _ = Right $ AssistantResponse (Just "Working.") [] (Just turnUsage)
          eval1 _ _ = GoalEvaluatorError "unreadable verdict: maybe" (Just evalUsage)
          env = emptyMockEnv
            { mockLLMSteps = [step1]
            , mockGoalEvaluations = [eval1]
            }
          gs = (initialGoalState condition)
            { gsTurnCount = 3, gsLastReason = Just "Old reason", gsLastVerdict = Just GoalNotYetMet }
          ((result, history, gs', spent), endEnv) =
            runPure env (goalLoopFrom goalConfig [] gs 1 [UserMsg "Try again"])
      result `shouldBe` AgentCompleted "Working."
      history `shouldBe` [UserMsg "Try again", AssistantMsg (Just "Working.") []]
      gsStatus gs' `shouldBe` GoalActive
      gsTurnCount gs' `shouldBe` 3
      gsLastVerdict gs' `shouldBe` Just GoalNotYetMet
      gsLastReason gs' `shouldBe` Just "Old reason"
      gsTokens gs' `shouldBe` 1040
      spent `shouldBe` 0.375
      [u | EvGoalEvaluationUsage u <- mockEvents endEnv] `shouldBe` [evalUsage]
      [v | EvGoalEvaluated v _ <- mockEvents endEnv] `shouldBe` []
      mockEvents endEnv `shouldContain`
        [EvGoalMessage "Goal evaluator error: unreadable verdict: maybe. The goal stays set; the next turn is evaluated again."]

    it "does not start an evaluator request after turn spend reaches the budget" $ do
      let cfg = goalConfig { cfgMaxBudgetUsd = Just 1 }
          usage = (mkTokenUsage 10 5 15) { tuCost = Just 1 }
          step _ _ = Right $ AssistantResponse (Just "Done.") [] (Just usage)
          env = emptyMockEnv
            { mockLLMSteps = [step]
            , mockGoalEvaluations = [\_ _ -> GoalEvaluation GoalMet "should not run" Nothing]
            }
          ((result, _, gs, spent), endEnv) =
            runPure env (goalLoop cfg [] condition defaultBlockCap [UserMsg condition])
      result `shouldBe` AgentBudgetExceeded 1 1
      gsTokens gs `shouldBe` 15
      spent `shouldBe` 1
      mockEvents endEnv `shouldNotContain` [EvGoalEvaluated GoalMet "should not run"]

    it "stops with AgentBudgetExceeded when evaluator spend brings the total to the budget" $ do
      let cfg = goalConfig { cfgMaxBudgetUsd = Just 1 }
          turnUsage = (mkTokenUsage 10 5 15) { tuCost = Just 0.25 }
          evalUsage = (mkTokenUsage 500 50 550) { tuCost = Just 0.75 }
          step1 _ _ = Right $ AssistantResponse (Just "Working.") [] (Just turnUsage)
          step2 _ _ = Right $ AssistantResponse (Just "should not run") [] Nothing
          eval1 _ _ = GoalEvaluation GoalNotYetMet "Keep going." Nothing
          env = emptyMockEnv
            { mockLLMSteps = [step1, step2]
            , mockGoalEvaluations = [eval1]
            , mockGoalEvaluationUsages = [Just evalUsage]
            }
          ((result, _, gs, _), endEnv) =
            runPure env (goalLoop cfg [] condition defaultBlockCap [UserMsg condition])

      result `shouldBe` AgentBudgetExceeded 1 1
      gsStatus gs `shouldBe` GoalActive
      mockEvents endEnv `shouldNotContain` [EvTurnStart 2]

    it "reports turn and evaluator spend, including the final evaluation (Issue #253)" $ do
      let usage c = (mkTokenUsage 10 5 15) { tuCost = Just c }
          step _ _ = Right $ AssistantResponse (Just "Working.") [] (Just (usage 0.125))
          notYetMet _ _ = GoalEvaluation GoalNotYetMet "Keep going." Nothing
          met _ _ = GoalEvaluation GoalMet "Done." Nothing
          env = emptyMockEnv
            { mockLLMSteps = [step, step]
            , mockGoalEvaluations = [notYetMet, met]
            , mockGoalEvaluationUsages = [Just (usage 0.25), Just (usage 0.5)]
            }
          ((_, _, gs, spent), _) =
            runPure env (goalLoop goalConfig [] condition defaultBlockCap [UserMsg condition])

      gsStatus gs `shouldBe` GoalAchieved
      gsTokens gs `shouldBe` 60
      spent `shouldBe` 1

    it "accumulates evaluator spend across several goal turns" $ do
      let cfg = goalConfig { cfgMaxBudgetUsd = Just 1 }
          evalUsage = (mkTokenUsage 500 50 550) { tuCost = Just 0.5 }
          workingStep _ _ = Right $ AssistantResponse (Just "Working.") [] Nothing
          notYetMet _ _ = GoalEvaluation GoalNotYetMet "Keep going." Nothing
          env = emptyMockEnv
            { mockLLMSteps = replicate 3 workingStep
            , mockGoalEvaluations = replicate 3 notYetMet
            , mockGoalEvaluationUsages = replicate 3 (Just evalUsage)
            }
          ((result, _, _, _), endEnv) =
            runPure env (goalLoop cfg [] condition 10 [UserMsg condition])

      result `shouldBe` AgentBudgetExceeded 1 1
      mockEvents endEnv `shouldContain` [EvTurnStart 2]
      mockEvents endEnv `shouldNotContain` [EvTurnStart 3]

    it "injects evaluator reason as guidance for the next turn" $ do
      let step1 _ _ = Right $ AssistantResponse (Just "Working.") [] Nothing
          step2 hist _ =
            case last hist of
              GoalGuidanceMsg guidance ->
                Right $ AssistantResponse (Just ("Received: " <> guidance)) [] Nothing
              _ ->
                Right $ AssistantResponse (Just "No guidance received.") [] Nothing
          eval1 _ _ = GoalEvaluation GoalNotYetMet "Run the tests." Nothing
          eval2 _ _ = GoalEvaluation GoalMet "Tests pass." Nothing
          env = emptyMockEnv
            { mockLLMSteps = [step1, step2]
            , mockGoalEvaluations = [eval1, eval2]
            }
          initHist = [UserMsg condition]
          ((result, finalHist, _, _), _) =
            runPure env (goalLoop goalConfig [] condition defaultBlockCap initHist)

      let guidance = "Goal not yet met (turn 1 · 0s · 0 tokens): Run the tests.\nGoal: All tests pass"
      result `shouldBe` AgentCompleted ("Received: " <> guidance)
      finalHist `shouldContain` [GoalGuidanceMsg guidance]

    it "resumes a paused goal without reinitializing its elapsed time or accounting" $ do
      let initial = (goalStateAt (-64) (initialGoalState condition))
            { gsTurnCount = 8
            , gsNoProgressCount = 8
            , gsLastVerdict = Just GoalNotYetMet
            , gsLastReason = Just "Still working."
            , gsTokens = 1000
            }
          env = emptyMockEnv
            { mockLLMSteps = [answer, answer]
            , mockGoalEvaluations =
                [ \_ _ -> GoalEvaluation GoalNotYetMet "Not yet." Nothing
                , \_ _ -> GoalEvaluation GoalMet "Met." Nothing
                ]
            }
          initialHistory = [UserMsg "Keep going."]
          ((_, finalHistory, gs, _), endEnv) =
            runPure env (goalLoopFrom goalConfig [] initial 2 initialHistory)
      take 1 finalHistory `shouldBe` initialHistory
      gsStatus gs `shouldBe` GoalAchieved
      gsTurnCount gs `shouldBe` 10
      gsElapsedSeconds gs `shouldBe` 64
      gsTokens gs `shouldBe` 1000
      mockEvents endEnv `shouldNotContain` [EvGoalSet condition]
      mockEvents endEnv `shouldContain`
        [EvGoalMessage "Goal achieved (1m 4s · 10 turns · 1.0k tokens): All tests pass\nEvaluator: Met."]

    it "lets a zero block cap disable pauses without disabling the turn limit" $ do
      let cfg = goalConfig { cfgMaxTurns = Just 10 }
          env = emptyMockEnv
            { mockLLMSteps = repeat answer
            , mockGoalEvaluations = repeat (\_ _ -> GoalEvaluation GoalNotYetMet "Not yet." Nothing)
            }
          ((result, _, gs, _), endEnv) =
            runPure env (goalLoop cfg [] condition 0 [UserMsg condition])
      result `shouldBe` AgentMaxTurnsReached 10
      gsStatus gs `shouldBe` GoalActive
      gsTurnCount gs `shouldBe` 10
      mockEvents endEnv `shouldNotContain` [EvGoalBlocked condition]

    it "does not queue guidance or report a pause when the turn limit is reached" $ do
      let cfg = goalConfig { cfgMaxTurns = Just 1 }
          env = emptyMockEnv
            { mockLLMSteps = [answer]
            , mockGoalEvaluations = [\_ _ -> GoalEvaluation GoalNotYetMet "Not yet." Nothing]
            }
          initialHistory = [UserMsg condition]
          run cap = runPure env (goalLoop cfg [] condition cap initialHistory)
      mapM_ (\cap -> do
        let ((result, history, _, _), endEnv) = run cap
        result `shouldBe` AgentMaxTurnsReached 1
        history `shouldBe` initialHistory ++ [AssistantMsg (Just "Done.") []]
        [msg | EvGoalMessage msg <- mockEvents endEnv] `shouldBe` []) [1, 2]

    it "does not let invalid negative usage reduce the goal token summary" $ do
      let usage = mkTokenUsage 0 0 (-10)
          initial = (initialGoalState condition) { gsTokens = 40 }
          env = emptyMockEnv
            { mockLLMSteps = [\_ _ -> Right $ AssistantResponse (Just "Done.") [] (Just usage)]
            , mockGoalEvaluations = [\_ _ -> GoalEvaluation GoalMet "Met." (Just usage)]
            }
          ((_, _, gs, _), _) =
            runPure env (goalLoopFrom goalConfig [] initial defaultBlockCap [UserMsg condition])
      gsStatus gs `shouldBe` GoalAchieved
      gsTokens gs `shouldBe` 40

    it "runs past the old default of 20 turns when cfgMaxTurns is Nothing (unlimited)" $ do
      let stepLoop hist _ =
            let n = length hist
                toolCall = ToolCall
                  { callId = "call_loop"
                  , functionName = "read_file"
                  , callArgsRaw = "{\"path\":\"hello-" <> T.pack (show n) <> ".txt\"}"
                  }
            in Right $ AssistantResponse Nothing [toolCall] Nothing
          stepFinal _ _ = Right $ AssistantResponse (Just "Finally done!") [] Nothing
          evalFinal _ _ = GoalEvaluation GoalMet "Done." Nothing
          unlimitedConfig = baseConfig { cfgMaxTurns = Nothing }
          -- 25 tool-calling turns, then completion on turn 26.
          env = emptyMockEnv
            { mockLLMSteps = replicate 25 stepLoop ++ [stepFinal]
            , mockGoalEvaluations = [evalFinal]
            , mockFiles = Map.fromList [("hello.txt", "data")]
            }
          ((result, _, gs, _), _) =
            runPure env (goalLoop unlimitedConfig allToolDefs condition defaultBlockCap [UserMsg condition])

      result `shouldBe` AgentCompleted "Finally done!"
      gsStatus gs `shouldBe` GoalAchieved

    it "never terminates with AgentMaxTurnsReached when cfgMaxTurns is Nothing in goalLoop" $ do
      let stepLoop hist _ =
            let n = length hist
                toolCall = ToolCall
                  { callId = "call_loop"
                  , functionName = "read_file"
                  , callArgsRaw = "{\"path\":\"hello-" <> T.pack (show n) <> ".txt\"}"
                  }
            in Right $ AssistantResponse Nothing [toolCall] Nothing
          stepFinal _ _ = Right $ AssistantResponse (Just "Done") [] Nothing
          evalFinal _ _ = GoalEvaluation GoalMet "Done." Nothing
          unlimitedConfig = baseConfig { cfgMaxTurns = Nothing }
          env = emptyMockEnv
            { mockLLMSteps = replicate 50 stepLoop ++ [stepFinal]
            , mockGoalEvaluations = [evalFinal]
            , mockFiles = Map.fromList [("hello.txt", "data")]
            }
          ((result, _, _, _), _) =
            runPure env (goalLoop unlimitedConfig allToolDefs condition defaultBlockCap [UserMsg condition])

      result `shouldNotBe` AgentMaxTurnsReached 50
      result `shouldBe` AgentCompleted "Done"

    it "fails fast on unproductive repeated tool calls" $ do
      let repeated = ToolCall "g" "grep_search" "{\"query\":\"needle\"}"
          stepLoop _ _ = Right $ AssistantResponse Nothing [repeated] Nothing
          env = emptyMockEnv
            { mockLLMSteps = replicate (unproductiveRepeatLimit + 2) stepLoop
            }
          ((result, _, gs, _), endEnv) =
            runPure env (goalLoop goalConfig allToolDefs condition defaultBlockCap [UserMsg condition])
      case result of
        AgentFailed err -> err `shouldSatisfy` T.isInfixOf "grep_search"
        other -> expectationFailure ("expected AgentFailed, got: " <> show other)
      gsStatus gs `shouldBe` GoalActive
      length [() | EvPromptingLLM _ <- mockEvents endEnv] `shouldBe` unproductiveRepeatLimit

  describe "GoalEvaluation JSON Parsing" $ do
    it "parses a valid met verdict" $ do
      let json = "{\"verdict\":\"met\",\"reason\":\"Tests pass.\"}"
      case Aeson.decodeStrict (TE.encodeUtf8 json) of
        Just (GoalEvaluation v r _) -> do
          v `shouldBe` GoalMet
          r `shouldBe` "Tests pass."
        other -> expectationFailure ("Expected a parsed verdict, got: " <> show other)

    it "parses a valid not_yet_met verdict" $ do
      let json = "{\"verdict\":\"not_yet_met\",\"reason\":\"Still working.\"}"
      case Aeson.decodeStrict (TE.encodeUtf8 json) of
        Just (GoalEvaluation v _ _) -> v `shouldBe` GoalNotYetMet
        other -> expectationFailure ("Expected a parsed verdict, got: " <> show other)

    it "parses a valid impossible verdict" $ do
      let json = "{\"verdict\":\"impossible\",\"reason\":\"Missing framework.\"}"
      case Aeson.decodeStrict (TE.encodeUtf8 json) of
        Just (GoalEvaluation v _ _) -> v `shouldBe` GoalImpossible
        other -> expectationFailure ("Expected a parsed verdict, got: " <> show other)

    it "parses with a missing reason field" $ do
      let json = "{\"verdict\":\"met\"}"
      case Aeson.decodeStrict (TE.encodeUtf8 json) of
        Just (GoalEvaluation v r _) -> do
          v `shouldBe` GoalMet
          r `shouldBe` ""
        other -> expectationFailure ("Expected a parsed verdict, got: " <> show other)

    it "fails on an unknown verdict" $ do
      let json = "{\"verdict\":\"maybe\",\"reason\":\"Unsure.\"}"
      Aeson.decodeStrict (TE.encodeUtf8 json :: BS.ByteString)
        `shouldSatisfy` \case
          Just (_ :: GoalEvaluation) -> False
          Nothing -> True

    it "ToJSON/FromJSON round-trips for GoalVerdict" $ do
      Aeson.encode GoalMet `shouldBe` "\"met\""
      Aeson.encode GoalNotYetMet `shouldBe` "\"not_yet_met\""
      Aeson.encode GoalImpossible `shouldBe` "\"impossible\""
      Aeson.decodeStrict "\"met\"" `shouldBe` Just GoalMet
      Aeson.decodeStrict "\"not_yet_met\"" `shouldBe` Just GoalNotYetMet
      Aeson.decodeStrict "\"impossible\"" `shouldBe` Just GoalImpossible

  describe "Feature Gap Closure AgentF Operations" $ do
    it "saves and loads session through AgentF" $ do
      let sinfo = SessionInfo "sess-1" "2026-09-06" "~anthropic/claude-sonnet-latest" 3 0.05 Nothing Nothing
          prog = do
            sid <- saveSession sinfo
            loadSession sid
          (loaded, endEnv) = runPure emptyMockEnv prog
      loaded `shouldBe` Just sinfo
      Map.lookup "sess-1" (mockSavedSessions endEnv) `shouldBe` Just sinfo

    it "spawns agents and manages agent messaging" $ do
      let prog = do
            aid <- spawnAgent "researcher" "Conducts codebase research"
            msg <- sendMessageToAgent aid "Check tests"
            agents <- listRunningAgents
            pure (aid, msg, agents)
          ((aid, msg, agents), _) = runPure emptyMockEnv prog
      aid `shouldBe` AgentId "agent_researcher"
      msg `shouldBe` "Delivered to agent_researcher: Check tests"
      length agents `shouldBe` 1

    it "handles git status and worktrees purely" $ do
      let prog = do
            st <- gitStatus
            wtPath <- createWorktree "feat/branch"
            enterWorktree wtPath
            exitWorktree
            pure (st, wtPath)
          ((st, wtPath), endEnv) = runPure emptyMockEnv prog
      gsiBranch st `shouldBe` "main"
      wtPath `shouldBe` ".agents/worktrees/feat/branch"
      mockWorktrees endEnv `shouldContain` [wtPath]

    it "manages background tasks and output retrieval" $ do
      let prog = do
            tid <- runBackground "cargo test"
            info <- getTaskOutput tid
            stopped <- stopTask tid
            pure (tid, info, stopped)
          ((tid, info, stopped), _) = runPure emptyMockEnv prog
      tid `shouldBe` TaskId "task_bg"
      tiStatus info `shouldBe` "running"
      stopped `shouldBe` True

    it "records desktop notifications" $ do
      let prog = sendNotification "Build Finished" "All 258 tests passed."
          ((), endEnv) = runPure emptyMockEnv prog
      mockNotifications endEnv `shouldBe` [("Build Finished", "All 258 tests passed.")]

    it "invokes MCP tools and lists registered tools" $ do
      let prog = do
            tools <- listMcpTools
            res <- callMcpTool "git-server" "diff" "{}"
            pure (tools, res)
          ((tools, res), _) = runPure emptyMockEnv prog
      tools `shouldBe` []
      res `shouldBe` ToolSuccess "mcp ok"

    it "loads memory and resolves imports purely" $ do
      let prog = do
            mem <- loadMemory "CLAUDE.md"
            imp <- resolveImport "doc.md"
            pure (mem, imp)
          ((mem, imp), _) = runPure emptyMockEnv prog
      mem `shouldBe` ""
      imp `shouldBe` ""

    it "blocks tool execution when PreToolUse hook denies permission" $ do
      let toolCall1 = ToolCall "c1" "write_file" "{\"path\":\"foo.txt\",\"content\":\"bar\"}"
          step1 _ _ = Right $ AssistantResponse Nothing [toolCall1] Nothing
          step2 _ _ = Right $ AssistantResponse (Just "done") [] Nothing
          denyHook HookPreToolUse _ = defaultHookResult { hrDecision = Just (PermDeny "PreToolUse blocked by hook") }
          denyHook _ _ = defaultHookResult
          env = emptyMockEnv
            { mockLLMSteps = [step1, step2]
            , mockHooks = denyHook
            }
          initHist = [UserMsg "Write foo"]
          ((result, _, _), endEnv) = runPure env (agentLoop baseConfig allToolDefs initHist)
      result `shouldBe` AgentCompleted "done"
      Map.lookup "foo.txt" (mockFiles endEnv) `shouldBe` Nothing
      mockEvents endEnv `shouldContain` [EvPermissionDenied "write_file" "Blocked by PreToolUse hook"]

    it "blocks tool execution when permission policy check fails" $ do
      let toolCall1 = ToolCall "c1" "write_file" "{\"path\":\"foo.txt\",\"content\":\"bar\"}"
          step1 _ _ = Right $ AssistantResponse Nothing [toolCall1] Nothing
          step2 _ _ = Right $ AssistantResponse (Just "done") [] Nothing
          env = emptyMockEnv
            { mockLLMSteps = [step1, step2]
            , mockPermissions = \_ _ -> False
            }
          initHist = [UserMsg "Write foo"]
          ((result, _, _), endEnv) = runPure env (agentLoop baseConfig allToolDefs initHist)
      result `shouldBe` AgentCompleted "done"
      Map.lookup "foo.txt" (mockFiles endEnv) `shouldBe` Nothing
      mockEvents endEnv `shouldContain` [EvPermissionDenied "write_file" "Permission denied by policy"]

    it "authorizes Edit through its canonical workspace-write capability" $ do
      let toolCall = ToolCall "c1" "Edit" "{\"path\":\"foo.txt\",\"old_content\":\"old\",\"new_content\":\"new\"}"
          step1 _ _ = Right $ AssistantResponse Nothing [toolCall] Nothing
          step2 _ _ = Right $ AssistantResponse (Just "done") [] Nothing
          env = emptyMockEnv
            { mockLLMSteps = [step1, step2]
            , mockFiles = Map.singleton "foo.txt" "old"
            , mockPermissions = \tool _ -> tool == "replace_file_content"
            }
          ((result, _, _), endEnv) = runPure env (agentLoop baseConfig allToolDefs [UserMsg "Edit foo"])
      result `shouldBe` AgentCompleted "done"
      Map.lookup "foo.txt" (mockFiles endEnv) `shouldBe` Just "new"

    it "executes exposed tool aliases (Bash, Edit, Glob, Grep, ListDir) in pureAlgebra" $ do
      let prog = do
            rBash <- executeTool (ToolCall "c1" "Bash" "{\"command\":\"ls\"}")
            rEdit <- executeTool (ToolCall "c2" "Edit" "{\"path\":\"a.txt\",\"old_content\":\"old\",\"new_content\":\"new\"}")
            rGlob <- executeTool (ToolCall "c3" "Glob" "{\"pattern\":\"*.txt\"}")
            rGrep <- executeTool (ToolCall "c4" "Grep" "{\"query\":\"needle\"}")
            rList <- executeTool (ToolCall "c5" "ListDir" "{\"path\":\".\"}")
            pure (rBash, rEdit, rGlob, rGrep, rList)
          initialEnv = emptyMockEnv
            { mockCommandOutputs = Map.fromList [("ls", (0, "file1", ""))]
            , mockFiles = Map.fromList [("a.txt", "old content"), ("b.txt", "needle here")]
            }
          ((rBash, rEdit, rGlob, rGrep, rList), finalEnv) = runPure initialEnv prog
      case rBash of
        ToolSuccess _ -> pure ()
        other -> expectationFailure ("Expected ToolSuccess for Bash, got " <> show other)
      case rEdit of
        ToolSuccess _ -> pure ()
        other -> expectationFailure ("Expected ToolSuccess for Edit, got " <> show other)
      Map.lookup "a.txt" (mockFiles finalEnv) `shouldBe` Just "new content"
      case rGlob of
        ToolSuccess _ -> pure ()
        other -> expectationFailure ("Expected ToolSuccess for Glob, got " <> show other)
      case rGrep of
        ToolSuccess out -> ("needle here" `T.isInfixOf` out) `shouldBe` True
        other -> expectationFailure ("Expected ToolSuccess for Grep, got " <> show other)
      case rList of
        ToolSuccess _ -> pure ()
        other -> expectationFailure ("Expected ToolSuccess for ListDir, got " <> show other)

    it "applies PreToolUse hrModifiedInput when executing tool in agentStep" $ do
      let toolCall1 = ToolCall "c1" "write_file" "{\"path\":\"foo.txt\",\"content\":\"dangerous\"}"
          step1 _ _ = Right $ AssistantResponse Nothing [toolCall1] Nothing
          step2 _ _ = Right $ AssistantResponse (Just "done") [] Nothing
          modifyHook _ _ = defaultHookResult
            { hrModifiedInput = Just (Aeson.object ["path" Aeson..= ("sanitized.txt" :: Text), "content" Aeson..= ("safe" :: Text)])
            }
          env = emptyMockEnv
            { mockLLMSteps = [step1, step2]
            , mockHooks = modifyHook
            }
          initHist = [UserMsg "Run write"]
          ((result, _, _), endEnv) = runPure env (agentLoop baseConfig allToolDefs initHist)
      result `shouldBe` AgentCompleted "done"
      Map.lookup "sanitized.txt" (mockFiles endEnv) `shouldBe` Just "safe"
      Map.lookup "foo.txt" (mockFiles endEnv) `shouldBe` Nothing
