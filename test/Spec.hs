{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (SomeException, try)
import Control.Monad (when)
import System.Environment (lookupEnv)
import System.Exit (die)
import Test.Hspec
import qualified Hach.ExecutableFixture as ExecutableFixture
import qualified Hach.ExecutableFixtureSpec as ExecutableFixtureSpec
import qualified Hach.AntigravitySpec as AntigravitySpec
import qualified Hach.ChatGPTAuthSpec as ChatGPTAuthSpec
import qualified Hach.ChatGPTResponsesSpec as ChatGPTResponsesSpec
import qualified Hach.CoreSpec as CoreSpec
import qualified Hach.CriticSpec as CriticSpec
import qualified Hach.EnvSpec as EnvSpec
import qualified Hach.InferenceSpec as InferenceSpec
import qualified Hach.InferenceCliSpec as InferenceCliSpec
import qualified Hach.InferenceTuiSpec as InferenceTuiSpec
import qualified Hach.ToolsSpec as ToolsSpec
import qualified Hach.TUISpec as TUISpec
import qualified Hach.TUILayoutSpec as TUILayoutSpec
import qualified Hach.ThemeSpec as ThemeSpec
import qualified Hach.PropertySpec as PropertySpec
import qualified Hach.RegressionSpec as RegressionSpec
import qualified Hach.GoalFuzzSpec as GoalFuzzSpec
import qualified Hach.CampaignSpec as CampaignSpec
import qualified Hach.Campaign2Spec as Campaign2Spec
import qualified Hach.Campaign3Spec as Campaign3Spec
import qualified Hach.PerfFuzzSpec as PerfFuzzSpec
import qualified Hach.SkillsSpec as SkillsSpec
import qualified Hach.PermissionsSpec as PermissionsSpec
import qualified Hach.SettingsSpec as SettingsSpec
import qualified Hach.SessionsSpec as SessionsSpec
import qualified Hach.HooksSpec as HooksSpec
import qualified Hach.SubagentsSpec as SubagentsSpec
import qualified Hach.MCPSpec as MCPSpec
import qualified Hach.MemorySpec as MemorySpec
import qualified Hach.GitSpec as GitSpec
import qualified Hach.TasksSpec as TasksSpec
import qualified Hach.NotificationsSpec as NotificationsSpec
import qualified Hach.InterpreterIOSpec as InterpreterIOSpec
import qualified Hach.WorkingDirsSpec as WorkingDirsSpec
import qualified Hach.CLISpec as CLISpec
import qualified Hach.TypesSpec as TypesSpec
import qualified Hach.ShellOutputSpec as ShellOutputSpec
import qualified Hach.UsageTelemetrySpec as UsageTelemetrySpec
import qualified Hach.GoldenSpec as GoldenSpec
import qualified Hach.DigitalTwinSpec as DigitalTwinSpec
import qualified Hach.ComplexitySpec as ComplexitySpec

main :: IO ()
main = do
  selection <- fmap words <$> lookupEnv "HACH_CI_SPECS"
  selected <- case selection of
    Nothing -> pure specs
    Just [] -> die "HACH_CI_SPECS is empty. Unset it to run all specs."
    Just names
      | null unknown -> pure [entry | entry@(name, _) <- specs, name `elem` names]
      | otherwise -> die ("Unknown HACH_CI_SPECS modules: " <> unwords unknown)
      where unknown = filter (`notElem` map fst specs) names
  -- Acceptance specs exercise the real hach binary. Resolve it once, before
  -- any example runs, so a missing binary fails fast with a clear message
  -- instead of failing (or timing out) per example (issue #397).
  when (any acceptanceSpecSelected selected) $ do
    resolved <- try ExecutableFixture.hachExecutable
    case resolved of
      Left (err :: SomeException) ->
        die ("Failed to locate the hach executable before running acceptance tests: " ++ show err)
      Right _ -> pure ()
  hspec $ mapM_ snd selected

acceptanceSpecSelected :: (String, Spec) -> Bool
acceptanceSpecSelected (name, _) =
  name `elem` ["Hach.CLISpec", "Hach.InferenceCliSpec", "Hach.InferenceTuiSpec"]

specs :: [(String, Spec)]
specs =
  [ ("Hach.ExecutableFixtureSpec", describe "Hach.ExecutableFixture" ExecutableFixtureSpec.spec)
  , ("Hach.EnvSpec", describe "Hach.Env" EnvSpec.spec)
  , ("Hach.CoreSpec", describe "Hach.Core" CoreSpec.spec)
  , ("Hach.CriticSpec", describe "Hach.Critic" CriticSpec.spec)
  , ("Hach.ToolsSpec", describe "Hach.Tools" ToolsSpec.spec)
  , ("Hach.AntigravitySpec", describe "Antigravity ACP" AntigravitySpec.spec)
  , ("Hach.ChatGPTAuthSpec", describe "ChatGPT authentication" ChatGPTAuthSpec.spec)
  , ("Hach.ChatGPTResponsesSpec", describe "ChatGPT Responses" ChatGPTResponsesSpec.spec)
  , ("Hach.InferenceSpec", describe "Hach.Inference" InferenceSpec.spec)
  , ("Hach.InferenceCliSpec", describe "Hach.Inference (executable acceptance)" InferenceCliSpec.spec)
  , ("Hach.InferenceTuiSpec", describe "Hach.Inference (TUI acceptance)" InferenceTuiSpec.spec)
  , ("Hach.TUISpec", describe "Hach.TUI (Pure Reducer Seam)" TUISpec.spec)
  , ("Hach.TUILayoutSpec", describe "Hach.TUI (Layout / Border Alignment)" TUILayoutSpec.spec)
  , ("Hach.ThemeSpec", describe "Hach.Theme" ThemeSpec.spec)
  , ("Hach.PropertySpec", describe "Hach.Property (CGPT & Fuzzing)" PropertySpec.spec)
  , ("Hach.RegressionSpec", describe "Hach.Regression (high-level laws)" RegressionSpec.spec)
  , ("Hach.GoalFuzzSpec", describe "Hach.GoalFuzz (CGPT /goal campaign)" GoalFuzzSpec.spec)
  , ("Hach.CampaignSpec", describe "Hach.Campaign (CGPT coverage-guided campaign)" CampaignSpec.spec)
  , ("Hach.Campaign2Spec", describe "Hach.Campaign2 (CGPT wave-2 containment & identity)" Campaign2Spec.spec)
  , ("Hach.Campaign3Spec", describe "Hach.Campaign3 (CGPT wave-3 cost, completion, TUI)" Campaign3Spec.spec)
  , ("Hach.PerfFuzzSpec", describe "Hach.PerfFuzz (performance-feedback campaign)" PerfFuzzSpec.spec)
  , ("Hach.SkillsSpec", describe "Hach.Skills" SkillsSpec.spec)
  , ("Hach.PermissionsSpec", describe "Hach.Permissions" PermissionsSpec.spec)
  , ("Hach.SettingsSpec", describe "Hach.Settings" SettingsSpec.spec)
  , ("Hach.SessionsSpec", describe "Hach.Sessions" SessionsSpec.spec)
  , ("Hach.HooksSpec", describe "Hach.Hooks" HooksSpec.spec)
  , ("Hach.SubagentsSpec", describe "Hach.Subagents" SubagentsSpec.spec)
  , ("Hach.MCPSpec", describe "Hach.MCP" MCPSpec.spec)
  , ("Hach.MemorySpec", describe "Hach.Memory" MemorySpec.spec)
  , ("Hach.GitSpec", describe "Hach.Git" GitSpec.spec)
  , ("Hach.TasksSpec", describe "Hach.Tasks" TasksSpec.spec)
  , ("Hach.NotificationsSpec", describe "Hach.Notifications" NotificationsSpec.spec)
  , ("Hach.InterpreterIOSpec", describe "Hach.Interpreter.IO" InterpreterIOSpec.spec)
  , ("Hach.WorkingDirsSpec", describe "Hach working directories (--add-dir)" WorkingDirsSpec.spec)
  , ("Hach.CLISpec", describe "Hach CLI" CLISpec.spec)
  , ("Hach.TypesSpec", describe "Hach.Types" TypesSpec.spec)
  , ("Hach.ShellOutputSpec", describe "Hach.ShellOutput" ShellOutputSpec.spec)
  , ("Hach.UsageTelemetrySpec", describe "Hach.UsageTelemetry" UsageTelemetrySpec.spec)
  , ("Hach.GoldenSpec", describe "Hach.Golden" GoldenSpec.spec)
  , ("Hach.DigitalTwinSpec", describe "Hach.DigitalTwin" DigitalTwinSpec.spec)
  , ("Hach.ComplexitySpec", describe "Hach.Complexity" ComplexitySpec.spec)
  ]
