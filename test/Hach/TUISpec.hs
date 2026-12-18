{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Hach.TUISpec (spec) where

import Hach.Core (AgentAlgebra(..), agentLoop)
import Hach.Interpreter.Pure (MockEnv(..), emptyMockEnv, runPure)
import Hach.Memory (ProjectInitializationResult(..))
import Hach.Inference
  ( ChatRequest(..)
  , InferenceInterface(..)
  , encodeChatRequest
  , mkInferenceConnection
  , openRouterConnection
  , openRouterModelsEndpoint
  , parseOpenRouterModels
  , providerCapabilities
  , saveOpenRouterModelsCache
  , loadOpenRouterModelsCache
  )
import qualified Hach.InferenceFixture as Fixture
import Hach.Interpreter.IO (IOEnv(..), defaultIOEnvPermissions, ioAlgebra, newIOEnv, newIOEnvWithPermissions)
import Hach.Sessions (buildSessionHistory)
import Hach.Skills (SkillSource(..), mkSkill)
import Hach.TUI.App
  ( buildTuiSystemPrompt
  , brickToUserKey
  , cancelledToolCallPlaceholder
  , emitRunEnd
  , dialogueToMessages
  , goalAgentConfig
  , initialTuiLaunch
  , messagesToTranscriptItems
  , reloadSkills
  , runAgentWorkerWithCriticHistory
  , runGoalWorker
  , runGoalWorkerWithHistory
  , transcriptToMessages
  , tuiAlgebra
  , vtyToUserKey
  )
import Test.QuickCheck
import Hach.Tools (TaskCreateArgs(..), allToolDefs, executeTaskCreate, executeTaskList)
import Hach.TUI.Models (SessionPicker(..), ModelTarget(..))
import Hach.TUI.State
import Hach.TUI.Types
import Hach.TUI.UI (Name(..), drawUI, formatCompactLimit, formatToolTarget, formatTokens, renderMaxTurns, tuiAttrMap)
import Hach.Types
  ( ToolProfile(..)
  , AgentConfig(..)
  , AgentEvent(..)
  , AssistantResponse(..)
  , EffortLevel(..)
  , GoalEvaluation(..)
  , GoalState(..)
  , GoalStatus(..)
  , GoalVerdict(..)
  , HookEvent(..)
  , HookResult(..)
  , Message(..)
  , PermissionMode(..)
  , SessionTokenUsage(..)
  , TokenUsage(..)
  , ToolCall(..)
  , ToolOutcome(..)
  , ToolResult(..)
  , contextSaturationPercent
  , defaultHookResult
  , goalKickoff
  , initialGoalState
  , initialSessionTokenUsage
  , mkTokenUsage
  , modelContextLimit
  , toolResultToText
  )
import Brick.BChan (newBChan, readBChan)
import qualified Brick.Main as M
import Brick.Types (BrickEvent(..), Location(..))
import Control.Monad (forM_, unless)
import Data.Char (isSpace)
import Control.Exception (evaluate, finally)
import Data.IORef
import GHC.Conc (getAllocationCounter, setAllocationCounter)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as BSL8
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Vector as V
import qualified Graphics.Vty as Vty
import qualified Graphics.Vty.PictureToSpans as PTS
import qualified Graphics.Vty.Span as Span
import System.Directory (createDirectoryIfMissing, removeDirectoryRecursive)
import System.FilePath ((</>))
import qualified Data.Text.IO as TIO
import System.Timeout (timeout)
import Test.Hspec

inputText :: TuiState -> T.Text
inputText = promptText . tsInputBuffer

renderTestRows :: TuiState -> (Int, Int) -> [T.Text]
renderTestRows st region =
  let pic = M.renderWidget (Just tuiAttrMap) (drawUI st) region
  in map flattenRow (V.toList (PTS.displayOpsForPic pic region))
  where
    flattenRow = V.foldl' step ""
    step acc op = case op of
      Span.TextSpan _ _ _ t -> acc <> TL.toStrict t
      Span.Skip n           -> acc <> T.replicate n " "
      Span.RowEnd n         -> acc <> T.replicate n " "

pressKeys :: TuiState -> [UserKey] -> TuiState
pressKeys = foldl (\st key -> fst (updateTui (EvUserKey key) st))

instance Arbitrary ToolLifecycle where
  arbitrary = oneof
    [ pure Pending
    , pure Running
    , Finished <$> oneof [ToolSuccess <$> genText, ToolError <$> genText]
    , Denied <$> genText
    , pure Cancelled
    ]
    where
      genText = T.pack <$> listOf1 (elements ['a'..'z'])

instance Arbitrary ToolCard where
  arbitrary = ToolCard
    <$> (T.pack <$> listOf1 (elements ['a'..'z']))
    <*> (T.pack <$> listOf1 (elements ['a'..'z']))
    <*> (T.pack <$> listOf (elements ['a'..'z']))
    <*> arbitrary
    <*> arbitrary

instance Arbitrary TranscriptItem where
  arbitrary = oneof
    [ TiUser <$> (T.pack <$> listOf (elements ['a'..'z']))
    , TiAssistant <$> (T.pack <$> listOf (elements ['a'..'z']))
    , TiSystem <$> (T.pack <$> listOf (elements ['a'..'z']))
    , TiNotice <$> (T.pack <$> listOf (elements ['a'..'z']))
    , TiToolCard <$> arbitrary
    ]

-- | Run a TUI worker against a scripted inference endpoint through the real
-- IO interpreter and TUI event channel, then apply every event the TUI would
-- receive to a busy state.
runThroughTui
  :: Fixture.Fixture
  -> (AgentAlgebra IO -> AgentConfig -> ([Message] -> AgentEvent -> IO ()) -> IO ())
  -> IO TuiState
runThroughTui fx run = do
  conn <- either fail pure
    (mkInferenceConnection InterfaceOpenAICompatible (Fixture.fixtureBaseUrl fx) Nothing)
  env <- newIOEnvWithPermissions defaultIOEnvPermissions conn "test-model" "/tmp" False
  chan <- newBChan 64
  run (tuiAlgebra chan env) (goalAgentConfig env "system" Nothing Nothing) (emitRunEnd chan)
  events <- drain chan
  let busy = (initialTuiState "test-model" Nothing) { tsStatus = StatusThinking }
  pure (foldl (\st ev -> fst (updateTui ev st)) busy events)
  where
    drain chan = timeout 100000 (readBChan chan) >>= \case
      Just ev -> (ev :) <$> drain chan
      Nothing -> pure []

spec :: Spec
spec = do
  let baseState = initialTuiState "meta/muse-glimmer-30b" (Just 10)

  describe "TUI Pure State Reducer (Pre-agreed Seam)" $ do
    describe "Text Input and Prompt Submission" $ do
      it "accumulates characters typed by the user" $ do
        let s1 = fst $ updateTui (EvUserKey (KeyChar 'H')) baseState
            s2 = fst $ updateTui (EvUserKey (KeyChar 'i')) s1
        inputText s2 `shouldBe` "Hi"

      it "handles backspace correctly" $ do
        let s1 = baseState { tsInputBuffer = "Hello" }
            s2 = fst $ updateTui (EvUserKey KeyBackspace) s1
        inputText s2 `shouldBe` "Hell"

      it "deletes the previous word with Option+Backspace" $ do
        let start = baseState { tsInputBuffer = "one,   two three!" }
            atMiddle = pressKeys start (replicate 6 KeyLeft)
            deleted = pressKeys atMiddle [KeyWordBackspace]
            repeated = pressKeys deleted [KeyWordBackspace]
        inputText deleted `shouldBe` "one,   three!"
        tsInputCaretFromEnd deleted `shouldBe` 6
        inputText repeated `shouldBe` "three!"
        tsInputCaretFromEnd repeated `shouldBe` 6

      it "deletes separators and Unicode words before the caret" $ do
        let start = baseState { tsInputBuffer = "cafe\x0301,   你好_world!" }
            deleted = pressKeys start [KeyWordBackspace]
        inputText deleted `shouldBe` "cafe\x0301,   "
        inputText (pressKeys deleted [KeyWordBackspace]) `shouldBe` ""

      it "leaves the draft unchanged at the start and preserves plain Backspace" $ do
        let start = baseState { tsInputBuffer = "word" }
            atStart = pressKeys start [KeyHome, KeyWordBackspace]
            plain = pressKeys start [KeyBackspace]
        inputText atStart `shouldBe` "word"
        tsInputCaretFromEnd atStart `shouldBe` 4
        inputText plain `shouldBe` "wor"

      it "keeps Delete at the end equivalent to Backspace" $ do
        let s1 = baseState { tsInputBuffer = "Hello" }
            s2 = fst $ updateTui (EvUserKey KeyDelete) s1
        inputText s2 `shouldBe` "Hell"

      it "keeps edits within the buffer at both ends" $ do
        let start = baseState { tsInputBuffer = "abc" }
            atStart = pressKeys start (replicate 5 KeyLeft ++ [KeyBackspace, KeyChar 'X'])
            atEnd = pressKeys atStart (replicate 5 KeyRight ++ [KeyChar 'Y'])
        inputText atStart `shouldBe` "Xabc"
        inputText atEnd `shouldBe` "XabcY"
        inputText (pressKeys baseState [KeyHome, KeyEnd, KeyLeft, KeyRight, KeyBackspace, KeyDelete])
          `shouldBe` ""

      it "moves and deletes across a letter and its combining accent together" $ do
        let start = baseState { tsInputBuffer = "e\x0301" }
            left = pressKeys start [KeyLeft]
        inputText (pressKeys left [KeyChar 'x']) `shouldBe` "xe\x0301"
        inputText (pressKeys left [KeyDelete]) `shouldBe` ""
        inputText (pressKeys left [KeyRight, KeyBackspace]) `shouldBe` ""

      it "draws a mid-buffer edit like the same draft entered in order" $
        let chunks = listOf1 (elements ["x", " ", "e\x0301", "界", "👍🏽"])
        in forAll chunks $ \left -> forAll chunks $ \right ->
          let prefix = T.concat left
              suffix = T.concat right
              typed = map KeyChar . T.unpack
              edited = pressKeys baseState (typed suffix ++ [KeyHome] ++ typed prefix)
              fresh = pressKeys (baseState { tsInputBuffer = promptBuffer (prefix <> suffix) })
                        (replicate (length right) KeyLeft)
          in conjoin
              [ inputText edited === prefix <> suffix
              , tsInputCaretFromEnd edited === T.length suffix
              , map (renderTestRows edited) [(80, 24), (28, 12)] ===
                  map (renderTestRows fresh) [(80, 24), (28, 12)]
              ]

      describe "extended grapheme clusters (#350)" $ do
        forM_ [ ("an emoji with a skin tone", "👍🏽")
              , ("a flag", "🇨🇦")
              , ("a ZWJ family", "👨\x200D\&👩\x200D\&👧\x200D\&👦")
              ] $ \(description, cluster) ->
          it ("moves and deletes over " ++ description ++ " as one character") $ do
            let start = baseState { tsInputBuffer = promptBuffer ("a" <> cluster <> "b") }
                edit keys = inputText (pressKeys start keys)
            edit [KeyLeft, KeyLeft, KeyChar '|'] `shouldBe` "a|" <> cluster <> "b"
            edit [KeyHome, KeyRight, KeyRight, KeyChar '|'] `shouldBe` "a" <> cluster <> "|b"
            edit [KeyLeft, KeyBackspace] `shouldBe` "ab"
            edit [KeyHome, KeyRight, KeyDelete] `shouldBe` "ab"

        it "steps across flags in pairs, leaving a trailing regional indicator alone" $ do
          let start = baseState { tsInputBuffer = "🇨🇦🇺🇸🇯" }
          inputText (pressKeys start [KeyLeft, KeyBackspace]) `shouldBe` "🇨🇦🇯"
          inputText (pressKeys start [KeyHome, KeyRight, KeyDelete]) `shouldBe` "🇨🇦🇯"

        it "puts the caret after the cluster joined by an inserted ZWJ" $ do
          let start = baseState { tsInputBuffer = "👩👧!" }
              joined = pressKeys start [KeyHome, KeyRight, KeyChar '\x200D']
          inputText (pressKeys joined [KeyChar '|']) `shouldBe` "👩\x200D\&👧|!"
          inputText (pressKeys joined [KeyBackspace]) `shouldBe` "!"

        it "puts the caret after a cluster when insertion joins with the right side at Home" $ do
          let start = baseState { tsInputBuffer = "🏽!" }
          inputText (pressKeys start [KeyHome, KeyChar '👍', KeyChar '|']) `shouldBe` "👍🏽|!"

        it "puts the caret after a cluster formed across a deletion" $ do
          let start = baseState { tsInputBuffer = "👩\x200D\&x👧!" }
          forM_ [[KeyDelete], [KeyRight, KeyBackspace]] $ \delete ->
            inputText (pressKeys start ([KeyHome, KeyRight] ++ delete ++ [KeyChar '|']))
              `shouldBe` "👩\x200D\&👧|!"

        it "keeps a prepended code point with the letter it belongs to during word motion" $ do
          let start = baseState { tsInputBuffer = "go 👍🏽 a\x0600\&b!" }
              insertAt keys = inputText (pressKeys start (keys ++ [KeyChar '|']))
          insertAt [KeyWordLeft] `shouldBe` "go 👍🏽 |a\x0600\&b!"
          insertAt [KeyHome, KeyWordRight, KeyWordRight] `shouldBe` "go 👍🏽 a\x0600\&b|!"

      describe "ASCII prompt editing (#350)" $ do
        it "moves, inserts, and deletes inside a long prompt recalled from history" $ do
          let prefix = T.replicate 8192 "x"
              suffix = T.replicate 256 "y"
              start = baseState { tsPromptHistory = Seq.singleton (prefix <> "bad" <> suffix) }
              recalled = pressKeys start [KeyUp]
              edited = pressKeys recalled (replicate 257 KeyLeft ++ [KeyBackspace, KeyDelete, KeyChar 'e'])
          inputText edited `shouldBe` prefix <> "be" <> suffix
          tsInputCaretFromEnd edited `shouldBe` T.length suffix

        forM_ [("Left", KeyLeft), ("Backspace", KeyBackspace)] $ \(description, key) ->
          it ("keeps repeated " ++ description ++ " allocations bounded on a long restored draft") $ do
            let draft = T.replicate 16384 "x" <> T.replicate 128 "y"
                start = baseState { tsInputBuffer = promptBuffer draft, tsPromptHistory = Seq.singleton "older prompt" }
            restored <- evaluate (pressKeys start [KeyUp, KeyDown])
            -- Measure only reducer work, not constructing the input or rendering it.
            before <- getAllocationCounter
            edited <- evaluate (pressKeys restored (replicate 128 key))
            after <- getAllocationCounter
            (before - after) `shouldSatisfy` (< 1024 * 1024)
            if key == KeyLeft
              then do
                inputText edited `shouldBe` draft
                tsInputCaretFromEnd edited `shouldBe` 128
              else do
                inputText edited `shouldBe` T.replicate 16384 "x"
                tsInputCaretFromEnd edited `shouldBe` 0

        it "shares the long suffix when typing at Home (#399)" $ do
          let suffix = T.replicate 16384 "y"
              start = baseState { tsInputBuffer = promptBuffer suffix }
          atHome <- evaluate (pressKeys start [KeyHome])
          before <- getAllocationCounter
          edited <- evaluate (pressKeys atHome (replicate 128 (KeyChar 'x')))
          after <- getAllocationCounter
          (before - after) `shouldSatisfy` (< 1024 * 1024)
          inputText edited `shouldBe` T.replicate 128 "x" <> suffix
          tsInputCaretFromEnd edited `shouldBe` T.length suffix

        it "does not allocate grapheme scans for repeated ASCII edits in the middle" $ do
          let prefix = T.replicate 16384 "x"
              suffix = T.replicate 128 "y"
              start = baseState { tsInputBuffer = promptBuffer (prefix <> suffix) }
          middle <- evaluate (pressKeys start (replicate 128 KeyLeft))
          before <- getAllocationCounter
          edited <- evaluate (pressKeys middle (replicate 64 KeyBackspace))
          after <- getAllocationCounter
          (before - after) `shouldSatisfy` (< 4 * 1024 * 1024)
          inputText edited `shouldBe` T.dropEnd 64 prefix <> suffix
          tsInputCaretFromEnd edited `shouldBe` 128

        it "moves over CRLF and keeps it together when a deletion joins it" $ do
          let start = baseState { tsInputBuffer = "a\r\n" }
              split = baseState { tsInputBuffer = "a\rx\nb" }
          inputText (pressKeys start [KeyLeft, KeyChar '|']) `shouldBe` "a|\r\n"
          inputText (pressKeys start [KeyBackspace]) `shouldBe` "a"
          inputText (pressKeys split [KeyHome, KeyRight, KeyRight, KeyDelete, KeyChar '|'])
            `shouldBe` "a\r\n|b"

        it "does not mistake printable ASCII next to a Prepend or combining mark for a boundary" $ do
          let prepended = baseState { tsInputBuffer = "abc\x0600\&d" }
              mark = baseState { tsInputBuffer = "abc\r\x0301!" }
          inputText (pressKeys prepended [KeyLeft, KeyChar '|']) `shouldBe` "abc|\x0600\&d"
          inputText (pressKeys prepended [KeyBackspace]) `shouldBe` "abc"
          inputText (pressKeys mark (replicate 2 KeyLeft ++ [KeyBackspace, KeyChar '|']))
            `shouldBe` "abc\x0301|!"

      it "jumps over separators and Unicode words without changing the draft" $ do
        let start = baseState { tsInputBuffer = "cafe\x0301,   你好_world!" }
            insertAt keys = inputText (pressKeys start (keys ++ [KeyChar '|']))
        insertAt [KeyWordLeft] `shouldBe` "cafe\x0301,   |你好_world!"
        insertAt (replicate 3 KeyWordLeft) `shouldBe` "|cafe\x0301,   你好_world!"
        insertAt [KeyHome, KeyWordRight] `shouldBe` "cafe\x0301|,   你好_world!"
        insertAt [KeyHome, KeyWordRight, KeyWordRight] `shouldBe` "cafe\x0301,   你好_world|!"
        insertAt (replicate 3 KeyWordRight) `shouldBe` "cafe\x0301,   你好_world!|"

      it "keeps a variation selector with its symbol during word motion" $ do
        let start = baseState { tsInputBuffer = "✈️ go" }
        inputText (pressKeys start [KeyWordLeft, KeyWordLeft, KeyChar '|']) `shouldBe` "|✈️ go"
        inputText (pressKeys start [KeyHome, KeyWordRight, KeyChar '|']) `shouldBe` "✈️ go|"

      it "uses Home and End to edit both sides of a wide character" $ do
        let start = baseState { tsInputBuffer = "a你bc" }
            edited = pressKeys start [KeyHome, KeyRight, KeyDelete, KeyChar 'X', KeyEnd, KeyChar '!']
        inputText edited `shouldBe` "aXbc!"

      it "starts the next input at the end after clearing or submitting a slash command" $ do
        let start = pressKeys (baseState { tsInputBuffer = "/status" }) [KeyHome]
        forM_ [KeyCtrl 'u', KeyEnter] $ \clear ->
          inputText (pressKeys start [clear, KeyChar 'a', KeyChar 'b']) `shouldBe` "ab"

      it "handles Ctrl+U to clear the input buffer" $ do
        let s1 = baseState { tsInputBuffer = "Clear me" }
            s2 = fst $ updateTui (EvUserKey (KeyCtrl 'u')) s1
        inputText s2 `shouldBe` ""

      it "submits prompt on Enter and emits ActionRunAgent" $ do
        let s1 = baseState { tsInputBuffer = "Refactor module" }
            (s2, actions) = updateTui (EvUserKey KeyEnter) s1
        inputText s2 `shouldBe` ""
        tsStatus s2 `shouldBe` StatusThinking
        tsHistory s2 `shouldBe` [DiUser "Refactor module"]
        actions `shouldBe` [ActionRunAgent "Refactor module"]

      it "ignores empty prompt submissions" $ do
        let (s1, actions) = updateTui (EvUserKey KeyEnter) baseState
        tsStatus s1 `shouldBe` StatusIdle
        actions `shouldBe` []

    describe "Long prompt visibility (Issue #89)" $ do
      let tailMarker = "TAILXYZ"
          headMarker = "HEADABC"
          regionH = 30
          longPrompt widthCopies =
            headMarker <> T.replicate widthCopies "word1234 " <> tailMarker
          screenFor cols st =
            let region = (cols, regionH)
                rows = renderTestRows st region
            in (rows, T.unlines rows)
          promptState prompt = baseState { tsInputBuffer = promptBuffer prompt, tsFocus = FocusInput }
          inputRows = drop 1 . dropWhile (not . T.isInfixOf "Prompt (Active)") . dropEnd 1
          dropEnd n rows = take (length rows - n) rows
          packedInput = T.filter (not . isSpace) . T.concat . inputRows
          dumpScreen :: Int -> T.Text -> [T.Text] -> T.Text -> String
          dumpScreen cols prompt rows screen = unlines
            [ "cols=" <> show cols
            , "promptChars=" <> show (T.length prompt)
            , "packedInput=" <> T.unpack (packedInput rows)
            , "inputRows:"
            , T.unpack (T.unlines (inputRows rows))
            , "full screen:"
            , T.unpack screen
            ]
          assertPromptVisible cols prompt extra = do
            let st = promptState prompt
                (rows, screen) = screenFor cols st
                packed = packedInput rows
                dump = dumpScreen cols prompt rows screen
            unless (tailMarker `T.isInfixOf` packed) $
              expectationFailure dump
            unless (tailMarker `T.isSuffixOf` packed) $
              expectationFailure $ "typing position is not at the visible end of the input\n" <> dump
            extra packed dump

      it "keeps hard breaks distinct from soft wraps at the caret" $ do
        let fullRow = T.replicate 18 "你"
            draft = promptState (fullRow <> "\nfoo")
            visible = map T.strip . inputRows . fst . screenFor 40
            beforeBreak = pressKeys draft (replicate 4 KeyLeft)
        visible beforeBreak `shouldBe` ["❯ " <> fullRow, "", "foo"]
        visible (pressKeys beforeBreak [KeyRight]) `shouldBe` ["❯ " <> fullRow, "foo"]
        visible (promptState "\na\n\n") `shouldBe` ["❯", "a", "", ""]

      it "keeps a short prompt fully visible" $
        assertPromptVisible 40 (longPrompt 0) $ \packed dump ->
          unless (headMarker `T.isInfixOf` packed) $ expectationFailure dump

      it "keeps the typing position visible at a narrow 40-col terminal" $
        assertPromptVisible 40 (longPrompt 3) $ \packed dump ->
          unless (headMarker `T.isInfixOf` packed) $ expectationFailure dump

      it "keeps the typing position visible for an unbroken long token" $
        assertPromptVisible 40 (T.replicate 60 "x" <> tailMarker) $ \_ _ -> pure ()

      it "keeps the typing position visible at an ordinary 80-col terminal" $
        assertPromptVisible 80 (longPrompt 8) $ \packed dump ->
          unless (headMarker `T.isInfixOf` packed) $ expectationFailure dump

      it "keeps the typing position visible when the prompt is several times the box width" $
        assertPromptVisible 40 (longPrompt 20) $ \_ _ -> pure ()

      it "keeps wide characters from pushing the cursor out of the input area" $
        assertPromptVisible 40 (T.replicate 20 "你" <> tailMarker) $ \_ _ -> pure ()

      it "keeps combining characters attached while wrapping" $
        assertPromptVisible 40 (T.replicate 30 "e\x0301" <> tailMarker) $ \_ _ -> pure ()

      it "submits the complete long message unchanged" $ do
        let prompt = longPrompt 20
            s1 = promptState prompt
            (s2, actions) = updateTui (EvUserKey KeyEnter) s1
        inputText s2 `shouldBe` ""
        actions `shouldBe` [ActionRunAgent prompt]

      it "corrects taxl to tail in a wrapped prompt and submits the whole buffer (#346)" $ do
        let prefix = T.replicate 49 "word "
            start = promptState (prefix <> "taxl")
            edited = pressKeys start [KeyLeft, KeyBackspace, KeyChar 'i']
            (rows, _) = screenFor 40 edited
            (_, actions) = updateTui (EvUserKey KeyEnter) edited
        packedInput rows `shouldSatisfy` T.isSuffixOf "tail"
        actions `shouldBe` [ActionRunAgent (prefix <> "tail")]

      it "shows the beginning of a tall prompt when Home moves the caret there" $ do
        let start = promptState (longPrompt 30)
            atStart = pressKeys start [KeyHome, KeyChar '>']
            (_, startScreen) = screenFor 40 atStart
            (endRows, _) = screenFor 40 (pressKeys atStart [KeyEnd, KeyChar '!'])
        startScreen `shouldSatisfy` T.isInfixOf ("❯ >" <> headMarker)
        startScreen `shouldNotSatisfy` T.isInfixOf tailMarker
        packedInput endRows `shouldSatisfy` T.isSuffixOf (tailMarker <> "!")

      it "opens a continuation row for the caret when the last row is exactly full" $ do
        let fullRow = T.replicate 18 "你"
            (rows, screen) = screenFor 40 (promptState fullRow)
        case dropWhile (not . T.isInfixOf fullRow) rows of
          _ : next : _ -> next `shouldBe` T.replicate 40 " "
          _ -> expectationFailure (T.unpack screen)

      it "keeps the typing position visible after backspacing across a wrap boundary" $ do
        let prompt = longPrompt 3
            s1 = fst $ updateTui (EvUserKey KeyBackspace) (promptState prompt)
        inputText s1 `shouldBe` T.init prompt
        let (rows, screen) = screenFor 40 s1
            dump = dumpScreen 40 (inputText s1) rows screen
        unless ("TAILXY" `T.isInfixOf` packedInput rows) $
          expectationFailure dump

      it "restores the placeholder after clearing a long prompt" $ do
        let s1 = fst $ updateTui (EvUserKey (KeyCtrl 'u')) (promptState (longPrompt 8))
        inputText s1 `shouldBe` ""
        let (rows, screen) = screenFor 40 s1
        any ("Type a task prompt" `T.isInfixOf`) rows `shouldBe` True
        tailMarker `T.isInfixOf` screen `shouldBe` False

      it "keeps a recalled long prompt visible" $ do
        let prompt = longPrompt 8
            s0 = baseState { tsPromptHistory = Seq.singleton prompt, tsInputBuffer = "draft", tsFocus = FocusInput }
            s1 = fst $ updateTui (EvUserKey KeyUp) s0
        inputText s1 `shouldBe` prompt
        let (rows, screen) = screenFor 40 s1
            dump = dumpScreen 40 prompt rows screen
        unless (tailMarker `T.isInfixOf` packedInput rows) $
          expectationFailure dump

      it "keeps the typing position visible after a resize from 80 to 40 columns" $ do
        let prompt = longPrompt 8
            st = promptState prompt
            (rows80, screen80) = screenFor 80 st
            (rows40, screen40) = screenFor 40 st
        unless (tailMarker `T.isInfixOf` packedInput rows80) $
          expectationFailure (dumpScreen 80 prompt rows80 screen80)
        unless (tailMarker `T.isInfixOf` packedInput rows40) $
          expectationFailure (dumpScreen 40 prompt rows40 screen40)

      it "shows and accepts the slash completion only at the prompt end" $ do
        let start = promptState "/cle"
            editing = pressKeys start [KeyLeft]
            (_, atEnd) = screenFor 40 start
            (_, inMiddle) = screenFor 40 editing
            focusSwitched = pressKeys editing [KeyTab]
            completed = pressKeys editing [KeyEnd, KeyTab, KeyChar '!']
        atEnd `shouldSatisfy` T.isInfixOf "/clear"
        inMiddle `shouldSatisfy` T.isInfixOf "/cle"
        inMiddle `shouldNotSatisfy` T.isInfixOf "/clear"
        inputText focusSwitched `shouldBe` "/cle"
        tsFocus focusSwitched `shouldBe` FocusTranscript
        inputText completed `shouldBe` "/clear!"

    describe "Focus Navigation" $ do
      it "cycles focus with Tab between Input and Transcript" $ do
        tsFocus baseState `shouldBe` FocusInput
        let s1 = fst $ updateTui (EvUserKey KeyTab) baseState
        tsFocus s1 `shouldBe` FocusTranscript
        let s2 = fst $ updateTui (EvUserKey KeyTab) s1
        tsFocus s2 `shouldBe` FocusInput

      it "cycles backwards with BackTab between Input and Transcript" $ do
        let s1 = fst $ updateTui (EvUserKey KeyBackTab) baseState
        tsFocus s1 `shouldBe` FocusTranscript
        let s2 = fst $ updateTui (EvUserKey KeyBackTab) s1
        tsFocus s2 `shouldBe` FocusInput

    describe "Cancellation and Quitting" $ do
      it "quits on Ctrl+Q" $ do
        let (s1, actions) = updateTui (EvUserKey (KeyCtrl 'q')) baseState
        tsShouldQuit s1 `shouldBe` True
        actions `shouldBe` [ActionQuit]

      it "quits on Ctrl+C when idle" $ do
        let (s1, actions) = updateTui (EvUserKey (KeyCtrl 'c')) baseState
        tsShouldQuit s1 `shouldBe` True
        actions `shouldBe` [ActionQuit]

      it "cancels turn on Esc or Ctrl+C when busy" $ do
        let busyState = baseState { tsStatus = StatusThinking }
        let (s1, actions) = updateTui (EvUserKey KeyEsc) busyState
        tsCancelRequested s1 `shouldBe` True
        tsStatus s1 `shouldBe` StatusError "Turn cancelled by user."
        actions `shouldBe` [ActionCancelAgent]

      it "restores FocusInput and allows typing after cancelling turn with Esc" $ do
        let s0 = baseState { tsInputBuffer = "Initial prompt" }
            s1 = pressKeys s0 [KeyEnter, KeyTab]
        tsStatus s1 `shouldBe` StatusThinking
        tsFocus s1 `shouldBe` FocusTranscript
        let (s2, actions) = updateTui (EvUserKey KeyEsc) s1
        tsStatus s2 `shouldBe` StatusError "Turn cancelled by user."
        actions `shouldBe` [ActionCancelAgent]
        tsFocus s2 `shouldBe` FocusInput
        let (s3, _) = updateTui (EvUserKey (KeyChar 'n')) s2
            (s4, _) = updateTui (EvUserKey (KeyChar 'e')) s3
            (s5, _) = updateTui (EvUserKey (KeyChar 'w')) s4
        inputText s5 `shouldBe` "new"

      it "restores FocusInput and allows typing after cancelling turn with Ctrl+C when busy" $ do
        let s0 = baseState { tsInputBuffer = "Initial prompt" }
            s1 = pressKeys s0 [KeyEnter, KeyTab]
        tsStatus s1 `shouldBe` StatusThinking
        tsFocus s1 `shouldBe` FocusTranscript
        let (s2, actions) = updateTui (EvUserKey (KeyCtrl 'c')) s1
        tsStatus s2 `shouldBe` StatusError "Turn cancelled by user."
        actions `shouldBe` [ActionCancelAgent]
        tsFocus s2 `shouldBe` FocusInput
        let (s3, _) = updateTui (EvUserKey (KeyChar 'h')) s2
            (s4, _) = updateTui (EvUserKey (KeyChar 'i')) s3
        inputText s4 `shouldBe` "hi"

      it "allows submitting a new prompt after cancelling turn with Esc" $ do
        let s0 = baseState { tsInputBuffer = "First prompt" }
            (s1, _) = updateTui (EvUserKey KeyEnter) s0
            (s1Admitted, _) = updateTui (EvWorker 1 (WorkerAgent (EvPromptAdmitted "First prompt"))) s1
            (s2, _) = updateTui (EvUserKey KeyEsc) s1Admitted
            (s3, _) = updateTui (EvUserKey (KeyChar 'r')) s2
            (s4, _) = updateTui (EvUserKey (KeyChar 'e')) s3
            (s5, _) = updateTui (EvUserKey (KeyChar 't')) s4
            (s6, _) = updateTui (EvUserKey (KeyChar 'r')) s5
            (s7, _) = updateTui (EvUserKey (KeyChar 'y')) s6
            (s8, actions) = updateTui (EvUserKey KeyEnter) s7
        tsStatus s8 `shouldBe` StatusThinking
        tsCancelRequested s8 `shouldBe` False
        tsHistory s8 `shouldBe` [DiUser "First prompt", DiUser "retry"]
        actions `shouldBe` [ActionRunAgent "retry"]

      it "resets cancellation when an approved goal starts" $ do
        let busyState = baseState { tsStatus = StatusThinking }
            (cancelled, _) = updateTui (EvUserKey KeyEsc) busyState
            (submitted, actions) = updateTui (EvSubmit "/goal check tests") cancelled
            (started, _) = activateGoal 0 "check tests" submitted
        tsCancelRequested cancelled `shouldBe` True
        actions `shouldBe` [ActionSetGoal "check tests"]
        tsCancelRequested started `shouldBe` False

    describe "Help Overlay" $ do
      it "toggles help on '?' when not typing in input" $ do
        let historyFocus = baseState { tsFocus = FocusHistory }
            s1 = fst $ updateTui (EvUserKey (KeyChar '?')) historyFocus
        tsShowHelp s1 `shouldBe` True
        let s2 = fst $ updateTui (EvUserKey (KeyChar '?')) s1
        tsShowHelp s2 `shouldBe` False

      it "dismisses help on Esc, F1, and '?' (even from input focus)" $ do
        let helpOpen = baseState { tsShowHelp = True }
            esc = fst $ updateTui (EvUserKey KeyEsc) helpOpen
            f1 = fst $ updateTui (EvUserKey KeyF1) helpOpen
            qmark = fst $ updateTui (EvUserKey (KeyChar '?')) helpOpen
        tsShowHelp esc `shouldBe` False
        tsShowHelp f1 `shouldBe` False
        tsShowHelp qmark `shouldBe` False

      it "ignores typing and submit while help is open" $ do
        let helpOpen = baseState { tsShowHelp = True, tsInputBuffer = "draft" }
            (typed, typedActions) = updateTui (EvUserKey (KeyChar 'x')) helpOpen
            (submitted, submitActions) = updateTui (EvUserKey KeyEnter) helpOpen
        inputText typed `shouldBe` "draft"
        typedActions `shouldBe` []
        inputText submitted `shouldBe` "draft"
        tsStatus submitted `shouldBe` tsStatus helpOpen
        submitActions `shouldBe` []

      it "ignores focus switching while help is open" $ do
        let helpOpen = baseState { tsShowHelp = True, tsFocus = FocusInput }
            (s1, actions) = updateTui (EvUserKey KeyTab) helpOpen
        tsFocus s1 `shouldBe` FocusInput
        actions `shouldBe` []

    describe "Agent Event Processing" $ do
      it "updates status and turn counter on EvTurnStart" $ do
        let s1 = fst $ updateTui (EvHarness (EvTurnStart 3)) baseState
        tsCurrentTurn s1 `shouldBe` 3
        tsStatus s1 `shouldBe` StatusThinking

      it "records LLM assistant text into history" $ do
        let s1 = fst $ updateTui (EvHarness (EvLLMResponse (Just "Working on it...") [] Nothing)) baseState
        tsHistory s1 `shouldBe` [DiAssistant "Working on it..."]
        tsStatus s1 `shouldBe` StatusFinished

      it "yields assistant text followed by N Pending cards in order on EvLLMResponse" $ do
        let calls =
              [ ToolCall "call-1" "read_file" "{\"path\":\"foo.hs\"}"
              , ToolCall "call-2" "list_dir" "{\"path\":\".\"}"
              ]
            resp = EvHarness (EvLLMResponse (Just "Investigating the repo") calls Nothing)
            (s1, _) = updateTui resp baseState
        transcriptItems (tsTranscript s1) `shouldBe`
          [ TiAssistant "Investigating the repo"
          , TiToolCard (ToolCard "call-1" "read_file" "{\"path\":\"foo.hs\"}" Pending False)
          , TiToolCard (ToolCard "call-2" "list_dir" "{\"path\":\".\"}" Pending False)
          ]

      it "transitions Pending -> Running (with args replaced) on EvToolCall" $ do
        let calls = [ToolCall "call-1" "read_file" "{\"path\":\"foo.hs\"}"]
            s0 = fst $ updateTui (EvHarness (EvLLMResponse (Just "Starting") calls Nothing)) baseState
            (s1, _) = updateTui (EvHarness (EvToolCall "read_file" "{\"path\":\"foo_rewritten.hs\"}")) s0
        tsStatus s1 `shouldBe` StatusRunningTool "read_file"
        transcriptItems (tsTranscript s1) `shouldBe`
          [ TiAssistant "Starting"
          , TiToolCard (ToolCard "call-1" "read_file" "{\"path\":\"foo_rewritten.hs\"}" Running False)
          ]
        tsSelectedToolIndex s1 `shouldBe` 0

      it "keeps explicit tool selection when a later tool starts" $ do
        let inspected = ToolCard "call-1" "read_file" "{}" (Finished (ToolSuccess "ok")) False
            queuedCard = ToolCard "call-2" "list_dir" "{}" Pending False
            initial = baseState
              { tsFocus = FocusTranscript
              , tsTranscript = transcriptFromList [TiToolCard inspected, TiToolCard queuedCard]
              , tsSelectedToolIndex = 0
              }
            event = EvHarness (EvToolCall "list_dir" "{}")
        forM_ [(FollowSelectedTool, 0), (FollowTail, 1), (BrowseHistory, 1)] $ \(mode, expectedIndex) -> do
          let (updated, _) = updateTui event (initial { tsTranscriptScrollMode = mode })
          tsSelectedToolIndex updated `shouldBe` expectedIndex
          transcriptItems (tsTranscript updated) `shouldBe`
            [TiToolCard inspected, TiToolCard (queuedCard { tcLifecycle = Running })]

      it "transitions Running -> Finished on EvToolResult" $ do
        let calls = [ToolCall "call-1" "read_file" "{\"path\":\"foo.hs\"}"]
            s0 = fst $ updateTui (EvHarness (EvLLMResponse (Just "Starting") calls Nothing)) baseState
            s1 = fst $ updateTui (EvHarness (EvToolCall "read_file" "{\"path\":\"foo.hs\"}")) s0
            (s2, _) = updateTui (EvHarness (EvToolResult "read_file" (ToolSuccess "file contents"))) s1
        tsStatus s2 `shouldBe` StatusThinking
        transcriptItems (tsTranscript s2) `shouldBe`
          [ TiAssistant "Starting"
          , TiToolCard (ToolCard "call-1" "read_file" "{\"path\":\"foo.hs\"}" (Finished (ToolSuccess "file contents")) False)
          ]

      it "denies the running occurrence when permission uses its canonical tool name" $ do
        let calls =
              [ ToolCall "call-1" "ListDir" "{\"path\":\"private\"}"
              , ToolCall "call-2" "run_command" "rm -rf /"
              ]
            s0 = fst $ updateTui (EvHarness (EvLLMResponse (Just "Checking") calls Nothing)) baseState
            sRunning = fst $ updateTui (EvHarness (EvToolCall "ListDir" "{\"path\":\"private\"}")) s0
            (s1, _) = updateTui (EvHarness (EvPermissionDenied "list_dir" "Protected path")) sRunning
        transcriptItems (tsTranscript s1) `shouldBe`
          [ TiAssistant "Checking"
          , TiToolCard (ToolCard "call-1" "ListDir" "{\"path\":\"private\"}" (Denied "Protected path") False)
          , TiToolCard (ToolCard "call-2" "run_command" "rm -rf /" Pending False)
          , TiNotice "Permission denied for list_dir: Protected path"
          ]

      it "resets status to Thinking on EvPermissionDenied after EvToolCall" $ do
        let calls = [ToolCall "call-1" "write_file" "{\"path\":\"config.json\"}"]
            s0 = fst $ updateTui (EvHarness (EvLLMResponse (Just "Starting") calls Nothing)) baseState
            (s1, _) = updateTui (EvHarness (EvToolCall "write_file" "{\"path\":\"config.json\"}")) s0
            (s2, _) = updateTui (EvHarness (EvPermissionDenied "write_file" "Access denied by policy")) s1
        tsStatus s1 `shouldBe` StatusRunningTool "write_file"
        tsStatus s2 `shouldBe` StatusThinking

      it "pauses a PermAsk on the pending tool and shows the reason (Issue #91)" $ do
        let calls = [ToolCall "call-1" "write_file" "{\"path\":\"hello.txt\",\"content\":\"hello\"}"]
            s0 = fst $ updateTui (EvHarness (EvLLMResponse (Just "Writing") calls Nothing)) baseState
            (s1, _) = updateTui (EvHarness (EvToolCall "write_file" "{\"path\":\"hello.txt\",\"content\":\"hello\"}")) s0
            (s2, actions) = updateTui
              (EvHarness (EvPermissionAsk 1 "write_file" "{\"path\":\"hello.txt\",\"content\":\"hello\"}" "Tool execution requires approval: write_file"))
              s1
        actions `shouldBe` []
        tsStatus s2 `shouldBe` StatusAwaitingPermission "write_file"
        tsPendingAsk s2 `shouldBe` Just (PermissionPrompt 1 "write_file" "{\"path\":\"hello.txt\",\"content\":\"hello\"}" "Tool execution requires approval: write_file")

      it "approves a pending ask with y or Enter and denies with n (Issue #91)" $ do
        let sAsk = (fst $ updateTui
              (EvHarness (EvPermissionAsk 7 "write_file" "{\"path\":\"hello.txt\"}" "needs approval"))
              baseState)
            (sYes, aYes) = updateTui (EvUserKey (KeyChar 'y')) sAsk
            (_sEnter, aEnter) = updateTui (EvUserKey KeyEnter) sAsk
            (sNo, aNo) = updateTui (EvUserKey (KeyChar 'n')) sAsk
        aYes `shouldBe` [ActionRespondPermission 7 True]
        tsPendingAsk sYes `shouldBe` Nothing
        tsStatus sYes `shouldBe` StatusRunningTool "write_file"
        aEnter `shouldBe` [ActionRespondPermission 7 True]
        aNo `shouldBe` [ActionRespondPermission 7 False]
        tsPendingAsk sNo `shouldBe` Nothing
        tsStatus sNo `shouldBe` StatusThinking

      it "scrolls the pending approval command without responding or moving the transcript" $ do
        let sAsk = fst $ updateTui
              (EvHarness (EvPermissionAsk 7 "run_command" "{}" "needs approval"))
              baseState
        mapM_ (\(key, delta) -> do
          let (sNext, actions) = updateTui (EvUserKey key) sAsk
          sNext `shouldBe` sAsk
          actions `shouldBe` [ActionScrollPermission 7 delta])
          [(KeyUp, -1), (KeyDown, 1), (KeyPageUp, -5), (KeyPageDown, 5),
           (KeyScrollUp, -3), (KeyScrollDown, 3)]

      it "cancels a pending ask with Esc and drops stale y (Issue #91)" $ do
        let sAsk = fst $ updateTui
              (EvHarness (EvPermissionAsk 3 "write_file" "{}" "needs approval"))
              baseState
            (sCancel, aCancel) = updateTui (EvUserKey KeyEsc) sAsk
            (sStale, aStale) = updateTui (EvUserKey (KeyChar 'y')) sCancel
        aCancel `shouldBe` [ActionCancelAgent]
        tsPendingAsk sCancel `shouldBe` Nothing
        tsCancelRequested sCancel `shouldBe` True
        aStale `shouldBe` []
        tsPendingAsk sStale `shouldBe` Nothing

      it "renders the approval overlay with tool, target, and reason (Issue #91)" $ do
        let sAsk = (fst $ updateTui
              (EvHarness (EvPermissionAsk 1 "write_file" "{\"path\":\"hello.txt\"}" "Tool execution requires approval: write_file"))
              baseState)
            rows = renderTestRows sAsk (100, 30)
            screen = T.unlines rows
        screen `shouldSatisfy` ("Approval required" `T.isInfixOf`)
        screen `shouldSatisfy` ("write_file" `T.isInfixOf`)
        screen `shouldSatisfy` ("hello.txt" `T.isInfixOf`)
        screen `shouldSatisfy` ("Tool execution requires approval" `T.isInfixOf`)
        screen `shouldSatisfy` ("approve" `T.isInfixOf`)

      describe "approval display" $ do
        let overlay tool args = renderTestRows
              (fst (updateTui (EvHarness (EvPermissionAsk 1 tool args "needs approval")) baseState))
              (90, 24)
            has text = any (T.isInfixOf text)
        it "renders TaskCreate's name and nonblank command for every spelling (#374)" $ do
          forM_ ["TaskCreate", "task_create", "taskcreate"] $ \tool -> do
            let rows = overlay tool "{\"name\":\"fixture-task\",\"command\":\"printf fixture\"}"
            rows `shouldSatisfy` has "fixture-task"
            rows `shouldSatisfy` has "printf fixture"

        it "keeps the name-only TaskCreate display for missing or blank commands (#374)" $ do
          let nameOnly = overlay "TaskCreate" "{\"name\":\"fixture-task\"}"
          nameOnly `shouldSatisfy` has "fixture-task"
          overlay "TaskCreate" "{\"name\":\"fixture-task\",\"command\":\"  \\n\\t\"}" `shouldBe` nameOnly

        it "starts a long command at its visible head with the decision controls (#378)" $ do
          let rows = overlay "run_command"
                ("{\"command\":\"# FIRST-LINE\\n" <> T.replicate 36 "# middle\\n" <> "# LAST-LINE\"}")
          rows `shouldSatisfy` has "# FIRST-LINE"
          rows `shouldNotSatisfy` has "# LAST-LINE"
          rows `shouldSatisfy` has "PgDn: scroll command"
          rows `shouldSatisfy` has "y approve"
          rows `shouldSatisfy` has "n deny"

      it "transitions all unresolved (Pending or Running) cards -> Cancelled on cancel" $ do
        let calls =
              [ ToolCall "call-1" "tool1" "arg1"
              , ToolCall "call-2" "tool2" "arg2"
              , ToolCall "call-3" "tool3" "arg3"
              ]
            s0 = fst $ updateTui (EvHarness (EvLLMResponse (Just "Running tools") calls Nothing)) baseState
            s1 = fst $ updateTui (EvHarness (EvToolCall "tool1" "arg1")) s0
            s2 = fst $ updateTui (EvHarness (EvToolResult "tool1" (ToolSuccess "done1"))) s1
            s3 = fst $ updateTui (EvHarness (EvToolCall "tool2" "arg2")) s2
            (s4, actions) = updateTui (EvUserKey KeyEsc) s3
        actions `shouldBe` [ActionCancelAgent]
        tsCancelRequested s4 `shouldBe` True
        transcriptItems (tsTranscript s4) `shouldBe`
          [ TiAssistant "Running tools"
          , TiToolCard (ToolCard "call-1" "tool1" "arg1" (Finished (ToolSuccess "done1")) False)
          , TiToolCard (ToolCard "call-2" "tool2" "arg2" Cancelled False)
          , TiToolCard (ToolCard "call-3" "tool3" "arg3" Cancelled False)
          ]

      it "interleaves text and tool cards across two turns in exact emission order" $ do
        let (s1, _) = updateTui (EvSubmit "Read config") baseState
            (s2, _) = updateTui (EvHarness (EvLLMResponse (Just "Reading config file") [ToolCall "c1" "read_file" "config.json"] Nothing)) s1
            (s3, _) = updateTui (EvHarness (EvToolCall "read_file" "config.json")) s2
            (s4, _) = updateTui (EvHarness (EvToolResult "read_file" (ToolSuccess "{\"port\":8080}"))) s3
            (s5, _) = updateTui (EvHarness (EvLLMResponse (Just "Now starting server") [ToolCall "c2" "run_command" "serve"] Nothing)) s4
            (s6, _) = updateTui (EvHarness (EvToolCall "run_command" "serve")) s5
            (s7, _) = updateTui (EvHarness (EvToolResult "run_command" (ToolSuccess "Server started"))) s6
            (s8, _) = updateTui (EvHarness (EvDone "All operations complete.")) s7
        transcriptItems (tsTranscript s8) `shouldBe`
          [ TiUser "Read config"
          , TiAssistant "Reading config file"
          , TiToolCard ((ToolCard "c1" "read_file" "config.json" (Finished (ToolSuccess "{\"port\":8080}")) False) { tcPendingRun = Just 1 })
          , TiAssistant "Now starting server"
          , TiToolCard ((ToolCard "c2" "run_command" "serve" (Finished (ToolSuccess "Server started")) False) { tcPendingRun = Just 1 })
          , TiAssistant "All operations complete."
          ]

      it "toggles tool expansion on Enter and Space when FocusTranscript is active" $ do
        let calls = [ToolCall "c1" "run_command" "echo hi"]
            s0 = fst $ updateTui (EvHarness (EvLLMResponse (Just "reply") calls Nothing)) baseState
            transcriptFocus = s0 { tsFocus = FocusTranscript }
            (s1, _) = updateTui (EvUserKey KeyEnter) transcriptFocus
        case [tc | TiToolCard tc <- transcriptItems (tsTranscript s1)] of
          [card] -> tcExpanded card `shouldBe` True
          _      -> expectationFailure "Expected tool card"
        let (s2, _) = updateTui (EvUserKey (KeyChar ' ')) s1
        case [tc | TiToolCard tc <- transcriptItems (tsTranscript s2)] of
          [card] -> tcExpanded card `shouldBe` False
          _      -> expectationFailure "Expected tool card"

      it "moves and clamps tool card selection on Up and Down in FocusTranscript" $ do
        let tool1 = TiToolCard (ToolCard "c1" "read_file" "{}" Pending False)
            tool2 = TiToolCard (ToolCard "c2" "write_file" "{}" Pending False)
            tool3 = TiToolCard (ToolCard "c3" "run_command" "{}" Pending False)
            s0 = baseState { tsFocus = FocusTranscript, tsTranscript = transcriptFromList [tool1, tool2, tool3], tsSelectedToolIndex = 1, tsTranscriptScrollMode = FollowSelectedTool }
            (sUp, aUp) = updateTui (EvUserKey KeyUp) s0
        tsSelectedToolIndex sUp `shouldBe` 0
        aUp `shouldBe` [ActionScrollTranscript (-1)]
        let (sUp2, aUp2) = updateTui (EvUserKey KeyUp) sUp
        tsSelectedToolIndex sUp2 `shouldBe` 0
        aUp2 `shouldBe` [ActionScrollTranscript (-1)]
        let (sDown, aDown) = updateTui (EvUserKey KeyDown) s0
        tsSelectedToolIndex sDown `shouldBe` 2
        aDown `shouldBe` [ActionScrollTranscript 1]
        let (sDown2, aDown2) = updateTui (EvUserKey KeyDown) sDown
        tsSelectedToolIndex sDown2 `shouldBe` 2
        tsTranscriptScrollMode sDown2 `shouldBe` FollowTail
        aDown2 `shouldBe` []

      it "scrolls transcript one line on Up and Down in FocusTranscript when no tool cards exist" $ do
        let s0 = baseState { tsFocus = FocusTranscript, tsTranscript = transcriptFromList [TiUser "hi", TiAssistant "hello"] }
            (sDown, aDown) = updateTui (EvUserKey KeyDown) s0
        aDown `shouldBe` [ActionScrollTranscript 1]
        let (_sUp, aUp) = updateTui (EvUserKey KeyUp) sDown
        aUp `shouldBe` [ActionScrollTranscript (-1)]

      it "selects a tool on Up but stays live on Down at the tail" $ do
        let card = ToolCard "1" "bash" "ls" (Finished (ToolSuccess "ok")) False
            st = baseState
              { tsFocus = FocusTranscript
              , tsTranscript = transcriptFromList [TiUser "Prompt 1", TiToolCard card, TiAssistant "Response 1"]
              , tsTranscriptScroll = 10
              }
            (stUp, actionsUp) = updateTui (EvUserKey KeyUp) st
        actionsUp `shouldBe` [ActionScrollTranscript (-1)]
        tsTranscriptScroll stUp `shouldBe` 9
        let (stDown, actionsDown) = updateTui (EvUserKey KeyDown) st
        actionsDown `shouldBe` []
        tsTranscriptScrollMode stDown `shouldBe` FollowTail

      it "scrolls transcript 5 lines on PgUp and PgDn in FocusTranscript" $ do
        let s0 = baseState { tsFocus = FocusTranscript }
            (sDown, aDown) = updateTui (EvUserKey KeyPageDown) s0
        aDown `shouldBe` [ActionScrollTranscript 5]
        let (_sUp, aUp) = updateTui (EvUserKey KeyPageUp) sDown
        aUp `shouldBe` [ActionScrollTranscript (-5)]

      it "clears transcript and resets context token counters on 'c' in FocusTranscript" $ do
        let tool1 = TiToolCard (ToolCard "c1" "read_file" "{}" Pending False)
            s0 = baseState
              { tsFocus = FocusTranscript
              , tsTranscript = transcriptFromList [TiUser "hello", tool1]
              , tsSelectedToolIndex = 1
              , tsTranscriptScroll = 10
              , tsContextTokens = 1500
              , tsTokenUsage = Just (mkTokenUsage 100 200 300)
              }
            (s1, a1) = updateTui (EvUserKey (KeyChar 'c')) s0
        transcriptItems (tsTranscript s1) `shouldBe` []
        tsSelectedToolIndex s1 `shouldBe` 0
        tsTranscriptScroll s1 `shouldBe` 0
        tsContextTokens s1 `shouldBe` 0
        tsTokenUsage s1 `shouldBe` Nothing
        a1 `shouldBe` []

      it "does not clear transcript or context tokens on 'c' while the agent is busy" $ do
        let tool1 = TiToolCard (ToolCard "c1" "run_command" "sleep 8" Running False)
            usage = mkTokenUsage 100 200 300
            s0 = baseState
              { tsFocus = FocusTranscript
              , tsStatus = StatusRunningTool "run_command"
              , tsTranscript = transcriptFromList [TiUser "hello", tool1]
              , tsSelectedToolIndex = 1
              , tsTranscriptScroll = 10
              , tsContextTokens = 1500
              , tsTokenUsage = Just usage
              }
            (s1, actions) = updateTui (EvUserKey (KeyChar 'c')) s0
        tsTranscript s1 `shouldBe` tsTranscript s0
        tsSelectedToolIndex s1 `shouldBe` tsSelectedToolIndex s0
        tsTranscriptScroll s1 `shouldBe` tsTranscriptScroll s0
        tsContextTokens s1 `shouldBe` tsContextTokens s0
        tsTokenUsage s1 `shouldBe` tsTokenUsage s0
        actions `shouldBe` []

      it "quits on 'q' when FocusTranscript is active and agent is idle" $ do
        let s0 = baseState { tsFocus = FocusTranscript, tsStatus = StatusIdle }
            (s1, actions) = updateTui (EvUserKey (KeyChar 'q')) s0
        tsShouldQuit s1 `shouldBe` True
        actions `shouldBe` [ActionQuit]

      it "does not quit on 'q' when FocusTranscript is active but agent is busy" $ do
        let s0 = baseState { tsFocus = FocusTranscript, tsStatus = StatusThinking }
            (s1, actions) = updateTui (EvUserKey (KeyChar 'q')) s0
        tsShouldQuit s1 `shouldBe` False
        actions `shouldBe` []

      it "records final completion answer on EvDone" $ do
        let s1 = fst $ updateTui (EvHarness (EvDone "Task completed successfully.")) baseState
        tsStatus s1 `shouldBe` StatusFinished
        last (tsHistory s1) `shouldBe` DiAssistant "Task completed successfully."

      it "records error notice on EvError" $ do
        let s1 = fst $ updateTui (EvHarness (EvError "API timeout")) baseState
        tsStatus s1 `shouldBe` StatusError "API timeout"
        last (tsHistory s1) `shouldBe` DiNotice "Error: API timeout"

    describe "Multi-Turn Dialogue User Flow" $ do
      it "allows typing into input box after receiving assistant response to first user message" $ do
        let s0 = baseState { tsInputBuffer = "First question" }
            (s1, _) = updateTui (EvUserKey KeyEnter) s0
            s2 = fst $ updateTui (EvHarness (EvDone "First answer")) s1
        tsFocus s2 `shouldBe` FocusInput
        let (s3, _) = updateTui (EvUserKey (KeyChar 'a')) s2
        inputText s3 `shouldBe` "a"

      it "restores FocusInput on EvError so user can retry" $ do
        let s0 = baseState { tsInputBuffer = "Failing task" }
            (s1, _) = updateTui (EvUserKey KeyEnter) s0
            s2 = fst $ updateTui (EvHarness (EvError "Network failed")) s1
        tsFocus s2 `shouldBe` FocusInput

      it "accumulates full conversation history across multiple turns" $ do
        let s0 = baseState { tsInputBuffer = "First question" }
            (s1, _) = updateTui (EvUserKey KeyEnter) s0
            s2 = fst $ updateTui (EvHarness (EvDone "First answer")) s1
            (s3, _) = updateTui (EvUserKey (KeyChar 'M')) s2
            (s4, _) = updateTui (EvUserKey (KeyChar '2')) s3
            (s5, actions) = updateTui (EvUserKey KeyEnter) s4
        tsHistory s5 `shouldBe` [DiUser "First question", DiAssistant "First answer", DiUser "M2"]
        actions `shouldBe` [ActionRunAgent "M2"]

    describe "Viewport Scrolling Actions" $ do
      forM_ [ ("a completed run", EvHarness (EvDone "Finished"))
            , ("a failed run", EvHarness (EvError "Network failed"))
            , ("an interrupted run", EvUserKey KeyEsc)
            ] $ \(outcome, event) ->
        it ("clears only tool following when returning to input after " ++ outcome) $ do
          let initial = baseState { tsFocus = FocusTranscript, tsStatus = StatusThinking }
          forM_ [(FollowSelectedTool, BrowseHistory), (FollowTail, FollowTail), (BrowseHistory, BrowseHistory)] $ \(mode, expectedMode) -> do
            let (updated, _) = updateTui event (initial { tsTranscriptScrollMode = mode })
            tsFocus updated `shouldBe` FocusInput
            tsTranscriptScrollMode updated `shouldBe` expectedMode

      it "handles wheel and page scrolling in either focus" $ do
        forM_ [FocusInput, FocusTranscript] $ \area -> do
          let initial = baseState { tsFocus = area }
          forM_ [(KeyPageUp, -5), (KeyScrollUp, -2)] $ \(key, delta) -> do
            let (scrolled, actions) = updateTui (EvUserKey key) initial
            tsTranscriptScrollMode scrolled `shouldBe` BrowseHistory
            actions `shouldBe` [ActionScrollTranscript delta]
          forM_ [(KeyPageDown, 5), (KeyScrollDown, 2)] $ \(key, delta) -> do
            forM_ [FollowTail, BrowseHistory, FollowSelectedTool] $ \mode -> do
              let (scrolled, actions) = updateTui (EvUserKey key) (initial { tsTranscriptScrollMode = mode })
              tsTranscriptScrollMode scrolled `shouldBe` (if mode == FollowTail then FollowTail else BrowseHistory)
              actions `shouldBe` [ActionScrollTranscript delta]

      it "keeps incoming output from undoing a wheel scroll while editing a prompt" $ do
        let initial = baseState { tsInputBuffer = "my draft", tsStatus = StatusThinking }
            (scrolled, actions) = updateTui (EvUserKey KeyScrollUp) initial
            response = EvDone "New output"
            updated = handleAgentEvent response scrolled
        actions `shouldBe` [ActionScrollTranscript (-2)]
        tsFocus scrolled `shouldBe` FocusInput
        inputText scrolled `shouldBe` "my draft"
        shouldAutoScroll scrolled response `shouldBe` False
        shouldAutoScroll updated response `shouldBe` False

      it "does not force the selected tool card into view after wheel scrolling" $ do
        let card = ToolCard "c1" "read_file" "{}" Pending False
            initial = baseState
              { tsFocus = FocusTranscript
              , tsTranscript = transcriptFromList [ TiAssistant (T.unlines ("START_OF_TRANSCRIPT" : replicate 80 "older output"))
                  , TiToolCard card
                  ]
              }
            atBeginning st = any ("START_OF_TRANSCRIPT" `T.isInfixOf`) (renderTestRows st (100, 30))
        atBeginning initial `shouldBe` False
        forM_ [KeyScrollUp, KeyScrollDown] $ \key -> do
          let selected = initial { tsTranscriptScrollMode = FollowSelectedTool }
              (scrolled, _) = updateTui (EvUserKey key) selected
          atBeginning scrolled `shouldBe` True
          tsFocus scrolled `shouldBe` FocusTranscript
          tsSelectedToolIndex scrolled `shouldBe` 0

      it "resumes normal following after submitting a new prompt or clearing the transcript" $ do
        let (scrolled, _) = updateTui (EvUserKey KeyScrollUp) baseState
        forM_ ["next task", "/goal finish the task", "/clear"] $ \prompt -> do
          let (submitted, actions) = updateTui (EvSubmit prompt) scrolled
              started = case actions of
                [ActionSetGoal condition] -> fst (activateGoal 0 condition submitted)
                _ -> submitted
          tsTranscriptScrollMode started `shouldBe` FollowTail

      it "preserves the tail when focusing the transcript after a tool turn" $ do
        let card = ToolCard "c1" "read_file" "{}" Pending False
            initial = baseState
              { tsTranscript = transcriptFromList
                  [TiToolCard card, TiAssistant (T.unlines (replicate 80 "older output" ++ ["LATEST ANSWER"]))]
              }
        forM_ [KeyTab, KeyBackTab] $ \key -> do
          let (focused, actions) = updateTui (EvUserKey key) initial
              rows = renderTestRows focused (100, 30)
          tsFocus focused `shouldBe` FocusTranscript
          tsTranscriptScrollMode focused `shouldBe` FollowTail
          actions `shouldBe` []
          any ("LATEST ANSWER" `T.isInfixOf`) rows `shouldBe` True
          any ("read_file" `T.isInfixOf`) rows `shouldBe` False

      it "shows a new prompt and thinking indicator after an earlier tool turn" $ do
        let card = ToolCard "c1" "read_file" "{}" (Finished (ToolSuccess "ok")) False
            initial = baseState
              { tsTranscriptScrollMode = BrowseHistory
              , tsTranscript = transcriptFromList
                  [TiToolCard card, TiAssistant (T.unlines (replicate 80 "older output"))]
              , tsInputBuffer = "NEXT PROMPT"
              }
            (started, _) = updateTui (EvUserKey KeyEnter) initial
            rows = renderTestRows started (100, 30)
        any ("NEXT PROMPT" `T.isInfixOf`) rows `shouldBe` True
        any ("Thinking..." `T.isInfixOf`) rows `shouldBe` True
        any ("read_file" `T.isInfixOf`) rows `shouldBe` False

      it "reveals the selected tool again when keyboard navigation resumes" $ do
        let card = ToolCard "c1" "read_file" "{}" Pending False
            initial = baseState
              { tsFocus = FocusTranscript
              , tsTranscript = transcriptFromList [TiAssistant (T.unlines (replicate 80 "older output")), TiToolCard card]
              }
            (scrolled, _) = updateTui (EvUserKey KeyScrollUp) initial
        forM_ [KeyUp, KeyDown, KeyEnter, KeyChar ' '] $ \key -> do
          let (selected, _) = updateTui (EvUserKey key) scrolled
          tsTranscriptScrollMode selected `shouldBe` FollowSelectedTool
          any ("read_file" `T.isInfixOf`) (renderTestRows selected (100, 30)) `shouldBe` True
          forM_ [KeyTab, KeyBackTab] $ \tabKey -> do
            let (unfocused, _) = updateTui (EvUserKey tabKey) selected
                (refocused, _) = updateTui (EvUserKey tabKey) unfocused
            tsFocus unfocused `shouldBe` FocusInput
            tsTranscriptScrollMode unfocused `shouldBe` BrowseHistory
            tsFocus refocused `shouldBe` FocusTranscript
            tsTranscriptScrollMode refocused `shouldBe` BrowseHistory

    describe "resolveTranscriptScroll" $ do
      let resolve mode viewport delta initial =
            let key = if delta < 0 then KeyScrollUp else KeyScrollDown
                (scrolled, _) = updateTui (EvUserKey key) (initial { tsTranscriptScrollMode = mode })
                (resolved, effect) = resolveTranscriptScroll (Just viewport) delta mode scrolled
            in (tsTranscriptScrollMode resolved, effect)
          overflowing = baseState { tsTranscript = transcriptFromList (replicate 110 (TiUser "message")) }

      it "scrolls up from the tail into history when rows are above the viewport" $ do
        resolve FollowTail (TranscriptViewport 30 20 50 True) (-2) baseState
          `shouldBe` (BrowseHistory, Just (ScrollByRows (-2)))

      it "keeps following the tail when scrolling up from the top of a transcript that fits" $ do
        resolve FollowTail (TranscriptViewport 0 20 10 True) (-2) baseState
          `shouldBe` (FollowTail, Nothing)

      it "keeps scrolling in history when a window ends before the live tail" $ do
        resolve BrowseHistory (TranscriptViewport 28 20 50 False) 2 overflowing
          `shouldBe` (BrowseHistory, Just (ScrollByRows 2))

      it "keeps following the tail when scrolling down at the end" $ do
        resolve FollowTail (TranscriptViewport 30 20 50 True) 2 baseState
          `shouldBe` (FollowTail, Nothing)

      it "resumes following at the bottom after inspecting a tool in a long transcript" $ do
        let card = ToolCard "c1" "read_file" "{}" Pending False
            messages = replicate 55 (TiUser "message")
            initial = baseState
              { tsFocus = FocusTranscript
              , tsTranscript = transcriptFromList (messages ++ [TiToolCard card] ++ messages)
              }
        resolve FollowSelectedTool (TranscriptViewport 278 20 300 True) 2 initial
          `shouldBe` (FollowTail, Just ScrollToEnd)

      it "follows the tail again when scrolling down reaches or passes the end of history" $ do
        forM_ [28, 29] $ \top ->
          resolve BrowseHistory (TranscriptViewport top 20 50 True) 2 baseState
            `shouldBe` (FollowTail, Just ScrollToEnd)

      it "keeps browsing when scrolling down stays above the end of history" $ do
        resolve BrowseHistory (TranscriptViewport 25 20 50 True) 2 baseState
          `shouldBe` (BrowseHistory, Just (ScrollByRows 2))

    describe "Headless Render Tests" $ do
      it "renders user text, assistant text and tool cards with strictly increasing row indices in transcript order" $ do
        let card = ToolCard "call-1" "read_file" "{\"path\":\"foo.txt\"}" (Finished (ToolSuccess "file contents")) False
            st = baseState
              { tsTranscript = transcriptFromList [ TiUser "Show me foo.txt"
                  , TiAssistant "Here is the file"
                  , TiToolCard card
                  ]
              }
            rows = renderTestRows st (100, 30)
            findRow needle = case [idx | (idx, r) <- zip [0 :: Int ..] rows, needle `T.isInfixOf` r] of
              (i:_) -> Just i
              []    -> Nothing
        let mUserRow = findRow "Show me foo.txt"
            mAsstRow = findRow "Here is the file"
            mToolRow = findRow "read_file"
        case (mUserRow, mAsstRow, mToolRow) of
          (Just userRow, Just asstRow, Just toolRow) -> do
            userRow `shouldSatisfy` (< asstRow)
            asstRow `shouldSatisfy` (< toolRow)
          _ -> expectationFailure "Expected user, assistant, and tool card rows in order"

      it "shows output when tool card is expanded and only summary when collapsed" $ do
        let cardCollapsed = ToolCard "c1" "read_file" "{\"path\":\"a\"}" (Finished (ToolSuccess "SECRET_PAYLOAD_12345")) False
            cardExpanded  = ToolCard "c1" "read_file" "{\"path\":\"a\"}" (Finished (ToolSuccess "SECRET_PAYLOAD_12345")) True
            stCollapsed = baseState { tsTranscript = transcriptFromList [TiToolCard cardCollapsed] }
            stExpanded  = baseState { tsTranscript = transcriptFromList [TiToolCard cardExpanded] }
            rowsCollapsed = renderTestRows stCollapsed (100, 30)
            rowsExpanded  = renderTestRows stExpanded (100, 30)
        any ("✓ success" `T.isInfixOf`) rowsCollapsed `shouldBe` True
        any ("SECRET_PAYLOAD_12345" `T.isInfixOf`) rowsCollapsed `shouldBe` False
        any ("SECRET_PAYLOAD_12345" `T.isInfixOf`) rowsExpanded `shouldBe` True

    describe "Vty to UserKey Event Conversion" $ do
      it "maps terminal caret navigation keys" $
        forM_ [(Vty.KLeft, KeyLeft), (Vty.KRight, KeyRight), (Vty.KHome, KeyHome), (Vty.KEnd, KeyEnd)] $ \(vtyKey, userKey) ->
          vtyToUserKey (Vty.EvKey vtyKey []) `shouldBe` Just userKey

      it "maps Option arrows and the macOS terminal word shortcuts" $
        forM_ [Vty.MMeta, Vty.MAlt] $ \modifier ->
          forM_ [(Vty.KLeft, KeyWordLeft), (Vty.KChar 'b', KeyWordLeft), (Vty.KRight, KeyWordRight), (Vty.KChar 'f', KeyWordRight)] $ \(key, expected) ->
            vtyToUserKey (Vty.EvKey key [modifier]) `shouldBe` Just expected

      it "maps Option+Backspace while preserving plain Backspace" $ do
        forM_ [Vty.MMeta, Vty.MAlt] $ \modifier ->
          vtyToUserKey (Vty.EvKey Vty.KBS [modifier]) `shouldBe` Just KeyWordBackspace
        vtyToUserKey (Vty.EvKey Vty.KBS []) `shouldBe` Just KeyBackspace

      it "scrolls on Brick mouse events over a viewport in either focus mode" $ do
        forM_ [FocusInput, FocusTranscript] $ \focusArea ->
          forM_ [(Vty.BScrollUp, -2), (Vty.BScrollDown, 2)] $ \(button, delta) -> do
            let event = MouseDown VpTranscript button [] (Location (8, 67))
                initial = baseState { tsFocus = focusArea, tsInputBuffer = "my draft", tsMouseReporting = True }
            case brickToUserKey initial event of
              Nothing -> expectationFailure "Brick wheel event was dropped"
              Just key -> do
                let (scrolled, actions) = updateTui (EvUserKey key) initial
                actions `shouldBe` [ActionScrollTranscript delta]
                tsFocus scrolled `shouldBe` focusArea
                inputText scrolled `shouldBe` "my draft"

      it "preserves a recalled prompt, its caret and the saved draft across both wheel directions" $ do
        let start = baseState { tsPromptHistory = Seq.singleton "past", tsInputBuffer = "draft", tsMouseReporting = True }
            recalled = pressKeys start [KeyLeft, KeyUp, KeyLeft]
            scroll state button = case brickToUserKey state (MouseDown VpTranscript button [] (Location (0, 0))) of
              Nothing -> expectationFailure "lost wheel at viewport origin" >> pure state
              Just key -> pure (pressKeys state [key])
        up <- scroll recalled Vty.BScrollUp
        down <- scroll up Vty.BScrollDown
        forM_ [up, down] $ \state -> do
          tsPromptHistoryIndex state `shouldBe` Just 0
          inputText (pressKeys state [KeyChar '!']) `shouldBe` "pas!t"
          inputText (pressKeys state [KeyDown, KeyChar '!']) `shouldBe` "draf!t"

      it "ignores off-transcript wheel reports, releases, other buttons and disabled reporting" $ do
        let enabled = baseState { tsMouseReporting = True }
            loc = Location (2, 3)
            down name button = MouseDown name button [] loc
        forM_ [Vty.BScrollUp, Vty.BScrollDown] $ \button -> do
          forM_ [VpInput, LatestButton, VpHelp, VpApproval 1, ModelSearch] $ \name ->
            brickToUserKey enabled (down name button) `shouldBe` Nothing
          brickToUserKey enabled (VtyEvent (Vty.EvMouseDown 1 1 button [])) `shouldBe` Nothing
          brickToUserKey enabled (MouseUp VpTranscript (Just button) loc) `shouldBe` Nothing
          brickToUserKey baseState (down VpTranscript button) `shouldBe` Nothing
        forM_ [Vty.BLeft, Vty.BMiddle, Vty.BRight, Vty.BScrollLeft, Vty.BScrollRight] $ \button ->
          brickToUserKey enabled (down VpTranscript button) `shouldBe` Nothing

      it "keeps modal wheel scrolling out of the transcript" $ do
        let help = baseState { tsMouseReporting = True, tsShowHelp = True }
            events = [ MouseDown name Vty.BScrollDown [] (Location (1, 1)) | name <- [VpHelp, VpTranscript] ]
        forM_ (VtyEvent (Vty.EvMouseDown 1 1 Vty.BScrollDown []) : events) $ \event ->
          fmap (snd . flip updateTui help . EvUserKey) (brickToUserKey help event) `shouldBe` Just [ActionScrollHelp 3]

      it "routes raw and tagged reports to the approval or picker, never the transcript" $ do
        let enabled = baseState { tsMouseReporting = True }
            approval = enabled { tsPendingAsk = Just (PermissionPrompt 7 "run_command" "{}" "approval") }
            picker = enabled { tsPicker = Just (PickEffort 0), tsEffortChoices = [EffortLow] }
            raw = VtyEvent (Vty.EvMouseDown 1 1 Vty.BScrollDown [])
            over name = MouseDown name Vty.BScrollDown [] (Location (1, 1))
            route state event = fmap (flip updateTui state . EvUserKey) (brickToUserKey state event)
        forM_ [raw, over (VpApproval 7), over VpTranscript] $ \event ->
          route approval event `shouldBe` Just (approval, [ActionScrollPermission 7 3])
        forM_ [raw, over VpTranscript] $ \event ->
          route picker event `shouldBe` Just (picker { tsPicker = Just (PickEffort 1) }, [])

      it "converts mouse scroll wheel up to KeyScrollUp" $ do
        vtyToUserKey (Vty.EvMouseDown 10 10 Vty.BScrollUp []) `shouldBe` Just KeyScrollUp

      it "converts mouse scroll wheel down to KeyScrollDown" $ do
        vtyToUserKey (Vty.EvMouseDown 10 10 Vty.BScrollDown []) `shouldBe` Just KeyScrollDown

      it "converts Shift+Tab variations to KeyBackTab" $ do
        vtyToUserKey (Vty.EvKey (Vty.KChar '\t') [Vty.MShift]) `shouldBe` Just KeyBackTab
        vtyToUserKey (Vty.EvKey Vty.KBackTab [Vty.MShift]) `shouldBe` Just KeyBackTab

    describe "Prompt History Navigation (Up/Down in FocusInput)" $ do
      it "recalls at the end and restores the draft's caret when browsing finishes" $ do
        let start = baseState { tsPromptHistory = Seq.fromList ["old", "latest"], tsInputBuffer = "draft" }
            recalled = pressKeys start [KeyLeft, KeyUp, KeyUp, KeyDown]
            restored = pressKeys recalled [KeyHome, KeyDown, KeyChar '!']
        inputText (pressKeys recalled [KeyChar '!']) `shouldBe` "latest!"
        inputText restored `shouldBe` "draf!t"

      it "recalls the previous prompt on KeyUp" $ do
        let s0 = baseState { tsPromptHistory = Seq.fromList ["prompt 1", "prompt 2"] }
            (s1, _) = updateTui (EvUserKey KeyUp) s0
        inputText s1 `shouldBe` "prompt 2"
        tsPromptHistoryIndex s1 `shouldBe` Just 1

      it "recalls earlier prompts on subsequent KeyUps" $ do
        let s0 = baseState { tsPromptHistory = Seq.fromList ["prompt 1", "prompt 2", "prompt 3"] }
            (s1, _) = updateTui (EvUserKey KeyUp) s0
            (s2, _) = updateTui (EvUserKey KeyUp) s1
        inputText s2 `shouldBe` "prompt 2"
        tsPromptHistoryIndex s2 `shouldBe` Just 1
        let (s3, _) = updateTui (EvUserKey KeyUp) s2
        inputText s3 `shouldBe` "prompt 1"
        tsPromptHistoryIndex s3 `shouldBe` Just 0

      it "stops at the oldest prompt on repeated KeyUps" $ do
        let s0 = baseState { tsPromptHistory = Seq.fromList ["prompt 1", "prompt 2"] }
            (s1, _) = updateTui (EvUserKey KeyUp) s0
            (s2, _) = updateTui (EvUserKey KeyUp) s1
            (s3, _) = updateTui (EvUserKey KeyUp) s2
        inputText s3 `shouldBe` "prompt 1"
        tsPromptHistoryIndex s3 `shouldBe` Just 0

      it "moves forward in history with KeyDown and restores draft buffer" $ do
        let s0 = baseState
              { tsPromptHistory = Seq.fromList ["prompt 1", "prompt 2"]
              , tsInputBuffer   = "my pending draft"
              }
            (s1, _) = updateTui (EvUserKey KeyUp) s0
        inputText s1 `shouldBe` "prompt 2"
        tsPromptDraft s1 `shouldBe` "my pending draft"

        let (s2, _) = updateTui (EvUserKey KeyUp) s1
        inputText s2 `shouldBe` "prompt 1"

        let (s3, _) = updateTui (EvUserKey KeyDown) s2
        inputText s3 `shouldBe` "prompt 2"

        let (s4, _) = updateTui (EvUserKey KeyDown) s3
        inputText s4 `shouldBe` "my pending draft"
        tsPromptHistoryIndex s4 `shouldBe` Nothing

      it "leaves history browse mode when the recalled prompt is edited" $ do
        let s0 = baseState { tsPromptHistory = Seq.fromList ["alpha", "beta"], tsInputBuffer = "draft" }
            (s1, _) = updateTui (EvUserKey KeyUp) s0
            (s2, _) = updateTui (EvUserKey (KeyChar 'x')) s1
            (s3, _) = updateTui (EvUserKey KeyDown) s2
        inputText s2 `shouldBe` "betax"
        tsPromptHistoryIndex s2 `shouldBe` Nothing
        inputText s3 `shouldBe` "betax"

      it "accepting Tab completion after Up leaves history browse mode" $ do
        let s0 = baseState { tsPromptHistory = Seq.fromList ["alpha", "/cle"], tsInputBuffer = "draft" }
            (s1, _) = updateTui (EvUserKey KeyUp) s0
            (s2, _) = updateTui (EvUserKey KeyTab) s1
        inputText s1 `shouldBe` "/cle"
        tsPromptHistoryIndex s1 `shouldBe` Just 1
        inputText s2 `shouldBe` "/clear"
        tsPromptHistoryIndex s2 `shouldBe` Nothing
        tsFocus s2 `shouldBe` FocusInput

      it "appends submitted prompt to tsPromptHistory on Enter and resets index" $ do
        let s0 = baseState { tsInputBuffer = "first query" }
            (s1, _) = updateTui (EvUserKey KeyEnter) s0
        tsPromptHistory s1 `shouldBe` Seq.singleton "first query"
        tsPromptHistoryIndex s1 `shouldBe` Nothing

        let s2 = fst (updateTui (EvHarness (EvDone "answer")) s1)
            s3 = s2 { tsInputBuffer = "second query" }
            (s4, _) = updateTui (EvUserKey KeyEnter) s3
        tsPromptHistory s4 `shouldBe` Seq.fromList ["first query", "second query"]
        tsPromptHistoryIndex s4 `shouldBe` Nothing

    describe "Context Window and Session Token Usage Tracking" $ do
      it "initializes context tokens to 0, token usage to Nothing, and session tokens to 0" $ do
        tsContextTokens baseState `shouldBe` 0
        tsTokenUsage baseState `shouldBe` Nothing
        tsDisplayedSessionTokens baseState `shouldBe` initialSessionTokenUsage
        tsUsageStatus baseState `shouldBe` UsageVerified

      it "updates context tokens and session tokens on EvLLMResponse" $ do
        let usage = mkTokenUsage 120 30 150
            (s1, _) = updateTui (EvHarness (EvLLMResponse (Just "Hello") [] (Just usage))) baseState
        tsContextTokens s1 `shouldBe` 150
        tsTokenUsage s1 `shouldBe` Just usage
        stuTotalTokens (tsDisplayedSessionTokens s1) `shouldBe` 150
        stuPromptTokens (tsDisplayedSessionTokens s1) `shouldBe` 120
        stuCompletionTokens (tsDisplayedSessionTokens s1) `shouldBe` 30
        tsUsageStatus s1 `shouldBe` UsageVerified

      it "accumulates session tokens while context tokens tracks latest turn" $ do
        let usage1 = mkTokenUsage 120 30 150
            usage2 = mkTokenUsage 200 45 245
            (s1, _) = updateTui (EvHarness (EvLLMResponse Nothing [] (Just usage1))) baseState
            (s2, _) = updateTui (EvHarness (EvLLMResponse (Just "Done") [] (Just usage2))) s1
        tsContextTokens s2 `shouldBe` 245
        tsTokenUsage s2 `shouldBe` Just usage2
        stuTotalTokens (tsDisplayedSessionTokens s2) `shouldBe` 395
        stuPromptTokens (tsDisplayedSessionTokens s2) `shouldBe` 320
        stuCompletionTokens (tsDisplayedSessionTokens s2) `shouldBe` 75

      it "accumulates prompt cache metrics and monetary cost across turns" $ do
        let usage1 = TokenUsage 100 20 120 80 (Just 0.0015)
            usage2 = TokenUsage 200 30 230 150 (Just 0.0025)
            (s1, _) = updateTui (EvHarness (EvLLMResponse Nothing [] (Just usage1))) baseState
            (s2, _) = updateTui (EvHarness (EvLLMResponse (Just "Done") [] (Just usage2))) s1
        stuCachedTokens (tsDisplayedSessionTokens s2) `shouldBe` 230
        case stuTotalCost (tsDisplayedSessionTokens s2) of
          Just c  -> c `shouldSatisfy` (\v -> abs (v - 0.0040) < 0.00001)
          Nothing -> expectationFailure "Expected cumulative total cost to be present"

      it "marks UsageMissing when EvLLMResponse arrives without usage, preserving context count" $ do
        let usage = mkTokenUsage 120 30 150
            (s1, _) = updateTui (EvHarness (EvLLMResponse (Just "Hello") [] (Just usage))) baseState
            (s2, _) = updateTui (EvHarness (EvLLMResponse (Just "Follow-up") [] Nothing)) s1
        tsContextTokens s2 `shouldBe` 150
        tsUsageStatus s2 `shouldBe` UsageMissing

      it "accumulates goal evaluation tokens into session tokens without polluting context tokens" $ do
        let usage1 = mkTokenUsage 120 30 150
            evalUsage = mkTokenUsage 500 50 550
            (s1, _) = updateTui (EvHarness (EvLLMResponse (Just "Task done") [] (Just usage1))) baseState
            (s2, _) = updateTui (EvHarness (EvGoalEvaluationUsage evalUsage)) s1
        tsContextTokens s2 `shouldBe` 150
        stuTotalTokens (tsDisplayedSessionTokens s2) `shouldBe` 700
        stuEvaluationTokens (tsDisplayedSessionTokens s2) `shouldBe` 550

      it "resets context tokens to 0 when history is cleared with 'c' while preserving session totals" $ do
        let usage = mkTokenUsage 120 30 150
            (s1, _) = updateTui (EvHarness (EvLLMResponse (Just "Hello") [] (Just usage))) baseState
            s2 = s1 { tsFocus = FocusHistory }
            (s3, _) = updateTui (EvUserKey (KeyChar 'c')) s2
        tsContextTokens s3 `shouldBe` 0
        tsTokenUsage s3 `shouldBe` Nothing
        stuTotalTokens (tsDisplayedSessionTokens s3) `shouldBe` 150

      it "resets context tokens to 0 on /clear while preserving session totals" $ do
        let usage = mkTokenUsage 120 30 150
            (s1, _) = updateTui (EvHarness (EvLLMResponse (Just "Hello") [] (Just usage))) baseState
            (s2, _) = updateTui (EvSubmit "/clear") s1
        tsContextTokens s2 `shouldBe` 0
        tsTokenUsage s2 `shouldBe` Nothing
        stuTotalTokens (tsDisplayedSessionTokens s2) `shouldBe` 150

      it "resets session tokens to 0 on /cost reset" $ do
        let usage = mkTokenUsage 120 30 150
            (s1, _) = updateTui (EvHarness (EvLLMResponse (Just "Hello") [] (Just usage))) baseState
            (s2, _) = updateTui (EvSubmit "/cost reset") s1
        stuTotalTokens (tsDisplayedSessionTokens s2) `shouldBe` 0

      it "generates an informative breakdown with context, session, and capacity on /cost" $ do
        let usage = TokenUsage 120 30 150 50 (Just 0.0012)
            (s1, _) = updateTui (EvHarness (EvLLMResponse (Just "Hello") [] (Just usage))) baseState
            (s2, _) = updateTui (EvSubmit "/cost") s1
        let notices = [ m | DiNotice m <- tsHistory s2 ]
        notices `shouldSatisfy` (\l -> any ("Tokens: 150 in context window" `T.isInfixOf`) l)
        notices `shouldSatisfy` (\l -> any (", $0.0012) —" `T.isInfixOf`) l)
        notices `shouldSatisfy` (\l -> any ("Session Cumulative: 150 tokens" `T.isInfixOf`) l)
        notices `shouldSatisfy` (\l -> any ("Reported API Cost: $0.0012" `T.isInfixOf`) l)

      it "reports cost as not reported when endpoint omits cost, without estimating" $ do
        let usage = TokenUsage 120 30 150 50 Nothing
            (s1, _) = updateTui (EvHarness (EvLLMResponse (Just "Hello") [] (Just usage))) baseState
            (s2, _) = updateTui (EvSubmit "/cost") s1
        let notices = [ m | DiNotice m <- tsHistory s2 ]
        notices `shouldSatisfy` (\l -> any ("API Cost: not reported by the endpoint (no estimate is made)" `T.isInfixOf`) l)
        notices `shouldNotSatisfy` (\l -> any ("Estimated Cost" `T.isInfixOf`) l)

    describe "formatCompactLimit" $ do
      it "formats zero and small numbers directly" $ do
        formatCompactLimit 0 `shouldBe` "0"
        formatCompactLimit 500 `shouldBe` "500"

      it "formats thousands with k" $ do
        formatCompactLimit 8400 `shouldBe` "8.4k"
        formatCompactLimit 128000 `shouldBe` "128k"
        formatCompactLimit 200000 `shouldBe` "200k"

      it "formats millions with M" $ do
        formatCompactLimit 1000000 `shouldBe` "1M"
        formatCompactLimit 1500000 `shouldBe` "1.5M"

    describe "modelContextLimit and contextSaturationPercent" $ do
      let sampleLimits = Map.fromList
            [ ("openai/gpt-5.6-luna", 1050000)
            , ("~anthropic/claude-sonnet-latest", 1000000)
            , ("openai/gpt-4o", 128000)
            , ("~google/gemini-flash-latest", 1000000)
            ]

      it "resolves context limits for known models and aliases from metadata" $ do
        modelContextLimit sampleLimits "openai/gpt-5.6-luna" `shouldBe` Just 1050000
        modelContextLimit sampleLimits "~anthropic/claude-sonnet-latest" `shouldBe` Just 1000000
        -- alias resolution: without tilde finds tilde alias and vice versa
        modelContextLimit sampleLimits "anthropic/claude-sonnet-latest" `shouldBe` Just 1000000
        modelContextLimit sampleLimits "~openai/gpt-5.6-luna" `shouldBe` Just 1050000
        -- case-insensitivity
        modelContextLimit sampleLimits "OPENAI/GPT-5.6-LUNA" `shouldBe` Just 1050000

      it "returns Nothing for unknown models or empty metadata" $ do
        modelContextLimit sampleLimits "unknown-custom-model" `shouldBe` Nothing
        modelContextLimit Map.empty "openai/gpt-5.6-luna" `shouldBe` Nothing

      it "calculates context saturation percentage accurately with known limit" $ do
        contextSaturationPercent 160000 200000 `shouldBe` 80
        contextSaturationPercent 115200 128000 `shouldBe` 90

      it "clamps context saturation percentage strictly between 0 and 100" $ do
        contextSaturationPercent 300000 200000 `shouldBe` 100
        contextSaturationPercent (-50) 128000 `shouldBe` 0
        contextSaturationPercent 50 0 `shouldBe` 0

      forM_ [ (Just 128000, 64000, "64k/128k (50%)", "64,000/128,000 capacity (50%)")
            , (Just 128000, 115200, "115.2k/128k (90%)", "115,200/128,000 capacity (90%)")
            , (Just 128000, 140000, "140k/128k (100%)", "140,000/128,000 capacity (100%)")
            , (Nothing, 64000, "64k/1.0M (6%)", "64,000/1,048,576 capacity (6%)")
            ] $ \(limit, tokens, header, capacity) ->
        it ("renders matching header and /cost budgets: " ++ T.unpack header) $ do
          let state = baseState
                { tsModelLimits = Map.singleton (tsModelName baseState) 1048576
                , tsAutoCompactLimit = limit
                , tsContextTokens = tokens
                }
              (report, _) = updateTui (EvSubmit "/cost") state
          take 2 (renderTestRows state (120, 24)) `shouldSatisfy` any (T.isInfixOf ("ctx: " <> header))
          [m | DiNotice m <- tsHistory report] `shouldSatisfy` any (T.isInfixOf capacity)

      it "displays unknown context limit and no fabricated saturation percentage when metadata is absent" $ do
        let s0 = baseState { tsContextTokens = 150, tsModelLimits = Map.empty }
            (s1, _) = updateTui (EvSubmit "/cost") s0
        let notices = [ m | DiNotice m <- tsHistory s1 ]
        notices `shouldSatisfy` (\l -> any ("150/? capacity" `T.isInfixOf`) l)
        notices `shouldNotSatisfy` (\l -> any ("(0%)" `T.isInfixOf`) l)

      it "displays authoritative context limit when model metadata is present" $ do
        let s0 = baseState
              { tsModelName = "openai/gpt-5.6-luna"
              , tsContextTokens = 210000
              , tsModelLimits = sampleLimits
              }
            (s1, _) = updateTui (EvSubmit "/cost") s0
        let notices = [ m | DiNotice m <- tsHistory s1 ]
        notices `shouldSatisfy` (\l -> any ("210,000/1,050,000 capacity (20%)" `T.isInfixOf`) l)

    describe "OpenRouter /models metadata and caching" $ do
      it "extracts /models endpoint for OpenRouter connections" $ do
        let conn = openRouterConnection "test-key"
        openRouterModelsEndpoint conn `shouldBe` Just "https://openrouter.ai/api/v1/models"

      it "returns Nothing for openai-compatible connections" $ do
        case mkInferenceConnection InterfaceOpenAICompatible "http://localhost:8080/v1" Nothing of
          Right compatConn -> openRouterModelsEndpoint compatConn `shouldBe` Nothing
          Left err -> expectationFailure err

      it "parses OpenRouter /models response carrying context_length and aliases" $ do
        let jsonPayload = "{\"data\":[{\"id\":\"openai/gpt-5.6-luna\",\"context_length\":1050000},{\"id\":\"~anthropic/claude-sonnet-latest\",\"context_length\":1000000}]}"
        case parseOpenRouterModels jsonPayload of
          Right limits -> do
            Map.lookup "openai/gpt-5.6-luna" limits `shouldBe` Just 1050000
            Map.lookup "~anthropic/claude-sonnet-latest" limits `shouldBe` Just 1000000
          Left err -> expectationFailure err

      it "persists and restores model limits cache on disk" $ do
        let tmpCache = "dist-newstyle/test-models-cache/cache.json"
        let limits = Map.fromList [("test/model", 500000)]
        saveOpenRouterModelsCache tmpCache limits
        loaded <- loadOpenRouterModelsCache tmpCache
        loaded `shouldBe` Just limits


    describe "formatTokens" $ do
      it "formats small counts without commas" $ do
        formatTokens 0 `shouldBe` "0"
        formatTokens 42 `shouldBe` "42"
        formatTokens 999 `shouldBe` "999"

      it "formats thousands and larger counts with commas" $ do
        formatTokens 1000 `shouldBe` "1,000"
        formatTokens 1520 `shouldBe` "1,520"
        formatTokens 128450 `shouldBe` "128,450"

      it "does not overflow on minBound (abs minBound == minBound in Int)" $ do
        formatTokens (minBound :: Int) `shouldBe` "-9,223,372,036,854,775,808"

      it "formats small negative counts" $ do
        formatTokens (-5) `shouldBe` "-5"
        formatTokens (-1500) `shouldBe` "-1,500"

    describe "formatToolTarget" $ do
      it "extracts clean targets for canonical snake_case tool names" $ do
        formatToolTarget "run_command" "{\"command\":\"npm test\"}" `shouldBe` "npm test"
        formatToolTarget "replace_file_content" "{\"path\":\"src/Main.hs\"}" `shouldBe` "src/Main.hs"
        formatToolTarget "find_files" "{\"pattern\":\"*.hs\"}" `shouldBe` "*.hs"
        formatToolTarget "grep_search" "{\"query\":\"TODO\"}" `shouldBe` "TODO"
        formatToolTarget "list_dir" "{\"path\":\"src\"}" `shouldBe` "src"
        formatToolTarget "read_file" "{\"path\":\"README.md\"}" `shouldBe` "README.md"
        formatToolTarget "write_file" "{\"path\":\"TODO.md\"}" `shouldBe` "TODO.md"

      it "extracts clean targets for alias tool names (Issue #71)" $ do
        formatToolTarget "Bash" "{\"command\":\"npm test\"}" `shouldBe` "npm test"
        formatToolTarget "bash" "{\"command\":\"make check\"}" `shouldBe` "make check"
        formatToolTarget "Edit" "{\"path\":\"src/Main.hs\"}" `shouldBe` "src/Main.hs"
        formatToolTarget "edit" "{\"path\":\"app/Main.hs\"}" `shouldBe` "app/Main.hs"
        formatToolTarget "Glob" "{\"pattern\":\"*.hs\"}" `shouldBe` "*.hs"
        formatToolTarget "glob" "{\"pattern\":\"**/*.json\"}" `shouldBe` "**/*.json"
        formatToolTarget "Grep" "{\"query\":\"TODO\"}" `shouldBe` "TODO"
        formatToolTarget "grep" "{\"pattern\":\"TODO\"}" `shouldBe` "TODO"
        formatToolTarget "ListDir" "{\"path\":\"src\"}" `shouldBe` "src"

      it "uses resolved command and web capability targets" $ do
        formatToolTarget "Bash" "{\"command\":\"npm test\",\"timeout\":30}" `shouldBe` "npm test"
        formatToolTarget "web_fetch" "{\"url\":\"https://example.com/docs\"}" `shouldBe` "https://example.com/docs"
        formatToolTarget "websearch" "{\"query\":\"Haskell tool registry\"}" `shouldBe` "Haskell tool registry"

      it "still truncates raw args for unknown tool names" $ do
        formatToolTarget "browser" "{\"url\":\"https://example.com/page\"}"
          `shouldBe` "{\"url\":\"https://example.com/pa..."

      it "handles non-object or malformed args by returning raw text" $ do
        formatToolTarget "Bash" "not json" `shouldBe` "not json"
        formatToolTarget "bash" "[1,2,3]" `shouldBe` "[1,2,3]"

    describe "renderMaxTurns" $ do
      it "shows the infinity sign when turns are unlimited (Nothing)" $ do
        renderMaxTurns Nothing `shouldBe` "∞"

      it "shows the numeric limit when turns are capped" $ do
        renderMaxTurns (Just 10) `shouldBe` "10"
        renderMaxTurns (Just 42) `shouldBe` "42"

      it "renders the full header turn display as 0/∞ for the unlimited default" $ do
        let unlimitedState = initialTuiState "m" Nothing
            headerTurnText = T.pack (show (tsCurrentTurn unlimitedState)) <> "/" <> renderMaxTurns (tsMaxTurns unlimitedState)
        headerTurnText `shouldBe` "0/∞"

    describe "Local Slash Commands and Skill Invocations" $ do
      forM_ ["/clear", "/new"] $ \command -> do
        it ("empties dialogue history without running the agent for " <> T.unpack command) $ do
          let s0 = baseState
                { tsTranscript = transcriptFromList [DiUser "Hello"]
                , tsConversation = [SystemMsg "system", UserMsg "Hello"]
                , tsInputBuffer = promptBuffer command
                }
              (s1, actions) = updateTui (EvUserKey KeyEnter) s0
          transcriptItems (tsTranscript s1) `shouldBe` []
          tsConversation s1 `shouldBe` []
          inputText s1 `shouldBe` ""
          actions `shouldBe` []

        it ("cancels a running turn for " <> T.unpack command) $ do
          let s0 = baseState { tsStatus = StatusThinking, tsTranscript = transcriptFromList [DiUser "Hello"], tsInputBuffer = promptBuffer command }
              (s1, actions) = updateTui (EvUserKey KeyEnter) s0
          transcriptItems (tsTranscript s1) `shouldBe` []
          inputText s1 `shouldBe` ""
          tsStatus s1 `shouldBe` StatusIdle
          actions `shouldBe` [ActionCancelAgent]

      it "drops stale EvDone after /clear while busy" $ do
        let s0 = baseState { tsStatus = StatusThinking, tsTranscript = transcriptFromList [DiUser "Hello"], tsInputBuffer = "/clear" }
            (s1, _) = updateTui (EvUserKey KeyEnter) s0
            (s2, _) = updateTui (EvHarness (EvDone "stale answer")) s1
        transcriptItems (tsTranscript s2) `shouldBe` []

      it "drops stale EvToolCall after /clear while busy" $ do
        let s0 = baseState { tsStatus = StatusThinking, tsTranscript = transcriptFromList [DiUser "Hello"], tsInputBuffer = "/clear" }
            (s1, _) = updateTui (EvUserKey KeyEnter) s0
            (s2, _) = updateTui (EvHarness (EvToolCall "read_file" "{}")) s1
        tsTools s2 `shouldBe` []

      it "drops stale EvError after /clear while busy" $ do
        let s0 = baseState { tsStatus = StatusThinking, tsTranscript = transcriptFromList [DiUser "Hello"], tsInputBuffer = "/clear" }
            (s1, _) = updateTui (EvUserKey KeyEnter) s0
            (s2, _) = updateTui (EvHarness (EvError "stale error")) s1
        transcriptItems (tsTranscript s2) `shouldBe` []

      it "drops stale canonical conversation updates after /clear while busy" $ do
        let s0 = baseState
              { tsStatus = StatusThinking
              , tsTranscript = transcriptFromList [DiUser "Hello"]
              , tsConversation = [SystemMsg "system", UserMsg "Hello"]
              , tsInputBuffer = "/clear"
              }
            (s1, _) = updateTui (EvUserKey KeyEnter) s0
            (s2, _) = updateTui (EvConversation [SystemMsg "system", UserMsg "stale"]) s1
        tsConversation s2 `shouldBe` []

      it "resets tsCancelRequested when user submits a new prompt" $ do
        let s0 = baseState { tsStatus = StatusThinking, tsTranscript = transcriptFromList [DiUser "Hello"], tsInputBuffer = "/clear" }
            (s1, _) = updateTui (EvUserKey KeyEnter) s0
            s2 = s1 { tsInputBuffer = "new question" }
            (s3, _) = updateTui (EvUserKey KeyEnter) s2
        tsCancelRequested s3 `shouldBe` False
        transcriptItems (tsTranscript s3) `shouldBe` [DiUser "new question"]

      it "handles /help locally by toggling help dialog without running agent" $ do
        let s0 = baseState { tsShowHelp = False, tsInputBuffer = "/help" }
            (s1, actions) = updateTui (EvUserKey KeyEnter) s0
        tsShowHelp s1 `shouldBe` True
        inputText s1 `shouldBe` ""
        actions `shouldBe` []

      it "handles /cost locally by appending token notice without running agent" $ do
        let s0 = baseState { tsContextTokens = 1500, tsInputBuffer = "/cost" }
            (s1, actions) = updateTui (EvUserKey KeyEnter) s0
        inputText s1 `shouldBe` ""
        actions `shouldBe` []
        tsHistory s1 `shouldSatisfy` \h -> any (\case DiNotice msg -> "1,500" `T.isInfixOf` msg; _ -> False) h

      it "handles /compact locally by appending compact notice without running agent" $ do
        let s0 = baseState { tsInputBuffer = "/compact" }
            (s1, actions) = updateTui (EvUserKey KeyEnter) s0
        inputText s1 `shouldBe` ""
        actions `shouldBe` []
        tsHistory s1 `shouldSatisfy` \h -> any (\case DiNotice msg -> "compacted" `T.isInfixOf` msg; _ -> False) h

      it "follows the tail and clamps tool selection to the retained cards after /compact" $ do
        let card callId = TiToolCard (ToolCard callId "list_dir" "{}" (Finished (ToolSuccess "ok")) False)
            initial = baseState
              { tsTranscript = transcriptFromList
                  [card "old", TiUser "Recent turn", card "recent-1", card "recent-2", TiAssistant "Done"]
              , tsTranscriptScrollMode = BrowseHistory
              , tsSelectedToolIndex = 2
              , tsInputBuffer = "/compact"
              }
            (compacted, _) = updateTui (EvUserKey KeyEnter) initial
        transcriptToolCount (tsTranscript compacted) `shouldBe` 2
        tsSelectedToolIndex compacted `shouldBe` 1
        tsTranscriptScrollMode compacted `shouldBe` FollowTail

      let readCall args = ToolCall "reused" "read_file" args
          report = readCall "{\"path\":\"report.txt\"}"
          missing = readCall "{\"path\":\"missing.txt\"}"
          usage = Just (mkTokenUsage 9999 1 10000)
          omission = "\n[Middle of tool result omitted by Hach]\n"
          config = AgentConfig "test-model" Nothing Nothing Nothing (Just 10000)
          run env = ((history, mockEvents end), displayed)
            where
              prompts = [SystemMsg "old system", SystemMsg "current system", UserMsg "Check"]
              ((_, history, _), end) = runPure env (agentLoop config allToolDefs prompts)
              displayed = fst (updateTui (EvSubmit "Check") baseState)
          replay = foldl (\st ev -> fst (updateTui (EvHarness ev) st))
          compact st = fst (updateTui (EvSubmit "/compact") st)
          complete history st = fst (updateTui (EvConversation history) st)
          toolText st = [output | m <- tsConversation st, Just output <- [case m of ToolMsg _ _ o -> Just o; ToolOutcomeMsg ToolOutcomeError _ _ o -> Just o; _ -> Nothing]]
          rawFailure = ToolError "File not found: missing.txt"
          extra = T.replicate 5000 "h" <> "hook receipt"
          combined = toolResultToText rawFailure <> "\n[Additional Context]: " <> extra
          hookRun tokens = run emptyMockEnv
            { mockFiles = Map.singleton "report.txt" "Found report."
            , mockLLMSteps =
                [ \_ _ -> Right (AssistantResponse (Just "Checking") [report, missing] Nothing)
                , \_ _ -> Right (AssistantResponse (Just "Done") [] tokens)
                ]
            , mockHooks = \event input ->
                if event == HookPostToolUse && input == "read_file " <> toolResultToText rawFailure
                  then defaultHookResult { hrAdditionalContext = Just extra }
                  else defaultHookResult
            }

      it "shortens only the result present at the trigger when IDs and edges repeat" $ do
        let start = T.replicate 1024 "a"
            end = T.replicate 1024 "z"
            older = start <> T.replicate 5000 "o" <> end
            newer = start <> T.replicate 5000 "n" <> end
            newerCall = readCall "{\"path\":\"newer.txt\"}"
            olderExcerpt = start <> omission <> end
            ((history, events), displayed) = run emptyMockEnv
              { mockFiles = Map.fromList [("report.txt", older), ("newer.txt", newer)]
              , mockLLMSteps =
                  [ \_ _ -> Right (AssistantResponse (Just "Checking") [report] usage)
                  , \_ _ -> Right (AssistantResponse Nothing [newerCall] Nothing)
                  , \_ _ -> Right (AssistantResponse (Just "Done") [] Nothing)
                  ]
              }
            finished = complete history (replay displayed events)
        map tcLifecycle (tsTools finished) `shouldBe` map (Finished . ToolSuccess) [older, newer]
        tsConversation (compact finished) `shouldBe`
          [ SystemMsg "current system"
          , AssistantMsg (Just "Checking") [report, newerCall]
          , ToolMsg "reused" "read_file" olderExcerpt
          , ToolMsg "reused" "read_file" newer
          , AssistantMsg (Just "Done") []
          ]

      it "keeps hook context on the completed card after selection changes and compaction" $ do
        let excerpt = T.take 1024 combined <> omission <> T.takeEnd 1024 combined
        forM_ [(Nothing, combined), (usage, excerpt)] $ \(tokens, expected) -> do
          let ((history, events), displayed) = hookRun tokens
              (beforeHook, afterHook) = break (== EvPostToolContext combined) events
              selectedOther = pressKeys (replay displayed beforeHook) [KeyTab, KeyUp]
              withCost = fst (updateTui (EvSubmit "/cost") selectedOther)
              finished = complete history (replay (compact withCost) afterHook)
          tsSelectedToolIndex selectedOther `shouldBe` 0
          map tcLifecycle (tsTools finished) `shouldBe`
            [Finished (ToolSuccess "Found report."), Finished rawFailure]
          toolText (compact finished) `shouldBe` ["Found report.", expected]

      it "keeps the raw tool result when Esc interrupts its post-hook" $ do
        let ((_, events), displayed) = hookRun usage
            (beforeHook, afterHook) = break (== EvPostToolContext combined) events
            withCost = fst (updateTui (EvSubmit "/cost") (replay displayed beforeHook))
            (stopped, actions) = updateTui (EvUserKey KeyEsc) withCost
            final = replay stopped afterHook
        actions `shouldBe` [ActionCancelAgent]
        map tcLifecycle (tsTools final) `shouldBe`
          [Finished (ToolSuccess "Found report."), Finished rawFailure]
        toolText (compact final) `shouldBe` ["Found report.", toolResultToText rawFailure]

      it "does not compact display-only results abandoned by another worker" $ do
        let raw = T.replicate 3000 "a" <> "MIDDLE" <> T.replicate 3000 "z"
            started = fst (updateTui (EvSubmit "first") baseState)
            result = replay started [EvLLMResponse (Just "checking") [report] Nothing,
                         EvToolCall "read_file" "{}", EvToolResult "read_file" (ToolSuccess raw)]
            next checkpoint =
              let saved = [UserMsg "first", AssistantMsg (Just "checking") [report], ToolMsg "reused" "read_file" raw]
                  state = if checkpoint then fst (updateTui (EvWorker 1 (WorkerCheckpoint saved saved)) result) else result
                  cancelled = fst (updateTui (EvUserKey KeyEsc) state)
                  second = fst (updateTui (EvSubmit "second") cancelled)
              in compact (replay second [EvLLMResponse (Just "done") [] usage, EvContextCompacted])
        toolText (next False) `shouldBe` [raw]
        toolText (next True) `shouldBe` [T.take 1024 raw <> omission <> T.takeEnd 1024 raw]

      it "keeps later results on the right cards when /compact hides unresolved calls" $ do
        let paths = ["a", "b", "c", "d", "e", "f"]
            readPath path = readCall ("{\"path\":\"" <> path <> "\"}")
            calls = map readPath paths
            ((_, events), displayed) = run emptyMockEnv
              { mockFiles = Map.fromList [(T.unpack path, path) | path <- paths]
              , mockLLMSteps =
                  [ \_ _ -> Right (AssistantResponse Nothing calls Nothing)
                  , \_ _ -> Right (AssistantResponse (Just "Done") [] Nothing)
                  ]
              }
            (started, remaining) = break (== EvToolResult "read_file" (ToolSuccess "a")) events
            finished = replay (compact (replay displayed started)) remaining
        map tcLifecycle (tsTools finished) `shouldBe` map (Finished . ToolSuccess) (drop 2 paths)

      it "does not let an uncommitted or repeated prompt displace the last completed reply" $ do
        let turn p a = [UserMsg p, AssistantMsg (Just a) []]
            history = SystemMsg "rules" : turn "first" "ALPHA" ++ turn "second" "BRAVO"
            check cancelled = do
              let items = messagesToTranscriptItems history ++ [TiUser cancelled]
                  state = baseState { tsConversation = history, tsInputBuffer = "/compact"
                                    , tsTranscript = transcriptFromList items }
                  (compacted, _) = updateTui (EvUserKey KeyEnter) state
              tsConversation compacted `shouldBe`
                [ SystemMsg "rules", AssistantMsg (Just "ALPHA") [], UserMsg "second"
                , AssistantMsg (Just "BRAVO") [], UserMsg cancelled ]
        check "third"
        check "second"

      it "manually keeps three matching pairs from a ten-call batch followed by a final answer" $ do
        let ids = map (T.pack . show) [1 .. 10 :: Int]
            call cid = ToolCall cid "read_file" "{}"
            result cid = ToolMsg cid "read_file" ("receipt-" <> cid)
            answer = AssistantMsg (Just "done") []
            history = [SystemMsg "rules", UserMsg "check", AssistantMsg Nothing (map call ids)]
                      ++ map result ids ++ [answer]
            check notices expected = do
              let state = baseState { tsConversation = history, tsInputBuffer = "/compact"
                                    , tsTranscript = transcriptFromList (messagesToTranscriptItems history ++ notices) }
                  (compacted, _) = updateTui (EvUserKey KeyEnter) state
              tsConversation compacted `shouldBe` expected
            expected kept = [SystemMsg "rules", AssistantMsg Nothing (map call kept)] ++ map result kept ++ [answer]
        check [] (expected (drop 7 ids))
        check [DiNotice "Cost: 0"] (expected (drop 8 ids))
        check (replicate 4 (DiNotice "Cost: 0")) [SystemMsg "rules"]

      it "invokes discovered skill when user types /skill-name" $ do
        let skillA = mkSkill "to-spec" "Generate spec" "Spec rules here" "/p" SkillGlobal
            s0 = baseState
              { tsSkills = Map.fromList [("to-spec", skillA)]
              , tsInputBuffer = "/to-spec create auth"
              }
            (s1, actions) = updateTui (EvUserKey KeyEnter) s0
        actions `shouldBe` [ActionRunAgent "/to-spec create auth"]
        tsHistory s1 `shouldSatisfy` \h ->
          any (\case DiUser u -> "/to-spec create auth" `T.isInfixOf` u; _ -> False) h
          && any (\case DiNotice n -> "Activated skill: to-spec" `T.isInfixOf` n; _ -> False) h

      it "does not duplicate user message in dialogueToMessages when skills or notices are in history" $ do
        let items = [DiUser "/to-spec auth", DiNotice "Activated skill: to-spec"]
            msgs = dialogueToMessages "system prompt" "expanded <skill> auth" items
        msgs `shouldBe` [SystemMsg "system prompt", UserMsg "expanded <skill> auth"]

    describe "Transcript Context Round-Tripping (Issue #24)" $ do
      it "pairs saved results by call ID and keeps duplicate and orphan order (Issue #493)" $ do
        let saved =
              [ AssistantMsg (Just "running tools")
                  [ ToolCall "same" "read_file" "{\"path\":\"first\"}"
                  , ToolCall "other" "list_dir" "{}"
                  , ToolCall "same" "read_file" "{\"path\":\"second\"}"
                  , ToolCall "missing" "read_file" "{}"
                  ]
              , ToolMsg "other" "list_dir" "entries"
              , ToolMsg "z-orphan" "write_file" "orphan output"
              , ToolOutcomeMsg ToolOutcomeError "same" "read_file" "Error: not found"
              , ToolMsg "same" "read_file" "second output"
              , ToolOutcomeMsg ToolOutcomeDenied "same" "read_file" "extra result"
              , ToolOutcomeMsg ToolOutcomeCancelled "a-orphan" "list_dir" "cancelled"
              , AssistantMsg (Just "another turn") [ToolCall "same" "read_file" "{}"]
              , ToolMsg "missing" "read_file" "too late"
              , ToolMsg "same" "read_file" "new turn output"
              ]
        messagesToTranscriptItems saved `shouldBe`
          [ TiAssistant "running tools"
          , TiToolCard (ToolCard "same" "read_file" "{\"path\":\"first\"}" (Finished (ToolError "not found")) False)
          , TiToolCard (ToolCard "other" "list_dir" "{}" (Finished (ToolSuccess "entries")) False)
          , TiToolCard (ToolCard "same" "read_file" "{\"path\":\"second\"}" (Finished (ToolSuccess "second output")) False)
          , TiToolCard (ToolCard "missing" "read_file" "{}" (Finished (ToolSuccess "")) False)
          , TiToolCard (ToolCard "z-orphan" "write_file" "" (Finished (ToolSuccess "orphan output")) False)
          , TiToolCard (ToolCard "same" "read_file" "" (Denied "extra result") False)
          , TiToolCard (ToolCard "a-orphan" "list_dir" "" Cancelled False)
          , TiAssistant "another turn"
          , TiToolCard (ToolCard "same" "read_file" "{}" (Finished (ToolSuccess "new turn output")) False)
          , TiToolCard (ToolCard "missing" "read_file" "" (Finished (ToolSuccess "too late")) False)
          ]

      it "resumes a saved tool call as one card and one provider call with the current system prompt (Issue #231)" $ do
        let saved =
              [ SystemMsg "Old system prompt"
              , UserMsg "list files"
              , AssistantMsg Nothing [ToolCall "call_1" "list_dir" "{\"path\":\".\"}"]
              , ToolMsg "call_1" "list_dir" "MARKER.txt"
              , AssistantMsg (Just "done") []
              ]
            transcript = messagesToTranscriptItems saved
            cards = [card | TiToolCard card <- transcript]
            nextConversation = buildSessionHistory "Current system prompt" (Just saved) "next turn"
        cards `shouldBe`
          [ ToolCard "call_1" "list_dir" "{\"path\":\".\"}" (Finished (ToolSuccess "MARKER.txt")) False
          ]
        nextConversation `shouldBe`
          [ SystemMsg "Current system prompt"
          , UserMsg "list files"
          , AssistantMsg Nothing [ToolCall "call_1" "list_dir" "{\"path\":\".\"}"]
          , ToolMsg "call_1" "list_dir" "MARKER.txt"
          , AssistantMsg (Just "done") []
          , UserMsg "next turn"
          ]

      it "preserves a denied tool call status across session save, reload, and resume (Issue #438)" $ do
        let call = ToolCall "call_deny" "write_file" "{\"path\":\"note.txt\",\"content\":\"kumquat\"}"
            env = emptyMockEnv
              { mockPermissions = \_ _ -> False
              , mockLLMSteps =
                  [ \_ _ -> Right (AssistantResponse Nothing [call] Nothing)
                  , \_ _ -> Right (AssistantResponse (Just "DENIED") [] Nothing)
                  ]
              }
            cfg = AgentConfig "test-model" Nothing Nothing Nothing Nothing
            ((_, history, _), _) = runPure env (agentLoop cfg allToolDefs [SystemMsg "sys", UserMsg "Write note.txt"])
            encoded = map Aeson.encode history
            decoded = mapM Aeson.decode encoded :: Maybe [Message]
        case decoded of
          Nothing -> expectationFailure "Failed to decode round-tripped session messages"
          Just reloaded -> do
            let cards = [card | TiToolCard card <- messagesToTranscriptItems reloaded]
            cards `shouldBe`
              [ ToolCard "call_deny" "write_file" (callArgsRaw call) (Denied "Permission denied by policy") False
              ]
            let reqJson = Aeson.encode (encodeChatRequest InterfaceOpenRouter (ChatRequest "test-model" reloaded [] Nothing Nothing))
            BSL8.toStrict reqJson `shouldNotSatisfy` ("hach_tool_status" `BS.isInfixOf`)

      it "preserves a failed tool call status across session save, reload, and resume (Issue #441)" $ do
        let call = ToolCall "call_fail" "read_file" "{\"path\":\"missing-file.txt\"}"
            env = emptyMockEnv
              { mockLLMSteps =
                  [ \_ _ -> Right (AssistantResponse Nothing [call] Nothing)
                  , \_ _ -> Right (AssistantResponse (Just "DONE") [] Nothing)
                  ]
              }
            cfg = AgentConfig "test-model" Nothing Nothing Nothing Nothing
            ((_, history, _), _) = runPure env (agentLoop cfg allToolDefs [SystemMsg "sys", UserMsg "Read missing-file.txt"])
            encoded = map Aeson.encode history
            decoded = mapM Aeson.decode encoded :: Maybe [Message]
        case decoded of
          Nothing -> expectationFailure "Failed to decode round-tripped session messages"
          Just reloaded -> do
            let cards = [card | TiToolCard card <- messagesToTranscriptItems reloaded]
            cards `shouldBe`
              [ ToolCard "call_fail" "read_file" (callArgsRaw call) (Finished (ToolError "File not found: missing-file.txt")) False
              ]
            let reqJson = Aeson.encode (encodeChatRequest InterfaceOpenRouter (ChatRequest "test-model" reloaded [] Nothing Nothing))
            BSL8.toStrict reqJson `shouldNotSatisfy` ("hach_tool_status" `BS.isInfixOf`)

      it "preserves a cancelled tool call status across session save, reload, and resume (Issue #441)" $ do
        let runCall = ToolCall "call_cancel" "run_command" "{\"command\":\"sleep 30\"}"
            (s1, _) = updateTui (EvSubmit "Run sleep 30") baseState
            (s2, _) = updateTui (EvWorker 1 (WorkerAgent (EvLLMResponse Nothing [runCall] Nothing))) s1
            (s3, _) = updateTui (EvWorker 1 (WorkerAgent (EvToolCall "run_command" (callArgsRaw runCall)))) s2
            (cancelled, _) = updateTui (EvUserKey KeyEsc) s3
            encoded = map Aeson.encode (tsConversation cancelled)
            decoded = mapM Aeson.decode encoded :: Maybe [Message]
        case decoded of
          Nothing -> expectationFailure "Failed to decode round-tripped session messages"
          Just reloaded -> do
            let cards = [card | TiToolCard card <- messagesToTranscriptItems reloaded]
            cards `shouldBe`
              [ ToolCard "call_cancel" "run_command" (callArgsRaw runCall) Cancelled False
              ]
            let reqJson = Aeson.encode (encodeChatRequest InterfaceOpenRouter (ChatRequest "test-model" reloaded [] Nothing Nothing))
            BSL8.toStrict reqJson `shouldNotSatisfy` ("hach_tool_status" `BS.isInfixOf`)

      it "preserves an Esc-cancelled prompt and cancelled tool call in model history and saved session (Issue #439)" $ do
        let firstPrompt = "Create a file named note.txt containing the word kumquat."
            secondPrompt = "Quote my first message in this session word for word."
            writeCall = ToolCall "call_write_1" "write_file" "{\"path\":\"note.txt\",\"content\":\"kumquat\"}"
            (s1, _) = updateTui (EvSubmit firstPrompt) baseState
            (s2, _) = updateTui (EvWorker 1 (WorkerAgent (EvLLMResponse Nothing [writeCall] Nothing))) s1
            (s3, _) = updateTui (EvWorker 1 (WorkerAgent (EvToolCall "write_file" (callArgsRaw writeCall)))) s2
            (s4, _) = updateTui (EvWorker 1 (WorkerAgent (EvPermissionAsk 1 "write_file" (callArgsRaw writeCall) "Approval required"))) s3
            (cancelled, cancelActions) = updateTui (EvUserKey KeyEsc) s4
            nextHistory = buildSessionHistory "sys" (Just (tsConversation cancelled)) secondPrompt
        cancelActions `shouldBe` [ActionCancelAgent]
        tsConversation cancelled `shouldSatisfy` (UserMsg firstPrompt `elem`)
        nextHistory `shouldBe`
          [ SystemMsg "sys"
          , UserMsg firstPrompt
          , AssistantMsg Nothing [writeCall]
          , ToolOutcomeMsg ToolOutcomeCancelled "call_write_1" "write_file" cancelledToolCallPlaceholder
          , UserMsg secondPrompt
          ]

      it "preserves an Esc-cancelled prompt when cancelled before any model response arrives (Issue #439)" $ do
        let firstPrompt = "Create a file named note.txt containing the word kumquat."
            secondPrompt = "Quote my first message in this session word for word."
            (s1, _) = updateTui (EvSubmit firstPrompt) baseState
            (s1Admitted, _) = updateTui (EvWorker 1 (WorkerAgent (EvPromptAdmitted firstPrompt))) s1
            (cancelled, cancelActions) = updateTui (EvUserKey KeyEsc) s1Admitted
            nextHistory = buildSessionHistory "sys" (Just (tsConversation cancelled)) secondPrompt
        cancelActions `shouldBe` [ActionCancelAgent]
        tsConversation cancelled `shouldSatisfy` (UserMsg firstPrompt `elem`)
        nextHistory `shouldSatisfy` (UserMsg firstPrompt `elem`)
        last nextHistory `shouldBe` UserMsg secondPrompt

      it "does not duplicate an interrupted turn when /compact runs during the run before Esc (Issue #439)" $ do
        let firstPrompt = "Run five reads"
            calls = [ToolCall (T.pack ("c" <> show i)) "read_file" "{}" | i <- [1 .. 5 :: Int]]
            (s1, _) = updateTui (EvSubmit firstPrompt) baseState
            (s2, _) = updateTui (EvWorker 1 (WorkerAgent (EvLLMResponse Nothing calls Nothing))) s1
            (s3, _) = updateTui (EvSubmit "/compact") s2
            (cancelled, _) = updateTui (EvUserKey KeyEsc) s3
            callIds = [callId c | AssistantMsg _ cs <- tsConversation cancelled, c <- cs]
        callIds `shouldBe` ["c2", "c3", "c4", "c5"]

      it "rebuilds messages from transcript with user text, assistant text, cards in every lifecycle state and notices" $ do
        let cFinished = ToolCard "call_1" "read_file" "{\"path\":\"foo.txt\"}" (Finished (ToolSuccess "file contents")) False
            cDenied   = ToolCard "call_2" "write_file" "{\"path\":\"bar.txt\"}" (Denied "Permission denied by policy") False
            cPending  = ToolCard "call_3" "bash" "{\"cmd\":\"ls\"}" Pending False
            cRunning  = ToolCard "call_4" "bash" "{\"cmd\":\"pwd\"}" Running False
            cCancelled = ToolCard "call_5" "browser" "{}" Cancelled False
            items =
              [ TiUser "first user message"
              , TiNotice "Notice: skill activated"
              , TiAssistant "Let me check that for you."
              , TiToolCard cFinished
              , TiNotice "Notice: tool running"
              , TiToolCard cDenied
              , TiToolCard cPending
              , TiToolCard cRunning
              , TiToolCard cCancelled
              , TiNotice "Notice: turn complete"
              ]
            msgs = dialogueToMessages "system prompt" "follow-up prompt" items
            expected =
              [ SystemMsg "system prompt"
              , UserMsg "first user message"
              , AssistantMsg (Just "Let me check that for you.")
                  [ ToolCall "call_1" "read_file" "{\"path\":\"foo.txt\"}"
                  , ToolCall "call_2" "write_file" "{\"path\":\"bar.txt\"}"
                  , ToolCall "call_3" "bash" "{\"cmd\":\"ls\"}"
                  , ToolCall "call_4" "bash" "{\"cmd\":\"pwd\"}"
                  , ToolCall "call_5" "browser" "{}"
                  ]
              , ToolMsg "call_1" "read_file" "file contents"
              , ToolOutcomeMsg ToolOutcomeDenied "call_2" "write_file" "Permission denied by policy"
              , ToolOutcomeMsg ToolOutcomeCancelled "call_3" "bash" cancelledToolCallPlaceholder
              , ToolOutcomeMsg ToolOutcomeCancelled "call_4" "bash" cancelledToolCallPlaceholder
              , ToolOutcomeMsg ToolOutcomeCancelled "call_5" "browser" cancelledToolCallPlaceholder
              , UserMsg "follow-up prompt"
              ]
        msgs `shouldBe` expected
        transcriptToMessages "system prompt" "follow-up prompt" items `shouldBe` expected

      it "yields an assistant message with calls when tool cards stand alone with assistant text blank" $ do
        let c1 = ToolCard "call_1" "read_file" "{\"path\":\"a.txt\"}" (Finished (ToolSuccess "alpha")) False
            c2 = ToolCard "call_2" "read_file" "{\"path\":\"b.txt\"}" (Finished (ToolSuccess "beta")) False
            itemsStandalone =
              [ TiUser "read files"
              , TiToolCard c1
              , TiToolCard c2
              ]
            msgsStandalone = dialogueToMessages "sys" "next turn" itemsStandalone
            expectedStandalone =
              [ SystemMsg "sys"
              , UserMsg "read files"
              , AssistantMsg Nothing
                  [ ToolCall "call_1" "read_file" "{\"path\":\"a.txt\"}"
                  , ToolCall "call_2" "read_file" "{\"path\":\"b.txt\"}"
                  ]
              , ToolMsg "call_1" "read_file" "alpha"
              , ToolMsg "call_2" "read_file" "beta"
              , UserMsg "next turn"
              ]
        msgsStandalone `shouldBe` expectedStandalone

        let itemsBlankAssistant =
              [ TiUser "read files"
              , TiAssistant ""
              , TiToolCard c1
              ]
            msgsBlankAssistant = dialogueToMessages "sys" "next turn" itemsBlankAssistant
            expectedBlankAssistant =
              [ SystemMsg "sys"
              , UserMsg "read files"
              , AssistantMsg Nothing [ToolCall "call_1" "read_file" "{\"path\":\"a.txt\"}"]
              , ToolMsg "call_1" "read_file" "alpha"
              , UserMsg "next turn"
              ]
        msgsBlankAssistant `shouldBe` expectedBlankAssistant

      it "produces placeholder tool message for unresolved cards and denial text for denied cards" $ do
        let cPending   = ToolCard "c_p" "bash" "ls" Pending False
            cRunning   = ToolCard "c_r" "bash" "pwd" Running False
            cCancelled = ToolCard "c_c" "bash" "top" Cancelled False
            cDenied    = ToolCard "c_d" "rm" "rf" (Denied "Policy violation: forbidden command") False
            cFinishedErr = ToolCard "c_fe" "grep" "foo" (Finished (ToolError "file not found")) False
            items =
              [ TiToolCard cPending
              , TiToolCard cRunning
              , TiToolCard cCancelled
              , TiToolCard cDenied
              , TiToolCard cFinishedErr
              ]
            msgs = dialogueToMessages "sys" "prompt" items
            expected =
              [ SystemMsg "sys"
              , AssistantMsg Nothing
                  [ ToolCall "c_p" "bash" "ls"
                  , ToolCall "c_r" "bash" "pwd"
                  , ToolCall "c_c" "bash" "top"
                  , ToolCall "c_d" "rm" "rf"
                  , ToolCall "c_fe" "grep" "foo"
                  ]
              , ToolOutcomeMsg ToolOutcomeCancelled "c_p" "bash" "Tool call was cancelled before completion."
              , ToolOutcomeMsg ToolOutcomeCancelled "c_r" "bash" "Tool call was cancelled before completion."
              , ToolOutcomeMsg ToolOutcomeCancelled "c_c" "bash" "Tool call was cancelled before completion."
              , ToolOutcomeMsg ToolOutcomeDenied "c_d" "rm" "Policy violation: forbidden command"
              , ToolOutcomeMsg ToolOutcomeError "c_fe" "grep" "Error: file not found"
              , UserMsg "prompt"
              ]
        msgs `shouldBe` expected

      it "never contains an assistant tool call without a following tool message with the same id (property test)" $
        property $ \items (NonEmpty sysPrompt) (NonEmpty currentPrompt) ->
          let msgs = dialogueToMessages (T.pack sysPrompt) (T.pack currentPrompt) items
              checkCallsAnswered [] = True
              checkCallsAnswered (AssistantMsg _ calls : rest) =
                let subsequentToolIds = [cid | m <- rest, Just cid <- [case m of ToolMsg cid _ _ -> Just cid; ToolOutcomeMsg _ cid _ _ -> Just cid; _ -> Nothing]]
                    allPresent = all (\tc -> callId tc `elem` subsequentToolIds) calls
                in allPresent && checkCallsAnswered rest
              checkCallsAnswered (_ : rest) = checkCallsAnswered rest
          in checkCallsAnswered msgs

      it "builds context via dialogueToMessages for normal run and preserves prior tool results" $ do
        let cFinished = ToolCard "c1" "read_file" "{\"path\":\"README.md\"}" (Finished (ToolSuccess "Project documentation")) False
            priorHistory =
              [ TiUser "read README.md"
              , TiAssistant "I will read the file."
              , TiToolCard cFinished
              ]
            msgs = dialogueToMessages "system prompt" "summarise what you just read" priorHistory
        msgs `shouldBe`
          [ SystemMsg "system prompt"
          , UserMsg "read README.md"
          , AssistantMsg (Just "I will read the file.") [ToolCall "c1" "read_file" "{\"path\":\"README.md\"}"]
          , ToolMsg "c1" "read_file" "Project documentation"
          , UserMsg "summarise what you just read"
          ]

      it "builds goal context from canonical history, including context absent from the transcript" $ do
        historySeenRef <- newIORef ([] :: [Message])
        mockIOEnv <- newIOEnv "test" "test-model" "/tmp" False
        let promptAction msgs _ = do
              writeIORef historySeenRef msgs
              pure (Right (AssistantResponse (Just "Goal achieved successfully.") [] Nothing))
            evalAction _ _ = pure (GoalEvaluation GoalMet "All conditions satisfied" Nothing)
            mockAlgebra = (ioAlgebra mockIOEnv)
              { interpPrompt   = promptAction
              , interpTool     = \_ -> pure (ToolSuccess "ok")
              , interpLog      = \_ -> pure ()
              , interpEvaluate = evalAction
              }
            config = goalAgentConfig mockIOEnv "system prompt" Nothing Nothing
            priorHistory =
              [ SystemMsg "old system prompt"
              , UserMsg "hook context"
              , AssistantMsg (Just "skill context") []
              , UserMsg "fetch information"
              , AssistantMsg (Just "fetching") [ToolCall "call_g1" "read_file" "{}"]
              , ToolMsg "call_g1" "read_file" "sample goal data"
              ]
        runGoalWorker mockAlgebra config "All conditions satisfied" priorHistory (\_ -> pure ())
        historySeen <- readIORef historySeenRef
        historySeen `shouldBe`
          [ SystemMsg "system prompt"
          , UserMsg "hook context"
          , AssistantMsg (Just "skill context") []
          , UserMsg "fetch information"
          , AssistantMsg (Just "fetching") [ToolCall "call_g1" "read_file" "{}"]
          , ToolMsg "call_g1" "read_file" "sample goal data"
          , UserMsg (goalKickoff "All conditions satisfied")
          ]

      it "returns the final canonical history from a normal run" $ do
        historySeenRef <- newIORef ([] :: [Message])
        resultRef <- newIORef Nothing
        mockIOEnv <- newIOEnv "test" "test-model" "/tmp" False
        let promptAction messages _ = do
              writeIORef historySeenRef messages
              pure (Right (AssistantResponse (Just "answer") [] Nothing))
            mockAlgebra = (ioAlgebra mockIOEnv)
              { interpPrompt = promptAction
              , interpLog = \_ -> pure ()
              }
            config = goalAgentConfig mockIOEnv "current system" Nothing Nothing
            priorHistory =
              [ SystemMsg "stale system"
              , UserMsg "hook context"
              , AssistantMsg (Just "skill context") []
              , UserMsg "list files"
              , AssistantMsg Nothing [ToolCall "call_1" "list_dir" "{\"path\":\".\"}"]
              , ToolMsg "call_1" "list_dir" "MARKER.txt"
              ]
            captureResult mHistories event = writeIORef resultRef (Just (fst <$> mHistories, event))
        runAgentWorkerWithCriticHistory StandardTools mockAlgebra config "next task" priorHistory priorHistory captureResult
        historySeen <- readIORef historySeenRef
        historySeen `shouldBe`
          [ SystemMsg "current system"
          , UserMsg "hook context"
          , AssistantMsg (Just "skill context") []
          , UserMsg "list files"
          , AssistantMsg Nothing [ToolCall "call_1" "list_dir" "{\"path\":\".\"}"]
          , ToolMsg "call_1" "list_dir" "MARKER.txt"
          , UserMsg "next task"
          ]
        result <- readIORef resultRef
        result `shouldBe` Just
          ( Just [ SystemMsg "current system"
            , UserMsg "hook context"
            , AssistantMsg (Just "skill context") []
            , UserMsg "list files"
            , AssistantMsg Nothing [ToolCall "call_1" "list_dir" "{\"path\":\".\"}"]
            , ToolMsg "call_1" "list_dir" "MARKER.txt"
            , UserMsg "next task"
            , AssistantMsg (Just "answer") []
            ]
          , EvDone "answer"
          )

      it "does not commit display-only tool cards if the worker throws after tool execution" $ do
        env <- newIOEnv "test" "test-model" "." False
        events <- newIORef []
        result <- newIORef Nothing
        let call = ToolCall "reused" "read_file" "{\"path\":\"report.txt\"}"
            algebra = (ioAlgebra env)
              { interpPrompt = \_ _ -> pure (Right (AssistantResponse Nothing [call] Nothing))
              , interpCheckPermission = \_ _ -> pure Nothing
              , interpTool = \_ -> pure (ToolSuccess "already visible")
              , interpLog = \event -> modifyIORef' events (event :)
              , interpRunHook = \event _ -> if event == HookPostToolUse then ioError (userError "hook failed") else pure defaultHookResult
              }
        runAgentWorkerWithCriticHistory StandardTools algebra (goalAgentConfig env "system" Nothing Nothing) "read" [] []
          (\mHistories terminal -> writeIORef result (Just (fst <$> mHistories, terminal)))
        seen <- readIORef events
        seen `shouldContain` [EvToolResult "read_file" (ToolSuccess "already visible")]
        readIORef result `shouldReturn` Just (Nothing, EvError "user error (hook failed)")

      it "saves a completed run's billed cost once (Issues #253, #275)" $
        Fixture.withInferenceFixture [Fixture.completionWith "answer" (Just (Fixture.usage 10 5 (Just 0.25)))] $ \fx -> do
          final <- runThroughTui fx $ \algebra config emit ->
            runAgentWorkerWithCriticHistory StandardTools algebra config "task" [] [] (emit . maybe [] fst)
          tsIncurredSpendUsd final `shouldBe` 0.25
          stuTotalCost (tsDisplayedSessionTokens final) `shouldBe` Just 0.25

      it "saves a completed goal run's response and evaluator cost once (Issues #253, #275)" $
        Fixture.withInferenceFixture
          [ Fixture.completionWith "done" (Just (Fixture.usage 10 5 (Just 0.25)))
          , Fixture.completionWith "{\"ok\":true,\"reason\":\"ok\"}" (Just (Fixture.usage 10 5 (Just 0.5)))
          ] $ \fx -> do
            final <- runThroughTui fx $ \algebra config emit ->
              runGoalWorkerWithHistory StandardTools algebra config "goal" [] emit
            tsIncurredSpendUsd final `shouldBe` 0.75
            stuTotalCost (tsDisplayedSessionTokens final) `shouldBe` Just 0.75

      it "keeps incurred spend when /clear interrupts a busy run (Issue #253)" $ do
        let usage' c = (mkTokenUsage 10 5 15) { tuCost = Just c }
            s0 = baseState
              { tsStatus = StatusThinking
              , tsTranscript = transcriptFromList [DiUser "Hello"]
              , tsInputBuffer = "/clear"
              }
            (s1, _) = updateTui (EvHarness (EvLLMResponse Nothing [ToolCall "c1" "bash" "{}"] (Just (usage' 0.25)))) s0
            (s2, _) = updateTui (EvUserKey KeyEnter) s1
        tsCancelRequested s2 `shouldBe` True
        tsIncurredSpendUsd s2 `shouldBe` 0.25

      it "saves the spend of an interrupted run's billed responses (Issue #275)" $ do
        let usage c = (mkTokenUsage 10 5 15) { tuCost = Just c }
            s0 = baseState { tsStatus = StatusThinking }
            (s1, _) = updateTui (EvHarness (EvLLMResponse Nothing [ToolCall "c1" "bash" "{}"] (Just (usage 0.25)))) s0
            (s2, _) = updateTui (EvHarness (EvLLMResponse Nothing [ToolCall "c2" "bash" "{}"] (Just (usage 0.5)))) s1
            (s3, _) = updateTui (EvUserKey KeyEsc) s2
        tsIncurredSpendUsd s3 `shouldBe` 0.75

      it "saves the cost of a billed response that arrives after Esc (Issue #275)" $ do
        let usage c = (mkTokenUsage 10 5 15) { tuCost = Just c }
            s0 = baseState { tsStatus = StatusThinking }
            (s1, _) = updateTui (EvUserKey KeyEsc) s0
            (s2, _) = updateTui (EvHarness (EvLLMResponse (Just "late") [] (Just (usage 0.25)))) s1
            (s3, _) = updateTui (EvHarness (EvGoalEvaluationUsage (usage 0.5))) s2
        tsCancelRequested s1 `shouldBe` True
        tsTranscript s3 `shouldBe` tsTranscript s1
        tsIncurredSpendUsd s3 `shouldBe` 0.75

      it "adds nothing to incurred spend for usage without a reported cost (Issue #275)" $ do
        let (s1, _) = updateTui (EvHarness (EvLLMResponse (Just "hi") [] (Just (mkTokenUsage 10 5 15)))) baseState
        tsIncurredSpendUsd s1 `shouldBe` 0
        stuTotalCost (tsDisplayedSessionTokens s1) `shouldBe` Nothing

      it "keeps incurred spend when /cost reset clears the displayed usage (Issue #275)" $ do
        let usage = (mkTokenUsage 10 5 15) { tuCost = Just 0.25 }
            (s1, _) = updateTui (EvHarness (EvLLMResponse (Just "hi") [] (Just usage))) baseState
            (s2, _) = updateTui (EvSubmit "/cost reset") s1
        tsDisplayedSessionTokens s2 `shouldBe` initialSessionTokenUsage
        tsIncurredSpendUsd s2 `shouldBe` 0.25

    describe "Transcript Auto-Scroll Policy and Thinking Indicator (Issue #25)" $ do
      describe "Auto-Scroll Policy (shouldAutoScroll)" $ do
        it "follows appending events in either focus only in FollowTail" $ do
          let appendingEvents =
                [ EvLLMResponse (Just "hello") [] Nothing
                , EvDone "finished answer"
                , EvError "fatal error"
                , EvToolCall "bash" "ls -la"
                , EvToolResult "bash" (ToolSuccess "ok")
                , EvPermissionDenied "write_file" "protected path"
                , EvHookTriggered "PreToolUse" "ok"
                , EvSessionSaved "sess.jsonl"
                , EvNotificationSent "done"
                , EvGoalMessage "Goal achieved"
                ]
          forM_ appendingEvents $ \ev -> do
            isTranscriptAppendingEvent ev `shouldBe` True
            forM_ [FocusInput, FocusTranscript] $ \area -> do
              let focusedState = baseState { tsFocus = area }
              shouldAutoScroll focusedState ev `shouldBe` True
              forM_ [BrowseHistory, FollowSelectedTool] $ \mode ->
                shouldAutoScroll (focusedState { tsTranscriptScrollMode = mode }) ev `shouldBe` False

        it "does not produce a scroll-to-end for non-appending events in either focus mode" $ do
          let inputState = baseState { tsFocus = FocusInput }
              transcriptState = baseState { tsFocus = FocusTranscript }
              nonAppendingEvents =
                [ EvTurnComplete 1
                , EvGoalSet "condition"
                , EvToolCallDelta "delta"
                ]
          forM_ nonAppendingEvents $ \ev -> do
            isTranscriptAppendingEvent ev `shouldBe` False
            shouldAutoScroll inputState ev `shouldBe` False
            shouldAutoScroll transcriptState ev `shouldBe` False

      describe "Thinking Indicator Headless Render" $ do
        it "renders the thinking line under the last item when status is thinking" $ do
          let thinkingState = baseState
                { tsStatus = StatusThinking
                , tsTranscript = transcriptFromList [ TiUser "analyze repo"
                    , TiAssistant "I am analyzing."
                    ]
                }
              rows = renderTestRows thinkingState (120, 40)
          any ("Thinking..." `T.isInfixOf`) rows `shouldBe` True

          let findRow needle = case [idx | (idx, r) <- zip [0 :: Int ..] rows, needle `T.isInfixOf` r] of
                (i:_) -> Just i
                []    -> Nothing
              mUserRow = findRow "analyze repo"
              mAsstRow = findRow "I am analyzing."
              mThinkingRow = findRow "Thinking..."
          case (mUserRow, mAsstRow, mThinkingRow) of
            (Just uRow, Just aRow, Just tRow) -> do
              uRow `shouldSatisfy` (< aRow)
              aRow `shouldSatisfy` (< tRow)
            _ ->
              expectationFailure "Expected User, Assistant, and Thinking line in rows in order"

        it "does not render the thinking line when status is idle or finished" $ do
          let idleState = baseState
                { tsStatus = StatusIdle
                , tsTranscript = transcriptFromList [TiUser "hello", TiAssistant "world"]
                }
              finishedState = baseState
                { tsStatus = StatusFinished
                , tsTranscript = transcriptFromList [TiUser "hello", TiAssistant "world"]
                }
          any ("Thinking..." `T.isInfixOf`) (renderTestRows idleState (120, 40)) `shouldBe` False
          any ("Thinking..." `T.isInfixOf`) (renderTestRows finishedState (120, 40)) `shouldBe` False

        it "renders the thinking line even when transcript has no items yet" $ do
          let emptyThinkingState = baseState
                { tsStatus = StatusThinking
                , tsTranscript = emptyTranscript
                }
              rows = renderTestRows emptyThinkingState (120, 40)
          any ("Thinking..." `T.isInfixOf`) rows `shouldBe` True

    describe "/goal command" $ do
      it "runs the kickoff and shows the goal-set notice after approval" $ do
        let (submitted, actions) = updateTui (EvSubmit "/goal all tests pass") baseState
            (started, kickoff) = activateGoal 30 "all tests pass" submitted
        actions `shouldBe` [ActionSetGoal "all tests pass"]
        inputText submitted `shouldBe` ""
        tsGoalState submitted `shouldBe` Nothing
        kickoff `shouldBe` [ActionKickoffGoal (goalKickoff "all tests pass")]
        tsHistory started `shouldContain` [DiNotice "Goal set: all tests pass"]

      it "shows goal status when /goal is typed with no args" $ do
        let gs = initialGoalState "all tests pass"
            s0 = baseState { tsInputBuffer = "/goal", tsGoalState = Just gs }
            (s1, actions) = updateTui (EvUserKey KeyEnter) s0
        actions `shouldBe` []
        tsHistory s1 `shouldSatisfy` \h ->
          any (\case DiNotice msg -> "Goal active: all tests pass" `T.isInfixOf` msg; _ -> False) h

      it "reports the last achievement after a later goal fails or is cleared (#334)" $ do
        let step event = fst . updateTui event
            status state = last (tsHistory (step (EvSubmit "/goal") state))
            (first, _) = activateGoal 0 "balance ledger" baseState
            achieved = (initialGoalState "balance ledger")
              { gsStatus = GoalAchieved, gsElapsedSeconds = 12, gsTurnCount = 2, gsTokens = 42 }
            resolved = step (EvWorker 1 (WorkerGoalResolved achieved [] [] [])) first
            idle = step (EvWorker 1 (WorkerGoalFinished [] Nothing (EvDone "Balanced"))) resolved
            (second, _) = activateGoal 20 "recover receipt" idle
            impossible = (initialGoalState "recover receipt") { gsStatus = GoalFailed }
            failed = step (EvWorker 2 (WorkerGoalResolved impossible [] [] [])) second
            summary = DiNotice "Goal achieved: balance ledger (12s · 2 turns · 42 tokens)\n/goal <condition> to set another"
        status second `shouldSatisfy` \case
          DiNotice msg -> "Goal active: recover receipt" `T.isPrefixOf` msg
          _ -> False
        status failed `shouldBe` summary
        status (step (EvSubmit "/goal clear") second) `shouldBe` summary
        status (step (EvSubmit "/clear") idle) `shouldBe` DiNotice "No goal set. Usage: /goal <condition>"

      it "shows no goal set when /goal is typed with no active goal" $ do
        let s0 = baseState { tsInputBuffer = "/goal" }
            (s1, actions) = updateTui (EvUserKey KeyEnter) s0
        actions `shouldBe` []
        tsHistory s1 `shouldSatisfy` \h ->
          any (\case DiNotice msg -> "No goal set" `T.isInfixOf` msg; _ -> False) h

      it "clears the goal with /goal clear and shows confirmation" $ do
        let gs = initialGoalState "all tests pass"
            s0 = baseState { tsInputBuffer = "/goal clear", tsGoalState = Just gs }
            (s1, actions) = updateTui (EvUserKey KeyEnter) s0
        actions `shouldBe` []
        tsGoalState s1 `shouldBe` Nothing
        tsHistory s1 `shouldContain` [DiNotice "Goal cleared: all tests pass"]

      it "accepts mixed-case clear aliases with extra whitespace" $ do
        let s0 = baseState { tsGoalState = Just (initialGoalState "my goal") }
        forM_ ["clear", "STOP", "Off", "reset", "none", "cancel"] $ \alias -> do
          let (cleared, actions) = updateTui (EvSubmit ("/goal  \t  " <> alias)) s0
          actions `shouldBe` []
          tsGoalState cleared `shouldBe` Nothing
          tsHistory cleared `shouldContain` [DiNotice "Goal cleared: my goal"]

      it "prints no goal set when clearing with no active goal" $ do
        let s0 = baseState { tsInputBuffer = "/goal clear" }
            (s1, _) = updateTui (EvUserKey KeyEnter) s0
        tsHistory s1 `shouldSatisfy` \h ->
          any (\case DiNotice msg -> "No goal set" `T.isInfixOf` msg; _ -> False) h

      it "clears the goal when /clear is used" $ do
        let gs = initialGoalState "my goal"
            s0 = baseState { tsInputBuffer = "/clear", tsGoalState = Just gs }
            (s1, _) = updateTui (EvUserKey KeyEnter) s0
        tsGoalState s1 `shouldBe` Nothing

      it "counts UTF-16 characters and rejects an invalid replacement" $ do
        let limit = T.replicate 2000 "😀"
            original = baseState { tsGoalState = Just (initialGoalState "original") }
            (rejected, actions) = updateTui (EvSubmit ("/goal " <> limit <> "x")) original
        snd (updateTui (EvSubmit ("/goal " <> limit)) original) `shouldBe` [ActionSetGoal limit]
        actions `shouldBe` []
        tsGoalState rejected `shouldBe` tsGoalState original
        tsHistory rejected `shouldContain` [DiNotice "Goal condition is limited to 4000 characters (got 4001)"]

      it "treats a clear alias followed by more text as the new condition" $ do
        forM_ ["stop the server", "clear the cache"] $ \condition ->
          snd (updateTui (EvSubmit ("/goal " <> condition)) baseState) `shouldBe` [ActionSetGoal condition]

      it "shows elapsed time only while the goal is active" $ do
        let goal = (initialGoalState "tests pass") { gsElapsedSeconds = 65 }
            rows status = renderTestRows (baseState { tsGoalState = Just goal { gsStatus = status } }) (120, 40)
        rows GoalActive `shouldSatisfy` any (T.isInfixOf "◎ goal 1m 5s")
        rows GoalAchieved `shouldNotSatisfy` any (T.isInfixOf "◎ goal")
        rows GoalFailed `shouldNotSatisfy` any (T.isInfixOf "◎ goal")

    describe "Goal Event Processing" $ do
      it "keeps the goal and completed turn on Esc during evaluation" $ do
        let (running, _) = activateGoal 0 "tests pass" baseState
            work = [UserMsg (goalKickoff "tests pass"), AssistantMsg (Just "Work done") []]
            responded = fst $ updateTui (EvWorker 1 (WorkerAgent (EvLLMResponse (Just "Work done") [] Nothing))) running
            checking = fst $ updateTui (EvWorker 1 (WorkerCheckpoint work work)) responded
            (cancelled, actions) = updateTui (EvUserKey KeyEsc) checking
            (resumed, nextActions) = updateTui (EvSubmit "check again") cancelled
            oldResult = (initialGoalState "tests pass") { gsStatus = GoalAchieved }
        actions `shouldBe` [ActionCancelAgent]
        tsConversation resumed `shouldBe` work
        tsCriticHistory resumed `shouldBe` work
        nextActions `shouldBe` [ActionRunAgent "check again"]
        (gsCondition <$> activeTuiGoal resumed) `shouldBe` Just "tests pass"
        fst (updateTui (EvWorker 1 (WorkerAgent (EvGoalUpdated oldResult))) resumed) `shouldBe` resumed
        fst (updateTui (EvWorker 1 (WorkerFinished (Just ([], [])) (EvDone "obsolete"))) resumed) `shouldBe` resumed

      it "answers status and clears a busy goal without accepting its pending verdict" $ do
        let (running, _) = activateGoal 0 "tests pass" baseState
            (reported, statusActions) = updateTui (EvUserKey KeyEnter) running { tsInputBuffer = "/goal" }
            (cleared, clearActions) = updateTui (EvUserKey KeyEnter) reported { tsInputBuffer = "/goal clear" }
            stale = EvWorker 1 (WorkerAgent (EvGoalMessage "Goal achieved (obsolete)"))
            answer = EvWorker 1 (WorkerFinished (Just ([], [])) (EvDone "Work already in progress"))
        statusActions `shouldBe` []
        tsHistory reported `shouldSatisfy` any (\case DiNotice msg -> "Goal active: tests pass" `T.isPrefixOf` msg; _ -> False)
        clearActions `shouldBe` [ActionDetachGoal]
        tsGoalState cleared `shouldBe` Nothing
        fst (updateTui stale cleared) `shouldBe` cleared
        tsHistory (fst (updateTui answer cleared)) `shouldContain` [DiAssistant "Work already in progress"]

      it "queues replacement until the current turn finishes and ignores its old verdict even for identical text" $ do
        let (firstRun, _) = activateGoal 0 "tests pass" baseState
            (replacement, actions) = activateGoal 10 "tests pass" firstRun
            oldResult = (initialGoalState "tests pass") { gsStatus = GoalAchieved }
            stale = EvWorker 1 (WorkerAgent (EvGoalUpdated oldResult))
            work = [UserMsg (goalKickoff "tests pass"), AssistantMsg (Just "First result") []]
            finished = EvWorker 1 (WorkerGoalFinished [EvGoalUpdated oldResult, EvGoalMessage "obsolete"] (Just (work, work)) (EvDone "First result"))
            (next, kickoff) = updateTui finished replacement
        actions `shouldBe` [ActionDetachGoal]
        fst (updateTui stale replacement) `shouldBe` replacement
        kickoff `shouldBe` [ActionKickoffGoal (goalKickoff "tests pass")]
        tsConversation next `shouldBe` work
        tsHistory next `shouldNotContain` [DiNotice "obsolete"]
        (gsCondition <$> activeTuiGoal next) `shouldBe` Just "tests pass"
        tsFocus next `shouldBe` FocusInput
        let browsing = pressKeys replacement [KeyTab]
            (nextWhileBrowsing, browsingKickoff) = updateTui finished browsing
        browsingKickoff `shouldBe` kickoff
        tsFocus nextWhileBrowsing `shouldBe` FocusTranscript

    describe "Skill Invocation Autocomplete (Tab accepts ghost text)" $ do
      let goal = mkSkill "goal" "Goal skill" "body" "/p" SkillGlobal
          skillState = baseState { tsSkills = Map.fromList [("goal", goal)] }

      it "accepts the inline completion on Tab when a skill prefix is being typed" $ do
        let s0 = skillState { tsInputBuffer = "/go" }
            (s1, actions) = updateTui (EvUserKey KeyTab) s0
        inputText s1 `shouldBe` "/goal"
        actions `shouldBe` []

      it "keeps focus on the input box when Tab accepts a completion" $ do
        let s0 = skillState { tsInputBuffer = "/go" }
            (s1, _) = updateTui (EvUserKey KeyTab) s0
        tsFocus s1 `shouldBe` FocusInput

      it "falls back to cycling focus on Tab when no completion is available" $ do
        let s0 = skillState { tsInputBuffer = "ordinary text" }
            (s1, _) = updateTui (EvUserKey KeyTab) s0
        tsFocus s1 `shouldBe` FocusHistory

      it "falls back to cycling focus on Tab when the slash-command is fully typed" $ do
        let s0 = skillState { tsInputBuffer = "/goal" }
            (s1, _) = updateTui (EvUserKey KeyTab) s0
        tsFocus s1 `shouldBe` FocusHistory
        inputText s1 `shouldBe` "/goal"

      it "falls back to cycling focus on Tab when the input buffer is empty" $ do
        let (s1, _) = updateTui (EvUserKey KeyTab) skillState
        tsFocus s1 `shouldBe` FocusHistory

      it "preserves leading prompt text when accepting a completion" $ do
        let s0 = skillState { tsInputBuffer = "please run /go" }
            (s1, _) = updateTui (EvUserKey KeyTab) s0
        inputText s1 `shouldBe` "please run /goal"

      it "cycles focus on Tab from non-input panels even with skills present" $ do
        let s0 = skillState { tsFocus = FocusTranscript, tsInputBuffer = "/go" }
            (s1, _) = updateTui (EvUserKey KeyTab) s0
        tsFocus s1 `shouldBe` FocusInput

      it "completes a built-in slash command with no skills present" $ do
        let s0 = baseState { tsInputBuffer = "/cle" }
            (s1, _) = updateTui (EvUserKey KeyTab) s0
        inputText s1 `shouldBe` "/clear"
        tsFocus s1 `shouldBe` FocusInput

    describe "Goal Execution Unlimited Turns in TUI (Bug Repro)" $ do
      it "defaults cfgMaxTurns to Nothing (infinity) in goalAgentConfig" $ do
        mockIOEnv <- newIOEnv "test" "test-model" "/tmp" False
        cfgMaxTurns (goalAgentConfig mockIOEnv "sys" Nothing Nothing) `shouldBe` Nothing

      it "respects explicit turn cap when configured in goalAgentConfig" $ do
        mockIOEnv <- newIOEnv "test" "test-model" "/tmp" False
        cfgMaxTurns (goalAgentConfig mockIOEnv "sys" (Just 5) Nothing) `shouldBe` Just 5

      it "does not terminate with 'Maximum turns reached (20)' on turn 20 when default turn limit is infinity" $ do
        mockIOEnv <- newIOEnv "test" "test-model" "/tmp" False
        eventsRef <- newIORef []
        let promptAction msgs _ = do
              let toolTurns = length [() | ToolMsg{} <- msgs]
                  mockTool = ToolCall "call_1" "read_file"
                    ("{\"path\":\"file-" <> T.pack (show toolTurns) <> ".txt\"}")
              if toolTurns < 21
                then pure $ Right (AssistantResponse Nothing [mockTool] Nothing)
                else pure $ Right (AssistantResponse (Just "All tests pass.") [] Nothing)
            evalAction _ _ = pure (GoalEvaluation GoalMet "Done." Nothing)
            mockAlgebra = (ioAlgebra mockIOEnv)
              { interpPrompt   = promptAction
              , interpTool     = \_ -> pure (ToolSuccess "ok")
              , interpLog      = \_ -> pure ()
              , interpEvaluate = evalAction
              }
            config = goalAgentConfig mockIOEnv "sys" Nothing Nothing
        runGoalWorker mockAlgebra config "All tests pass" [] (\ev -> modifyIORef' eventsRef (ev :))
        events <- readIORef eventsRef
        events `shouldNotContain` [EvError "Agent reached maximum turn limit of 20."]
        events `shouldContain` [EvDone "All tests pass."]

    describe "runGoalWorker terminal event handling (Issues #49, #232)" $ do
      it "reports an impossible goal separately from the assistant's completed turn" $ do
        mockIOEnv <- newIOEnv "test" "test-model" "/tmp" False
        eventsRef <- newIORef []
        let promptAction _ _ = pure $ Right (AssistantResponse (Just "Goal cannot be met.") [] Nothing)
            evalAction _ _ = pure (GoalEvaluation GoalImpossible "Reason impossible" Nothing)
            mockAlgebra = (ioAlgebra mockIOEnv)
              { interpPrompt   = promptAction
              , interpTool     = \_ -> pure (ToolSuccess "ok")
              , interpLog      = \ev -> modifyIORef' eventsRef (ev :)
              , interpEvaluate = evalAction
              }
            config = goalAgentConfig mockIOEnv "sys" (Just 5) Nothing
        runGoalWorker mockAlgebra config "impossible condition" [] (\ev -> modifyIORef' eventsRef (ev :))
        events <- readIORef eventsRef
        take 1 events `shouldBe` [EvError "Goal not met: Reason impossible"]
        [msg | EvGoalMessage msg <- events]
          `shouldSatisfy` any (\msg -> "Goal could not be achieved" `T.isPrefixOf` msg && "Evaluator: Reason impossible" `T.isInfixOf` msg)

      it "ends an achieved goal successfully with the assistant's answer" $ do
        mockIOEnv <- newIOEnv "test" "test-model" "/tmp" False
        eventsRef <- newIORef []
        let promptAction _ _ = pure $ Right (AssistantResponse (Just "Created the file.") [] Nothing)
            evalAction _ _ = pure (GoalEvaluation GoalMet "File exists" Nothing)
            mockAlgebra = (ioAlgebra mockIOEnv)
              { interpPrompt   = promptAction
              , interpTool     = \_ -> pure (ToolSuccess "ok")
              , interpLog      = \ev -> modifyIORef' eventsRef (ev :)
              , interpEvaluate = evalAction
              }
            config = goalAgentConfig mockIOEnv "sys" (Just 5) Nothing
        runGoalWorker mockAlgebra config "file exists" [] (\ev -> modifyIORef' eventsRef (ev :))
        events <- readIORef eventsRef
        take 1 events `shouldBe` [EvDone "Created the file."]
        [e | e@EvError{} <- events] `shouldBe` []

      it "ends a goal run stopped by the turn limit in a stopped state, not done" $ do
        mockIOEnv <- newIOEnv "test" "test-model" "/tmp" False
        eventsRef <- newIORef []
        let call = ToolCall "c1" "read_file" "{}"
            promptAction _ _ = pure $ Right (AssistantResponse Nothing [call] Nothing)
            mockAlgebra = (ioAlgebra mockIOEnv)
              { interpPrompt   = promptAction
              , interpTool     = \_ -> pure (ToolSuccess "ok")
              , interpLog      = \ev -> modifyIORef' eventsRef (ev :)
              }
            config = goalAgentConfig mockIOEnv "sys" (Just 2) Nothing
        runGoalWorker mockAlgebra config "never finishes" [] (\ev -> modifyIORef' eventsRef (ev :))
        events <- readIORef eventsRef
        take 1 events `shouldBe` [EvError "Agent reached maximum turn limit of 2."]
        [e | e@EvDone{} <- events] `shouldBe` []


    describe "Built-in Slash Commands" $ do
      it "registers all standard built-in slash commands" $ do
        let expected =
              [ "/clear", "/help", "/cost", "/compact", "/goal", "/exit", "/quit"
              , "/model", "/effort", "/config", "/context", "/resume", "/plan", "/diff"
              , "/tasks", "/theme", "/status", "/memory", "/init", "/permissions"
              , "/fewer-permission-prompts", "/doctor", "/copy", "/reload-skills"
              , "/mcp", "/plugin"
              ]
        mapM_ (\cmd -> cmd `shouldSatisfy` (`elem` builtinCommands)) expected

      it "handles /exit and /quit by emitting ActionQuit" $ do
        let (sExit, aExit) = updateTui (EvSubmit "/exit") baseState
        tsShouldQuit sExit `shouldBe` True
        aExit `shouldBe` [ActionQuit]

        let (sQuit, aQuit) = updateTui (EvSubmit "/quit") baseState
        tsShouldQuit sQuit `shouldBe` True
        aQuit `shouldBe` [ActionQuit]

      it "opens the model picker and leaves the selection unchanged until activation" $ do
        let (queried, queryActions) = updateTui (EvSubmit "/model") baseState
        tsPicker queried `shouldBe` Just (PickModel "" 0)
        queryActions `shouldBe` [ActionDiscoverModels]
        let (switching, switchActions) = updateTui (EvSubmit "/model xai grok-model") baseState
        tsModelName switching `shouldBe` tsModelName baseState
        switchActions `shouldBe` [ActionSelectModel (ModelTarget InterfaceXAI "grok-model")]

      it "handles /config" $ do
        let (s, _) = updateTui (EvSubmit "/config") baseState
        tsHistory s `shouldSatisfy` \h -> any (\case DiNotice n -> "Configuration:" `T.isInfixOf` n; _ -> False) h

      it "handles /context" $ do
        let (s, _) = updateTui (EvSubmit "/context") baseState
        tsHistory s `shouldSatisfy` \h -> any (\case DiNotice n -> "Context tokens:" `T.isInfixOf` n; _ -> False) h

      it "handles /plan mode" $ do
        let (s, _) = updateTui (EvSubmit "/plan") baseState
        tsHistory s `shouldContain` [DiNotice "Plan mode activated. Read-only actions allowed."]

      it "runs git for /diff instead of reporting a fabricated result (Issue #155)" $ do
        let (s, actions) = updateTui (EvSubmit "/diff") baseState
        actions `shouldBe` [ActionShowDiff]
        tsHistory s `shouldBe` []

        let shown = applySlashCommandResult (DiffResult (Right "diff --git a/f b/f\n+added\n")) s
        tsHistory shown `shouldBe` [DiNotice "Diff against HEAD:\ndiff --git a/f b/f\n+added"]

        let clean = applySlashCommandResult (DiffResult (Right "")) s
        tsHistory clean `shouldBe` [DiNotice "Diff: no changes to tracked files against HEAD."]

        let failed = applySlashCommandResult (DiffResult (Left "fatal: not a git repository")) s
        tsHistory failed `shouldBe` [DiNotice "Diff unavailable: fatal: not a git repository"]

      it "reports the task_list tool's output for /tasks (Issue #155)" $ do
        let (s, actions) = updateTui (EvSubmit "/tasks") baseState
        actions `shouldBe` [ActionListTasks]
        tsHistory s `shouldBe` []

        _ <- executeTaskCreate "/tmp" (TaskCreateArgs "issue-155-task" Nothing)
        listed <- executeTaskList "."
        let shown = applySlashCommandResult (TaskListResult (toolResultToText listed)) s
        toolResultToText listed `shouldSatisfy` T.isInfixOf "issue-155-task"
        tsHistory shown `shouldBe` [DiNotice ("Tasks:\n" <> T.stripEnd (toolResultToText listed))]

      it "reports the active theme and source for /theme (Issue #155)" $ do
        let (sNone, _) = updateTui (EvSubmit "/theme") baseState
        tsHistory sNone `shouldBe` [DiNotice "Theme: dark (default)."]

        let lightFromSettings = baseState
              { tsTheme = Just "light"
              , tsActiveTheme = LightTheme
              , tsThemeSource = ThemeFromSettings
              }
            (sLight, _) = updateTui (EvSubmit "/theme") lightFromSettings
        tsHistory sLight `shouldBe` [DiNotice "Theme: light (from settings)."]

        let (sUnknown, _) = updateTui (EvSubmit "/theme") baseState { tsTheme = Just "solarized" }
        tsHistory sUnknown `shouldBe` [DiNotice "Theme: dark (default); unrecognized settings value \"solarized\" (use dark, light, or auto)."]

      it "points /resume at the CLI flags that actually resume a session (Issue #155)" $ do
        let (s, actions) = updateTui (EvSubmit "/resume") baseState
        actions `shouldBe` []
        tsHistory s `shouldSatisfy` \h -> any (\case DiNotice n -> "--continue" `T.isInfixOf` n && "--session-id" `T.isInfixOf` n; _ -> False) h

      it "handles /status" $ do
        forM_ [(Nothing, "/∞"), (Just 3, "/3")] $ \(limit, suffix) -> do
          let (s, _) = updateTui (EvSubmit "/status") (baseState {tsMaxTurns = limit})
          tsHistory s `shouldSatisfy` any (\case DiNotice n -> suffix `T.isSuffixOf` n; _ -> False)

      it "handles /memory and /init" $ do
        let (sMem, _) = updateTui (EvSubmit "/memory") baseState
        tsHistory sMem `shouldContain` [DiNotice "Project memory: no instructions were inlined at launch."]

        let (sLoaded, _) = updateTui (EvSubmit "/memory") baseState { tsProjectInstructions = Just "CLAUDE.md" }
        tsHistory sLoaded `shouldContain` [DiNotice "Project memory: CLAUDE.md was loaded into the system prompt at launch."]

        let (sInit, initActions) = updateTui (EvSubmit "/init") baseState
        tsHistory sInit `shouldBe` []
        inputText sInit `shouldBe` ""
        tsPromptHistory sInit `shouldBe` Seq.singleton "/init"
        initActions `shouldBe` [ActionInitializeProject]

        let initialized = applyProjectInitializationResult ProjectInitialized sInit
        tsHistory initialized `shouldContain` [DiNotice "Initialized CLAUDE.md guidelines template."]

        let existing = applyProjectInitializationResult ProjectAlreadyPresent sInit
        tsHistory existing `shouldContain` [DiNotice "CLAUDE.md already exists; left it unchanged."]

        let failed = applyProjectInitializationResult (ProjectInitializationFailed "Could not create CLAUDE.md: permission denied") sInit
        tsHistory failed `shouldContain` [DiNotice "Error: Could not create CLAUDE.md: permission denied"]

      it "handles /permissions and /fewer-permission-prompts" $ do
        let (sPerm, _) = updateTui (EvSubmit "/permissions") baseState
        tsHistory sPerm `shouldContain` [DiNotice "Permissions policy: default"]

        let (sFew, _) = updateTui (EvSubmit "/fewer-permission-prompts") baseState
        tsHistory sFew `shouldContain` [DiNotice "Permissions set to acceptEdits: Auto-approving file edits."]

      it "handles /doctor, /copy, /reload-skills, /mcp, and /plugin" $ do
        let (sDoc, _) = updateTui (EvSubmit "/doctor") baseState
        tsHistory sDoc `shouldContain` [DiNotice "/doctor is not implemented: no health checks were run."]

        let (sCopy, copyActions) = updateTui (EvSubmit "/copy") baseState
        copyActions `shouldBe` []
        tsHistory sCopy `shouldContain` [DiNotice "Nothing to copy: there is no assistant response yet."]

        let (sMcp, _) = updateTui (EvSubmit "/mcp") baseState
        tsHistory sMcp `shouldContain` [DiNotice "/mcp is not implemented: Hach does not connect to MCP servers yet."]

        let (sPlug, _) = updateTui (EvSubmit "/plugin") baseState
        tsHistory sPlug `shouldContain` [DiNotice "/plugin is not implemented: Hach has no plugin system yet."]

      it "re-reads the current workspace's skills for /reload-skills (Issue #273)" $ do
        let sandbox = "dist-newstyle/test-sandbox-reload-skills"
            startup = sandbox </> "startup"
            worktree = sandbox </> "worktree"
            writeSkill workspace name = do
              let dir = workspace </> ".claude" </> "skills" </> name
              createDirectoryIfMissing True dir
              TIO.writeFile (dir </> "SKILL.md")
                ("---\nname: " <> T.pack name <> "\ndescription: d\n---\nbody")
        createDirectoryIfMissing True startup
        createDirectoryIfMissing True worktree
        flip finally (removeDirectoryRecursive sandbox) $ do
          ioEnv <- newIOEnv "test" "test-model" startup False
          initial <- reloadSkills ioEnv
          let st0 = applySlashCommandResult initial baseState
          Map.member "added-mid-session" (tsSkills st0) `shouldBe` False

          writeSkill startup "added-mid-session"
          let (sSubmitted, actions) = updateTui (EvSubmit "/reload-skills") st0
          actions `shouldBe` [ActionReloadSkills]
          reloaded <- reloadSkills ioEnv
          let sReloaded = applySlashCommandResult reloaded sSubmitted
          Map.member "added-mid-session" (tsSkills sReloaded) `shouldBe` True
          tsHistory sReloaded `shouldContain`
            [DiNotice ("Skills reloaded: " <> T.pack (show (Map.size (tsSkills sReloaded))) <> " available")]
          Map.size (tsSkills sReloaded) `shouldBe` Map.size (tsSkills st0) + 1

          writeSkill worktree "worktree-only"
          writeIORef (ioCurrentWorkspace ioEnv) worktree
          inWorktree <- reloadSkills ioEnv
          let sWorktree = applySlashCommandResult inWorktree sReloaded
          Map.member "worktree-only" (tsSkills sWorktree) `shouldBe` True
          Map.member "added-mid-session" (tsSkills sWorktree) `shouldBe` False

      it "copies the last assistant response with /copy (Issue #155)" $ do
        let withReply = baseState
              { tsTranscript = transcriptFromList [ DiUser "first", DiAssistant "old reply"
                  , DiUser "second", DiAssistant "latest reply", DiNotice "done"
                  ]
              }
            (s, actions) = updateTui (EvSubmit "/copy") withReply
        actions `shouldBe` [ActionCopyToClipboard "latest reply"]
        tsHistory s `shouldBe` tsHistory withReply

        tsHistory (applySlashCommandResult (ClipboardResult (Right 12)) s)
          `shouldContain` [DiNotice "Copied last response to clipboard (12 characters)."]
        tsHistory (applySlashCommandResult (ClipboardResult (Left "no clipboard tool found")) s)
          `shouldContain` [DiNotice "Copy failed: no clipboard tool found"]

    describe "CLI Initial Prompt Launch (initialTuiLaunch)" $ do
      it "checks availability before activating an initial /goal" $ do
        let (s, actions) = initialTuiLaunch (Just "/goal all tests green") baseState
        actions `shouldBe` [ActionSetGoal "all tests green"]
        tsGoalState s `shouldBe` Nothing

      it "dispatches no actions and updates UI when CLI initial prompt is /help" $ do
        let (s, actions) = initialTuiLaunch (Just "/help") baseState
        actions `shouldBe` []
        tsShowHelp s `shouldBe` True

      it "dispatches ActionQuit when CLI initial prompt is /quit" $ do
        let (_, actions) = initialTuiLaunch (Just "/quit") baseState
        actions `shouldBe` [ActionQuit]

      it "dispatches ActionRunAgent when CLI initial prompt is standard text" $ do
        let (_, actions) = initialTuiLaunch (Just "investigate memory usage") baseState
        actions `shouldBe` [ActionRunAgent "investigate memory usage"]

      it "returns empty actions for Nothing or whitespace prompt" $ do
        let (_, a1) = initialTuiLaunch Nothing baseState
        a1 `shouldBe` []
        let (_, a2) = initialTuiLaunch (Just "   ") baseState
        a2 `shouldBe` []

    describe "buildTuiSystemPrompt" $ do
      let tuiSandbox = "dist-newstyle/test-sandbox-tui-prompt"
      around_ (\action -> do
        createDirectoryIfMissing True tuiSandbox
        action
        removeDirectoryRecursive tuiSandbox) $ do
        it "builds base prompt when no guidelines or extra prompt" $ do
          prompt <- buildTuiSystemPrompt tuiSandbox Nothing
          prompt `shouldSatisfy` ("expert autonomous coding assistant" `T.isInfixOf`)

        it "appends custom instructions when optAppendSystemPrompt is passed" $ do
          prompt <- buildTuiSystemPrompt tuiSandbox (Just "Always reply in uppercase")
          prompt `shouldSatisfy` ("expert autonomous coding assistant" `T.isInfixOf`)
          prompt `shouldSatisfy` ("Always reply in uppercase" `T.isInfixOf`)

        it "combines AGENT.md guidelines and optAppendSystemPrompt" $ do
          TIO.writeFile (tuiSandbox </> "AGENT.md") "Follow strict types."
          prompt <- buildTuiSystemPrompt tuiSandbox (Just "Reply in JSON only")
          prompt `shouldSatisfy` ("Follow strict types." `T.isInfixOf`)
          prompt `shouldSatisfy` ("Reply in JSON only" `T.isInfixOf`)

    describe "Long Transcript Indexing and Windowed Rendering (Issue #300)" $ do
      let freshState = initialTuiState "test-model" Nothing
          mkTurn i =
            let cid = "call-" <> T.pack (show i)
                tc = ToolCall cid "list_dir" ("{\"turn\":" <> T.pack (show i) <> "}")
            in [ EvTurnStart i
               , EvLLMResponse (Just ("msg-" <> T.pack (show i))) [tc] Nothing
               , EvToolCall "list_dir" ("{\"turn\":" <> T.pack (show i) <> "}")
               , EvToolResult "list_dir" (ToolSuccess ("ok-" <> T.pack (show i)))
               , EvTurnComplete i
               ]
          runTurns n =
            foldl (\s e -> let s' = handleAgentEvent e s in tsTranscript s' `seq` s')
                  freshState
                  (concatMap mkTurn [1..n])

      it "preserves chronological order, lifecycle transitions, and indexed toggle on long transcripts" $ do
        let st = runTurns 250
            items = transcriptItems (tsTranscript st)
        length items `shouldBe` 500
        transcriptToolCount (tsTranscript st) `shouldBe` 250
        tsSelectedToolIndex st `shouldBe` 249
        let toggled = toggleToolExpanded 120 st
            toggledCards = [tc | TiToolCard tc <- transcriptItems (tsTranscript toggled)]
        tcExpanded (toggledCards !! 120) `shouldBe` True
        tcExpanded (toggledCards !! 119) `shouldBe` False
        tcExpanded (toggledCards !! 121) `shouldBe` False

      it "renders the tail in either focus and reveals explicitly selected middle cards" $ do
        let st = runTurns 250
        forM_ [FocusInput, FocusTranscript] $ \area -> do
          let tailRows = renderTestRows (st { tsFocus = area }) (100, 30)
          any ("msg-250" `T.isInfixOf`) tailRows `shouldBe` True
          any ("msg-201" `T.isInfixOf`) tailRows `shouldBe` False
        let (midSelected, _) = updateTui (EvUserKey KeyEnter) (st { tsFocus = FocusTranscript, tsSelectedToolIndex = 120 })
            midRows = renderTestRows midSelected (100, 30)
        any ("ok-121" `T.isInfixOf`) midRows `shouldBe` True

      it "keeps event-update allocations linear and redraw allocations bounded in transcript length" $ do
        let measureAlloc act = do
              setAllocationCounter 0
              x <- act
              c <- getAllocationCounter
              pure (x, fromIntegral (-c) :: Double)
        (stSmall, evSmall) <- measureAlloc (pure $! runTurns 100)
        (stLarge, evLarge) <- measureAlloc (pure $! runTurns 1000)
        let evRatio = evLarge / max 1 evSmall
        evRatio `shouldSatisfy` (< 25.0)
        (_, rdSmall) <- measureAlloc (pure $! length (renderTestRows (stSmall { tsFocus = FocusInput }) (100, 30)))
        (_, rdLarge) <- measureAlloc (pure $! length (renderTestRows (stLarge { tsFocus = FocusInput }) (100, 30)))
        let rdRatio = rdLarge / max 1 rdSmall
        rdRatio `shouldSatisfy` (< 3.0)

    describe "Antigravity TUI streaming and capability guards" $ do
      let agyBase = (initialTuiState "gemini-4-neon-high" Nothing)
            { tsProviderCaps = providerCapabilities InterfaceAntigravity
            , tsProvider = InterfaceAntigravity
            }

      it "accumulates EvPartialResponse chunks and clears on EvLLMResponse, EvDone, and EvError" $ do
        let s1 = handleAgentEvent (EvPartialResponse "Hello ") (agyBase { tsStatus = StatusThinking })
            s2 = handleAgentEvent (EvPartialResponse "world") s1
        tsStreamingReply s2 `shouldBe` Just "Hello world"
        isTranscriptAppendingEvent (EvPartialResponse "x") `shouldBe` True

        let afterLlm = handleAgentEvent (EvLLMResponse (Just "Hello world") [ToolCall "c1" "view_file" "{}"] Nothing) s2
        tsStreamingReply afterLlm `shouldBe` Nothing

        let afterDone = handleAgentEvent (EvDone "final") s2
        tsStreamingReply afterDone `shouldBe` Nothing

        let afterErr = handleAgentEvent (EvError "boom") s2
        tsStreamingReply afterErr `shouldBe` Nothing

      it "commits non-empty streaming reply into transcript and conversation on Esc cancellation" $ do
        let (started, _) = updateTui (EvSubmit "explain") agyBase
            streaming = handleAgentEvent (EvPartialResponse "partial reply") started
            (cancelled, actions) = updateTui (EvUserKey KeyEsc) streaming
        actions `shouldBe` [ActionCancelAgent]
        tsStreamingReply cancelled `shouldBe` Nothing
        tsHistory cancelled `shouldContain` [TiAssistant "partial reply"]
        tsConversation cancelled `shouldBe`
          [UserMsg "explain", AssistantMsg (Just "partial reply") []]

      it "gates unsupported Hach-owned slash commands while delegating model selection" $ do
        forM_ ["/goal", "/goal ship it", "/goal clear"] $ \cmd -> do
          let (sGoal, aGoal) = updateTui (EvSubmit cmd) agyBase
          aGoal `shouldBe` []
          tsHistory sGoal `shouldContain`
            [DiNotice "/goal is not supported when Antigravity (agy) runs tools."]

        let (sCompact, aCompact) = updateTui (EvSubmit "/compact") agyBase
        aCompact `shouldBe` []
        tsHistory sCompact `shouldContain`
          [DiNotice "Context compaction is managed by Antigravity (agy) for this provider."]

        let (sPlan, aPlan) = updateTui (EvSubmit "/plan") agyBase
        aPlan `shouldBe` []
        tsPermissionMode sPlan `shouldBe` ModeDefault
        tsHistory sPlan `shouldContain`
          [DiNotice "Plan mode is not supported when Antigravity (agy) runs tools."]

        forM_ ["/permissions", "/fewer-permission-prompts"] $ \cmd -> do
          let (sPerm, aPerm) = updateTui (EvSubmit cmd) agyBase
          aPerm `shouldBe` []
          tsPermissionMode sPerm `shouldBe` ModeDefault
          tsHistory sPerm `shouldContain`
            [DiNotice "Permission rules are managed by Antigravity (agy) for this provider."]

        let (sModels, aModels) = updateTui (EvSubmit "/model") agyBase
        aModels `shouldBe` [ActionDiscoverModels]
        tsPicker sModels `shouldBe` Just (PickModel "" 0)

        let (sGoodModel, aGoodModel) = updateTui (EvSubmit "/model gemini-4-pro") agyBase
        aGoodModel `shouldBe` [ActionSelectModel (ModelTarget InterfaceAntigravity "gemini-4-pro")]
        tsModelName sGoodModel `shouldBe` "gemini-4-neon-high"

        let (sStatus, _) = updateTui (EvSubmit "/status") agyBase
        tsHistory sStatus `shouldSatisfy` any (\case DiNotice n -> "Tool runner: Antigravity (agy)" `T.isInfixOf` n; _ -> False)

        let (sConfig, _) = updateTui (EvSubmit "/config") agyBase
        tsHistory sConfig `shouldSatisfy` any (\case DiNotice n -> "Tool runner: Antigravity (agy)" `T.isInfixOf` n; _ -> False)
