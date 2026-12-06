{-# LANGUAGE OverloadedStrings #-}

-- | Render the real widget tree and measure rows in terminal columns.
module Hach.TUILayoutSpec (spec) where

import Hach.Inference (InferenceInterface(..), providerCapabilities)
import Hach.TUI.Types
import Hach.TUI.UI (drawUI, installWideGlyphWidths, tuiAttrMap, wideGlyphs)
import Hach.Types (GoalState(..), SessionTokenUsage(..), ToolResult(..), initialGoalState, initialSessionTokenUsage)
import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text.Encoding as TE
import qualified Brick.Main as M
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Vector as V
import Graphics.Text.Width (safeWcwidth)
import qualified Graphics.Vty.PictureToSpans as PTS
import qualified Graphics.Vty.Span as Span
import Test.Hspec

-- | A screen with unified transcript, including a tool card (which carries
-- the ⏺ bullet) and transcript panel label (💬). Parameterised over the turn
-- limit so both header forms are covered: a turn count, and the unlimited ∞.
sampleState :: Maybe Int -> TuiState
sampleState maxTurns = (initialTuiState "test/model" maxTurns)
  { tsCurrentTurn = 3
  , tsStatus      = StatusThinking
  , tsFocus       = FocusTranscript
  , tsTranscript  = transcriptFromList
      [ TiUser "hello"
      , TiAssistant "hi"
      , TiToolCard (ToolCard "call-1" "list_dir" "{\"path\":\".\"}" (Finished (ToolSuccess "ok")) False)
      , TiToolCard (ToolCard "call-2" "run_command" "{\"command\":\"wc -l ./src/Hach/Tools.hs\"}"
          (Finished (ToolSuccess "ok")) False)
      ]
  }

-- | Render the UI and flatten each row to the characters vty places, in vty's
-- own column order.
renderRows :: Maybe Int -> (Int, Int) -> [T.Text]
renderRows maxTurns = renderStateRows (sampleState maxTurns)

renderStateRows :: TuiState -> (Int, Int) -> [T.Text]
renderStateRows state region =
  let pic = M.renderWidget (Just tuiAttrMap) (drawUI state) region
  in map flattenRow (V.toList (PTS.displayOpsForPic pic region))
  where
    flattenRow = V.foldl' step ""
    step acc op = case op of
      Span.TextSpan _ _ _ t -> acc <> TL.toStrict t
      Span.Skip n           -> acc <> T.replicate n " "
      Span.RowEnd n         -> acc <> T.replicate n " "

-- | Width of a character as the *terminal* draws it: the glyphs the UI declares
-- wide take two columns, everything else takes vty's width.
terminalWidth :: Char -> Int
terminalWidth c
  | c `elem` wideGlyphs = 2
  | otherwise           = max 0 (safeWcwidth c)

borderGlyphs :: String
borderGlyphs = "│┃╎╏║╽╿┐┓╮┘┛╯┌┏╭└┗╰"

-- | Terminal columns at which a row places a vertical/corner border glyph.
borderColumns :: T.Text -> [Int]
borderColumns = reverse . snd . T.foldl' step (0, [])
  where
    step (col, acc) c =
      let acc' = if c `elem` borderGlyphs then col : acc else acc
      in (col + terminalWidth c, acc')

spec :: Spec
spec = do
  describe "installWideGlyphWidths" $ do
    it "gives the UI's wide glyphs their real two-column width" $ do
      installWideGlyphWidths
      map safeWcwidth wideGlyphs `shouldBe` map (const 2) wideGlyphs

    it "leaves other characters' widths alone" $ do
      installWideGlyphWidths
      map safeWcwidth "aX│─ ●✦⚙" `shouldBe` replicate 8 1
      safeWcwidth '\x4E16' `shouldBe` 2  -- CJK stays wide

    it "measures ⏺ as 1 column so tool card rows fill all terminal columns (Issue #435)" $ do
      installWideGlyphWidths
      safeWcwidth '\x23FA' `shouldBe` 1
      let rows = renderRows Nothing (120, 40)
          toolRows = filter (T.isInfixOf "⏺") rows
      toolRows `shouldNotBe` []
      mapM_ (\row -> T.length row `shouldBe` 120) toolRows

  describe "approval dialog" $ do
    mapM_ (\cols ->
      it ("shows the full long shell command before approval at " <> show cols <> " columns") $ do
        let command = "printf '%s\\n' '" <> T.replicate 7 "approval-width-probe-" <> "'; printf '%s\\n' 'TAIL-MARKER'"
            args = TE.decodeUtf8 (BL.toStrict (encode (object ["command" .= command])))
            state = (initialTuiState "test/model" Nothing)
              { tsPendingAsk = Just (PermissionPrompt 1 "run_command" args "Shell command requires approval") }
            rows = renderStateRows state (cols, 45)
        rows `shouldSatisfy` any (T.isInfixOf "TAIL-MARKER")
        rows `shouldSatisfy` any (T.isInfixOf "approve"))
      [80, 140, 240]

    it "preserves quoted spaces and explicit newlines in approval commands" $ do
      let command = "printf 'two  spaces'\necho '日本語'\necho TAIL-MARKER"
          args = TE.decodeUtf8 (BL.toStrict (encode (object ["command" .= command])))
          state = (initialTuiState "test/model" Nothing)
            { tsPendingAsk = Just (PermissionPrompt 1 "run_command" args "Needs approval") }
          rows = renderStateRows state (80, 24)
      mapM_ (\line -> rows `shouldSatisfy` any (T.isInfixOf line)) (T.lines command)

    it "keeps approval controls and a scroll hint visible for a screen-sized command" $ do
      let command = T.replicate 100 "echo line;\n" <> "echo TAIL-MARKER"
          args = TE.decodeUtf8 (BL.toStrict (encode (object ["command" .= command])))
          state = (initialTuiState "test/model" Nothing)
            { tsPendingAsk = Just (PermissionPrompt 2 "run_command" args "Shell command requires approval") }
          rows = renderStateRows state (80, 24)
      rows `shouldSatisfy` any (T.isInfixOf "approve")
      rows `shouldSatisfy` any (T.isInfixOf "scroll command")

  describe "session header" $ do
    it "elides a long wide-character model ID before hiding telemetry" $ do
      let state = initialTuiState ("fixture/" <> T.replicate 60 "東京") Nothing
          header = take 2 (renderStateRows state (120, 24))
      mapM_ (\label -> header `shouldSatisfy` any (T.isInfixOf label)) ["fixture/東京", "…", "turn:", "ctx:", "ses:"]

    it "preserves metadata positions when status and usage change" $ do
      let positions rows = mapM (location rows) ["model:", "turn:", "ctx:", "ses:"]
          location rows label = case [(row, T.length prefix) | (row, line) <- zip [0 :: Int ..] rows,
                                let (prefix, rest) = T.breakOn label line, not (T.null rest)] of
            first : _ -> Just first
            [] -> Nothing
      mapM_ (\name -> do
        let start = (initialTuiState name (Just 100)) { tsModelLimits = Map.singleton name 128000 }
            running status = start
              { tsStatus = status, tsUsageStatus = UsageMissing, tsCurrentTurn = 40, tsContextTokens = 123100
              , tsDisplayedSessionTokens = initialSessionTokenUsage { stuTotalTokens = 2100000 }
              }
            renderHeader state = take 2 (renderStateRows state (120, 24))
            idle = positions (renderHeader start)
        idle `shouldSatisfy` maybe False (const True)
        mapM_ (\status -> positions (renderHeader (running status)) `shouldBe` idle)
          [StatusThinking, StatusRunningTool "WebFetch", StatusFinished])
        ["fixture", T.replicate 100 "x"]

    it "keeps the model and populated telemetry readable at 80 columns" $ do
      let state = (initialTuiState "fixture" Nothing)
            { tsModelLimits = Map.singleton "fixture" 128000
            , tsContextTokens = 12300
            , tsDisplayedSessionTokens = initialSessionTokenUsage { stuTotalTokens = 235100 }
            , tsUsageStatus = UsageMissing
            }
          header = take 2 (renderStateRows state (80, 24))
      mapM_ (\label -> header `shouldSatisfy` any (T.isInfixOf label))
        ["model: fixture", "turn:", "ctx: 12.3k/128k", "[?]", "ses: 235.1k"]

    it "keeps a readable model when widening through the inline layout threshold" $ do
      let name = "provider/fixture"
          state = (initialTuiState name (Just 100))
            { tsModelLimits = Map.singleton name 128000
            , tsCurrentTurn = 40, tsContextTokens = 123100, tsUsageStatus = UsageMissing
            , tsDisplayedSessionTokens = initialSessionTokenUsage { stuTotalTokens = 2100000 }
            }
      mapM_ (\cols -> do
        let header = take 2 (renderStateRows state (cols, 24))
        mapM_ (\label -> header `shouldSatisfy` any (T.isInfixOf label))
          ["model: provider/fixture", "turn: 40/100", "ctx: 123.1k/128k (96%)", "[?]", "ses: 2.1M"])
        [107..135]

    it "keeps status visible before optional metadata on narrow screens" $ do
      let state = (sampleState Nothing) { tsStatus = StatusFinished }
      mapM_ (\cols -> head (renderStateRows state (cols, 14)) `shouldSatisfy` T.isInfixOf "✔ ready") [30, 40, 90]

    it "does not append a clipped help hint to the session status" $ do
      let state = (initialTuiState "fixture" Nothing) { tsStatus = StatusFinished, tsCurrentTurn = 1 }
          header = head (renderStateRows state (90, 24))
      header `shouldNotSatisfy` T.isInfixOf "readypress"

  describe "full-width transcript bands" $ do
    mapM_ (\cols -> it ("draws edge-to-edge rules without side walls at " <> show cols <> " columns") $ do
      let rows = renderRows Nothing (cols, 40)
      rows `shouldContain` [T.replicate cols "─"]
      rows `shouldSatisfy` any (T.isInfixOf "hello")
      mapM_ (\row -> do
        sum (map terminalWidth (T.unpack row)) `shouldBe` cols
        borderColumns row `shouldSatisfy` all (`notElem` [0, cols - 1])) rows)
      [40, 80, 120, 259]

  describe "help overlay" $ do
    it "leaves the base layout visible around the box" $ do
      let state = (initialTuiState "test/model" Nothing) { tsShowHelp = True }
          rows = renderStateRows state (100, 40)
      mapM_ (\label -> rows `shouldSatisfy` any (T.isInfixOf label))
        ["Agent Keyboard Guide", "model:", "Transcript", "Prompt"]

    it "wraps long lines instead of clipping them at narrow widths" $ do
      let state = (initialTuiState "test/model" Nothing) { tsShowHelp = True }
          rows = renderStateRows state (55, 40)
      rows `shouldSatisfy` any (T.isInfixOf "Quit the application")
      rows `shouldSatisfy` any (T.isInfixOf "immediately")
      rows `shouldSatisfy` any (T.isInfixOf "Accept a /skill")
      rows `shouldSatisfy` any (T.isInfixOf "else switch focus")

  describe "approval overlay" $ do
    it "leaves the base layout visible around the box" $ do
      let state = (initialTuiState "test/model" Nothing)
            { tsPendingAsk = Just (PermissionPrompt 1 "run_command" "{\"command\":\"ls\"}" "Shell command requires approval") }
          rows = renderStateRows state (100, 40)
      mapM_ (\label -> rows `shouldSatisfy` any (T.isInfixOf label))
        ["Approval required", "model:", "Prompt"]

  describe "small terminals" $ do
    it "keeps complete help and quit hints at 36 columns" $ do
      let footer = last (renderStateRows (initialTuiState "fixture" Nothing) (36, 12))
      mapM_ (\label -> footer `shouldSatisfy` T.isInfixOf label) ["F1 help", "^Q quit"]

    it "keeps the active goal timer beside help and quit at 36 columns" $ do
      let goal = (initialGoalState "finish") { gsElapsedSeconds = 70 }
          state = (initialTuiState "fixture" Nothing) { tsGoalState = Just goal }
          footer = last (renderStateRows state (36, 12))
      mapM_ (\label -> footer `shouldSatisfy` T.isInfixOf label) ["goal 1m 10s", "F1 help", "^Q quit"]

    it "does not drop the Send hint on widening from 47 to 48 columns" $ do
      let goal = (initialGoalState "finish") { gsElapsedSeconds = 610 }
          state = (initialTuiState "fixture" Nothing) { tsGoalState = Just goal }
      mapM_ (\cols -> do
        let footer = last (renderStateRows state (cols, 12))
        mapM_ (\label -> footer `shouldSatisfy` T.isInfixOf label) ["goal 10m 10s", "↵ send", "F1 help", "^Q quit"])
        [47, 48]

    it "keeps the prompt input visible at 14 rows" $ do
      let rows = renderStateRows (sampleState (Just 10)) (80, 14)
      rows `shouldSatisfy` any (T.isInfixOf "Type a task prompt")

    it "keeps the prompt input visible at 10 rows" $ do
      let rows = renderStateRows (sampleState (Just 10)) (30, 10)
      rows `shouldSatisfy` any (T.isInfixOf "Type a task prompt")

  describe "glyph inventory" $ do
    it "renders no unclassified double-width glyph" $ do
      let chars = nub (concatMap T.unpack
                        (renderRows (Just 10) (259, 54) ++ renderRows Nothing (259, 54)))
          -- every glyph the UI is allowed to draw, all of them one column
          -- wide apart from those declared in 'wideGlyphs'
          known = wideGlyphs ++ " —…·•↵⇄⇥⎿⏺│─┌┐└┘"
                             ++ "━┃┏┓┗┛╭╮╯╰"
                             ++ "▸◌●⚙✓✔✖✦✻❯∞"
          stray = sort [c | c <- chars, c > '\x7F', c `notElem` known]
      stray `shouldBe` []

  describe "antigravity TUI layout" $ do
    it "displays the 9-column agy runner badge in the header without shifting telemetry" $ do
      let agyCaps = providerCapabilities InterfaceAntigravity
          stdState = (sampleState (Just 10))
            { tsModelLimits = Map.singleton "test/model" 128000
            , tsContextTokens = 12300
            }
          agyState = stdState { tsProviderCaps = agyCaps }
          stdHeader = take 2 (renderStateRows stdState (120, 24))
          agyHeader = take 2 (renderStateRows agyState (120, 24))
          colOf label rows = case [(row, T.length prefix) | (row, line) <- zip [0 :: Int ..] rows,
                                   let (prefix, rest) = T.breakOn label line, not (T.null rest)] of
            first : _ -> Just first
            [] -> Nothing
      agyHeader `shouldSatisfy` any (T.isInfixOf " ✻ agy   ")
      agyHeader `shouldNotSatisfy` any (T.isInfixOf " ✻ agent ")
      map (`colOf` agyHeader) ["model:", "turn:", "ctx:", "ses:"]
        `shouldBe` map (`colOf` stdHeader) ["model:", "turn:", "ctx:", "ses:"]

    it "renders streaming reply text only when viewing the transcript tail" $ do
      let historyItems = concatMap (\i -> [TiUser ("q" <> T.pack (show i)), TiAssistant ("a" <> T.pack (show i))]) [1 :: Int .. 50]
          base = (initialTuiState "gemini-4-neon-high" Nothing)
            { tsProviderCaps = providerCapabilities InterfaceAntigravity
            , tsStatus = StatusThinking
            , tsTranscript = transcriptFromList (historyItems ++ [TiUser "second"])
            , tsStreamingReply = Just "streaming chunk now"
            }
          tailRows = renderStateRows base (100, 24)
          scrolledOffTail = base
            { tsTranscriptScrollMode = BrowseHistory
            , tsHistoryWindow = TranscriptWindow 0 40
            }
          browseRows = renderStateRows scrolledOffTail (100, 24)
      tailRows `shouldSatisfy` any (T.isInfixOf "streaming chunk now")
      browseRows `shouldNotSatisfy` any (T.isInfixOf "streaming chunk now")

    it "titles the permission overlay for Antigravity when an external agent requests approval" $ do
      let ask = PermissionPrompt 1 "run_command" "{\"command\":\"ls\"}" "Antigravity (agy) requests permission"
          agyAsk = (initialTuiState "gemini-4-neon-high" Nothing)
            { tsProviderCaps = providerCapabilities InterfaceAntigravity
            , tsPendingAsk = Just ask
            }
          stdAsk = (initialTuiState "test/model" Nothing) { tsPendingAsk = Just ask }
      renderStateRows agyAsk (100, 30) `shouldSatisfy` any (T.isInfixOf "Antigravity approval required")
      renderStateRows stdAsk (100, 30) `shouldSatisfy` any (T.isInfixOf "Approval required")
      renderStateRows stdAsk (100, 30) `shouldNotSatisfy` any (T.isInfixOf "Antigravity approval required")
