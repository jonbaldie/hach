{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.TUI.UI
  ( drawUI
  , tuiAttrMap
  , formatTokens
  , formatCompactLimit
  , formatToolTarget
  , renderTokensDisplay
  , tokenWarnAttr
  , tokenCritAttr
  , renderMaxTurns
  , transcriptWindow
  , revealSelectedToolWindow
  , transcriptWindowStep
  , promptWrapWidth
  , Name(..)
  , wideGlyphs
  , installWideGlyphWidths
  ) where

import Hach.Logout (logoutLabel)
import qualified Data.List.NonEmpty as NonEmpty
import Hach.Inference (ProviderCapabilities(..), interfaceName)
import Hach.TUI.Models
import Hach.TUI.Prompt (PromptBuffer, displayColWidth, displayWidth, expandPromptTabs, promptLength, promptWindow)
import Hach.TUI.Types
import Hach.Tools (TaskCreateArgs(..), parseTaskCreateArgs, resolveToolIdentity, toolTarget)
import Hach.Types (externalAgentConfig, externalAgentName, GoalState(..), SessionTokenUsage(..), ToolCall(..), ToolExecutionOwner(..), ToolResult(..), contextSaturationPercent, effortLevelName, goalDurationText)
import Brick
import Brick.Widgets.Border
import Brick.Widgets.Border.Style
import Brick.Widgets.Center
import Control.Exception (handle)
import Data.Char (ord)
import Data.List (find, intersperse)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Graphics.Vty as Vty
import Lens.Micro ((&), (.~), (^.))
import Text.Printf (printf)
import Graphics.Vty.UnicodeWidthTable.Install (TableInstallException, installUnicodeWidthTable)
import Graphics.Vty.UnicodeWidthTable.Types (UnicodeWidthTable(..), WidthTableRange(..))

data Name
  = VpTranscript
  | VpTranscriptCache
  | LatestButton
  | VpInput
  | VpHelp
  | VpApproval !Int
  | ModelSearch
  deriving (Show, Eq, Ord)

--------------------------------------------------------------------------------
-- Glyph Widths
--------------------------------------------------------------------------------

-- | Glyphs used below that terminals draw two columns wide.
--
-- Vty 6.6 ships a character-width table predating Unicode 9, so it measures
-- each of these as one column. Every widget vty places after one of them on the
-- same row therefore lands one column left of where the terminal actually draws
-- it, which knocks the panel borders out of alignment on exactly those rows.
--
-- Keep this list in sync with the glyphs used in this module: any character
-- with East_Asian_Width W/F or Emoji_Presentation=Yes belongs here.
wideGlyphs :: [Char]
wideGlyphs =
  [ '\x1F4AC'  -- SPEECH BALLOON, in the Transcript border label
  ]

-- | Teach vty the real terminal width of 'wideGlyphs'. Must run before the
-- first render. Characters absent from the override keep their built-in width.
--
-- Vty's width table is process-global and installable only once, so a repeat
-- call throws; the first install has already taken effect, and a failure here
-- costs alignment rather than correctness, so it must not take down the TUI.
installWideGlyphWidths :: IO ()
installWideGlyphWidths =
  handle ignoreInstallFailure $
    installUnicodeWidthTable $ UnicodeWidthTable
      [ WidthTableRange (fromIntegral (ord c)) 1 2 | c <- wideGlyphs ]
  where
    ignoreInstallFailure :: TableInstallException -> IO ()
    ignoreInstallFailure _ = pure ()

--------------------------------------------------------------------------------
-- Theme Attributes (Claude Code / AGY CLI Style)
--------------------------------------------------------------------------------

brandAttr, modelAttr, turnAttr, tokenAttr, tokenWarnAttr, tokenCritAttr, dimAttr :: AttrName
brandAttr     = attrName "brand"
modelAttr     = attrName "model"
turnAttr      = attrName "turn"
tokenAttr     = attrName "token"
tokenWarnAttr = attrName "tokenWarn"
tokenCritAttr = attrName "tokenCrit"
dimAttr       = attrName "dim"

statusIdleAttr, statusThinkingAttr, statusRunningAttr, statusErrorAttr :: AttrName
statusIdleAttr     = attrName "statusIdle"
statusThinkingAttr = attrName "statusThinking"
statusRunningAttr  = attrName "statusRunning"
statusErrorAttr    = attrName "statusError"

userAttr, userPromptAttr, userTextAttr :: AttrName
userAttr       = attrName "user"
userPromptAttr = attrName "userPrompt"
userTextAttr   = attrName "userText"

asstAttr, asstTextAttr, codeBlockAttr :: AttrName
asstAttr     = attrName "assistant"
asstTextAttr = attrName "assistantText"
codeBlockAttr = attrName "codeBlock"

sysAttr, noticeAttr :: AttrName
sysAttr    = attrName "system"
noticeAttr = attrName "notice"

toolIconAttr, toolNameAttr, toolTargetAttr, toolSuccessAttr, toolErrorAttr :: AttrName
toolIconAttr    = attrName "toolIcon"
toolNameAttr    = attrName "toolName"
toolTargetAttr  = attrName "toolTarget"
toolSuccessAttr = attrName "toolSuccess"
toolErrorAttr   = attrName "toolError"

shortcutKeyAttr, activeBorderAttr, inactiveBorderAttr :: AttrName
shortcutKeyAttr    = attrName "shortcutKey"
activeBorderAttr   = attrName "activeBorder"
inactiveBorderAttr = attrName "inactiveBorder"

tuiAttrMap :: AttrMap
tuiAttrMap = attrMap Vty.defAttr
  [ (brandAttr,          Vty.withStyle (fg (Vty.rgbColor (249 :: Int) (115 :: Int) (22 :: Int))) Vty.bold)  -- Claude Warm Amber/Orange
  , (modelAttr,          Vty.withStyle (fg (Vty.rgbColor (192 :: Int) (132 :: Int) (252 :: Int))) Vty.bold)  -- Lavender / Purple
  , (turnAttr,           fg (Vty.rgbColor (251 :: Int) (191 :: Int) (36 :: Int)))                            -- Gold
  , (tokenAttr,          Vty.withStyle (fg (Vty.rgbColor (56 :: Int) (189 :: Int) (248 :: Int))) Vty.bold)  -- Electric Sky Blue
  , (tokenWarnAttr,      Vty.withStyle (fg (Vty.rgbColor (251 :: Int) (191 :: Int) (36 :: Int))) Vty.bold)  -- Amber Warning (>80%)
  , (tokenCritAttr,      Vty.withStyle (fg (Vty.rgbColor (248 :: Int) (113 :: Int) (113 :: Int))) Vty.bold)  -- Coral/Red Critical (>90%)
  , (dimAttr,            fg (Vty.rgbColor (100 :: Int) (116 :: Int) (139 :: Int)))                           -- Slate Gray
  , (statusIdleAttr,     Vty.withStyle (fg (Vty.rgbColor (52 :: Int) (211 :: Int) (153 :: Int))) Vty.bold)  -- Mint Green
  , (statusThinkingAttr, Vty.withStyle (fg (Vty.rgbColor (251 :: Int) (191 :: Int) (36 :: Int))) Vty.bold)  -- Amber
  , (statusRunningAttr,  Vty.withStyle (fg (Vty.rgbColor (56 :: Int) (189 :: Int) (248 :: Int))) Vty.bold)  -- Sky Blue
  , (statusErrorAttr,    Vty.withStyle (fg (Vty.rgbColor (248 :: Int) (113 :: Int) (113 :: Int))) Vty.bold)  -- Coral Red
  , (userPromptAttr,     Vty.withStyle (fg (Vty.rgbColor (56 :: Int) (189 :: Int) (248 :: Int))) Vty.bold)  -- Vibrant Cyan
  , (userAttr,           Vty.withStyle (fg (Vty.rgbColor (241 :: Int) (245 :: Int) (249 :: Int))) Vty.bold)  -- Crisp White
  , (userTextAttr,       fg (Vty.rgbColor (248 :: Int) (250 :: Int) (252 :: Int)))                            -- High Contrast White
  , (asstAttr,           Vty.withStyle (fg (Vty.rgbColor (249 :: Int) (115 :: Int) (22 :: Int))) Vty.bold)  -- Warm Claude Accent
  , (asstTextAttr,       fg (Vty.rgbColor (226 :: Int) (232 :: Int) (240 :: Int)))                            -- Soft Off-White
  , (codeBlockAttr,      fg (Vty.rgbColor (148 :: Int) (163 :: Int) (184 :: Int)))                           -- Code Slate
  , (sysAttr,            fg (Vty.rgbColor (251 :: Int) (191 :: Int) (36 :: Int)))                            -- Amber Notice
  , (noticeAttr,         Vty.withStyle (fg (Vty.rgbColor (248 :: Int) (113 :: Int) (113 :: Int))) Vty.bold)  -- Alert Red
  , (toolIconAttr,       Vty.withStyle (fg (Vty.rgbColor (129 :: Int) (140 :: Int) (248 :: Int))) Vty.bold)  -- Electric Violet
  , (toolNameAttr,       Vty.withStyle (fg (Vty.rgbColor (199 :: Int) (210 :: Int) (254 :: Int))) Vty.bold)  -- Soft Indigo
  , (toolTargetAttr,     fg (Vty.rgbColor (253 :: Int) (224 :: Int) (71 :: Int)))                            -- Soft Yellow
  , (toolSuccessAttr,    Vty.withStyle (fg (Vty.rgbColor (52 :: Int) (211 :: Int) (153 :: Int))) Vty.bold)  -- Emerald
  , (toolErrorAttr,      Vty.withStyle (fg (Vty.rgbColor (248 :: Int) (113 :: Int) (113 :: Int))) Vty.bold)  -- Coral
  , (shortcutKeyAttr,    Vty.withStyle (fg (Vty.rgbColor (241 :: Int) (245 :: Int) (249 :: Int))) Vty.bold)  -- White
  , (activeBorderAttr,   Vty.withStyle (fg (Vty.rgbColor (56 :: Int) (189 :: Int) (248 :: Int))) Vty.bold)  -- Glowing Cyan
  , (inactiveBorderAttr, fg (Vty.rgbColor (51 :: Int) (65 :: Int) (85 :: Int)))                            -- Muted Slate
  ]

--------------------------------------------------------------------------------
-- Main Layout
--------------------------------------------------------------------------------

-- | Draw the full TUI layout.
drawUI :: TuiState -> [Widget Name]
drawUI state@TuiState{..} =
  case tsPendingAsk of
    Just prompt -> [permissionOverlay (pcToolOwner tsProviderCaps) prompt, baseLayout state]
    Nothing | Just picker <- tsPicker -> [pickerOverlay state picker, baseLayout state]
    Nothing | tsShowHelp -> [helpOverlay, baseLayout state]
    Nothing -> [baseLayout state]

pickerOverlay :: TuiState -> SessionPicker -> Widget Name
pickerOverlay state picker = Widget Greedy Greedy $ do
  ctx <- getContext
  let width = max 1 (min 86 (ctx ^. availWidthL - 4))
      rowLimit = max 1 (min 12 (ctx ^. availHeightL - 10))
      active = tuiModelTarget state
      current = "Current " <> targetLabel active <> "  •  " <> maybe "default effort" effortLevelName (tsEffort state)
      favorite target = if target `elem` tsModelFavorites state then "* " else "  "
      modelRow (ManualModel iface) = "  " <> interfaceName iface <> "  Enter model ID"
      modelRow (ListedModel target label) =
        favorite target <> targetLabel target <> maybe "" ("  " <>) label
          <> if target == active then "  (current)" else ""
      effortRow = maybe "Provider default" effortLevelName
      (title, header, input, rows, index, help) = case picker of
        PickModel query selected ->
          let value = "Search " <> T.takeEnd (max 0 (width - 8)) query
              search = showCursor ModelSearch (Location (min (width - 1) (displayWidth value), 0)) (txt value)
              hints = if tsDiscoveringModels state then "Discovering models…  " else ""
          in ("Models", current, search, map modelRow (tuiModelChoices state query), selected,
                hints <> "Enter select  •  Tab favorite  •  Esc close")
        PickEffort selected ->
          ("Reasoning effort", current, emptyWidget, map effortRow (tuiEffortChoices state), selected, "Enter apply  •  Esc close")
        PickLogout providers selected ->
          ("Sign out", "Choose a provider", emptyWidget, map logoutLabel (NonEmpty.toList providers),
            selected, "↑/↓ choose  •  Enter sign out  •  Esc close")
      start = max 0 (index - rowLimit + 1)
      renderRow (i, label) = withAttr (if i == index then activeBorderAttr else dimAttr) $
        txt (elideDisplay width ((if i == index then "> " else "  ") <> label))
      visibleModels = take rowLimit (drop start (zip [0..] rows))
      results = if null rows then [withAttr dimAttr (txt "No matching models")] else map renderRow visibleModels
  render $ centerLayer $ withBorderStyle unicodeBold $ withAttr activeBorderAttr $
    borderWithLabel (withAttr brandAttr (txt title)) $ padLeftRight 1 $ hLimit width $
      vBox ([withAttr dimAttr (txt (elideDisplay width header)), input] ++ results
        ++ [withAttr dimAttr (txt (elideDisplay width help))])

-- | The core dashboard layout with Claude Code / AGY CLI proportions.
--
-- The transcript panel is the only greedy widget: Brick's 'vBox'
-- allocates 'Fixed' widgets first (header, input, footer) and gives
-- the remainder to greedy ones, so the input line keeps its height
-- even on short terminals. (A 'vLimitPercent' here would be fixed
-- height computed from the rows left after the header, crowding the
-- input and footer out on terminals under ~15 rows.)
baseLayout :: TuiState -> Widget Name
baseLayout state =
  vBox
    [ renderHeader state
    , renderTranscriptPanel state
    , latestControl
    , renderInputPanel state
    , renderFooter (activeTuiGoal state)
    ]
  where
    latestControl
      | tsTranscriptScrollMode state == FollowTail = emptyWidget
      | tsMouseReporting state = hCenter $ clickable LatestButton $ withAttr activeBorderAttr (txt "[ ↓ Latest ]")
      | otherwise = hCenter $ withAttr dimAttr $ txt $ if tsFocus state == FocusTranscript
          then "End: latest" else "Transcript → End: latest"

--------------------------------------------------------------------------------
-- Header
--------------------------------------------------------------------------------

-- | Format an integer token count with comma thousands separators.
-- Uses Integer internally to avoid overflow on minBound (abs minBound == minBound).
formatTokens :: Int -> Text
formatTokens n
  | n < 0     = "-" <> go (negate (fromIntegral n))
  | otherwise = go (fromIntegral n)
  where
    go :: Integer -> Text
    go m
      | m < 1000  = T.pack (show m)
      | otherwise = go (m `div` 1000) <> "," <> padThree (m `mod` 1000)

    padThree x =
      let s = show x
      in T.pack (replicate (3 - length s) '0' ++ s)

-- | Format a token limit or count compactly (e.g., 0, 8.4k, 128k, 1M, 1.5M).
formatCompactLimit :: Int -> Text
formatCompactLimit n
  | n >= 1000000 =
      let d = (fromIntegral n :: Double) / 1000000.0
      in if n `mod` 1000000 == 0
           then T.pack (show (n `div` 1000000)) <> "M"
           else T.pack (printf "%.1f" d) <> "M"
  | n >= 1000 =
      let d = (fromIntegral n :: Double) / 1000.0
      in if n `mod` 1000 == 0
           then T.pack (show (n `div` 1000)) <> "k"
           else T.pack (printf "%.1f" d) <> "k"
  | otherwise = T.pack (show n)

-- | Render context and session token consumption widget with saturation warning styling.
renderTokensDisplay :: Int -> Int -> Int -> Int -> Maybe Int -> UsageStatus -> Widget Name
renderTokensDisplay contextWidth sessionWidth ctxTokens sesTokens mLimit status =
  let (pctPart, limitPart, attr) = case mLimit of
        Just limit | limit > 0 ->
          let pct = contextSaturationPercent ctxTokens limit
              a = if pct >= 90
                    then tokenCritAttr
                    else if pct >= 80
                           then tokenWarnAttr
                           else tokenAttr
          in (" (" <> T.pack (show pct) <> "%)", "/" <> formatCompactLimit limit, a)
        _ -> ("", "/?", tokenAttr)
      missingTag = case status of
        UsageMissing  -> " [?]"
        UsageVerified -> "    "
      ctxText = "ctx: " <> formatCompactLimit ctxTokens <> limitPart <> pctPart
      sesText = "ses: " <> formatCompactLimit sesTokens
  in hBox
       [ withAttr attr (fixedHeaderField (contextWidth - displayWidth missingTag) ctxText <+> txt missingTag)
       , withAttr dimAttr (txt " │ ")
       , withAttr tokenAttr (fixedHeaderField sessionWidth sesText)
       ]

fixedHeaderField :: Int -> Text -> Widget Name
fixedHeaderField width value =
  let label = elideDisplay width value
  in padRight (Pad (width - displayWidth label)) (txt label)

-- | Modern, sleek status bar (Claude Code / AGY CLI style).
renderHeader :: TuiState -> Widget Name
renderHeader state@TuiState{..} = Widget Greedy Fixed $ do
  ctx <- getContext
  let width = ctx ^. availWidthL
      badgeText = fromMaybe " ✻ agent " (pcRunnerBadge tsProviderCaps)
      prefix = badgeText <> "│ "
      gap = " │ "
      modelLabel = "model: "
      turnLabel = "turn: "
      turnWidth = 8
      contextWidth = 29
      sessionWidth = 14
      metricsWidth = displayWidth turnLabel + turnWidth + contextWidth + sessionWidth + 2 * displayWidth gap
      statusWidth = 24
      modelStart = displayWidth prefix + statusWidth + displayWidth gap + displayWidth modelLabel
      name = T.unwords (T.words tsModelName)
      modelName = if T.null name then "unknown" else name
      inline = modelStart + displayWidth modelName + displayWidth gap + metricsWidth <= width
      (statusAttr, statusText) = renderStatus tsStatus
      status = withAttr statusAttr (fixedHeaderField statusWidth statusText)
      identity = withAttr brandAttr (txt badgeText) <+> withAttr dimAttr (txt "│ ")
      divider = withAttr dimAttr (txt gap)
      model = withAttr modelAttr (txt (elideDisplay (width - modelStart) modelName))
      top = identity <+> status <+> divider <+> withAttr dimAttr (txt modelLabel) <+> model
      metrics = withAttr dimAttr (txt turnLabel)
                <+> withAttr turnAttr (fixedHeaderField turnWidth (T.pack (show tsCurrentTurn) <> "/" <> renderMaxTurns tsMaxTurns))
                <+> divider
                <+> renderTokensDisplay contextWidth sessionWidth tsContextTokens (stuTotalTokens tsDisplayedSessionTokens)
                      (tuiModelContextLimit state) tsUsageStatus
  render $ if width < metricsWidth + 1
           then identity <+> withAttr statusAttr (txt (elideDisplay (width - displayWidth prefix) statusText))
           else if inline then top <+> divider <+> metrics
           else top <=> padLeft (Pad 1) metrics

renderStatus :: TuiStatus -> (AttrName, Text)
renderStatus = \case
  StatusIdle                 -> (statusIdleAttr, "● idle")
  StatusThinking             -> (statusThinkingAttr, "● thinking...")
  StatusRunningTool t        -> (statusRunningAttr, "● running " <> singleLine t <> "...")
  StatusAwaitingPermission t -> (statusThinkingAttr, "● approve " <> singleLine t <> "?")
  StatusFinished             -> (statusIdleAttr, "✔ ready")
  StatusError err            -> (statusErrorAttr, "✖ error: " <> singleLine err)
  where
    singleLine = T.unwords . T.words

--------------------------------------------------------------------------------
-- Transcript Panel (Claude Code Style Unified Stream)
--------------------------------------------------------------------------------

-- | Full-width panel showing conversation dialogue and tool cards interleaved in chronological order.
renderTranscriptPanel :: TuiState -> Widget Name
renderTranscriptPanel state@TuiState{..} =
  let isFocused = tsFocus == FocusTranscript
      borderMod = if isFocused then withAttr activeBorderAttr else withAttr inactiveBorderAttr
      borderGlyph = if isFocused then unicodeBold else unicodeRounded
      headerText = if isFocused
                     then " [ 💬 Transcript (Active) ] "
                     else " 💬 Transcript "
  in borderMod (withBorderStyle borderGlyph (hBorderWithLabel (txt headerText))) <=>
     (Widget Greedy Greedy $ do
       ctx <- getContext
       let viewH = ctx ^. availHeightL
           TranscriptWindow start size = transcriptWindow (ctx ^. windowHeightL) state
           end = min (start + size) (transcriptLength tsTranscript)
           selected = selectedTranscriptItem state
           streamingBlock = case tsStreamingReply of
             Just streamText | not (T.null (T.strip streamText)) -> Just (renderAssistant streamText)
             _ -> Nothing
           atTail = end == transcriptLength tsTranscript
           tailWidgets = case streamingBlock of
             Just w | atTail ->
               [withAttr inactiveBorderAttr hBorder | not (transcriptNull tsTranscript)] ++ [w]
             _ -> [renderThinkingLine | tsStatus == StatusThinking && atTail]
           items
             | transcriptNull tsTranscript && tsStatus /= StatusThinking && not (isJust streamingBlock) =
                 [padAll 1 (withAttr dimAttr (txtWrap "No dialogue yet. Type a prompt below and press Enter to start."))]
             | otherwise =
                 renderTranscriptItems state selected start end ++ tailWidgets
           -- Brick redraws at the new dimensions before dispatching EvResize.
           content
             | tsTranscriptScrollMode /= FollowTail && size > twCapacity tsHistoryWindow = vBox items
             | otherwise = cached VpTranscriptCache (vBox items)
       previous <- unsafeLookupViewport VpTranscript
       render $ viewport VpTranscript Vertical $ Widget Greedy Fixed $ do
         result <- render content
         let imageHeight = Vty.imageHeight (result ^. imageL)
             top = maybe 0 (^. vpTop) previous
             lastTop = max 0 (imageHeight - viewH)
             pin row
               | imageHeight <= 0 || viewH <= 0 = result
               | otherwise = result & visibilityRequestsL .~
                   [VR (Location (0, max 0 (min row lastTop))) (1, min imageHeight viewH)]
         if tsTranscriptScrollMode == FollowTail
           then pure (pin lastTop)
           else case tsHistoryWindowOrigin of
             Just (TranscriptWindowOrigin previousStart previousTop) -> do
               let first = min start previousStart
                   lastItem = max start previousStart
               prefix <- render (vBox (renderTranscriptItems state Nothing first lastItem))
               let height = Vty.imageHeight (prefix ^. imageL)
                   offset = if start < previousStart then height else negate height
               pure (pin (previousTop + offset))
             Nothing
               -- A taller viewport can leave blank rows below the live tail.
               -- Keep the browse anchor unless the content itself shrank.
               | top > lastTop, Just vp <- previous, snd (vp ^. vpContentSize) > imageHeight
               , null (result ^. visibilityRequestsL) -> pure (pin lastTop)
               | otherwise -> pure result)

transcriptWindowStep :: Int
transcriptWindowStep = 8

-- The overlap leaves room for a screenful after shifting either way.
-- Terminal height is stable while the prompt changes height.
transcriptWindowSize :: Int -> Int
transcriptWindowSize terminalHeight = terminalHeight + 2 * transcriptWindowStep

transcriptWindow :: Int -> TuiState -> TranscriptWindow
transcriptWindow terminalHeight state
  | tsTranscriptScrollMode state == FollowTail = tailWindow
  -- A first render can start on a selection before Brick has a viewport.
  | twCapacity window == 0 = revealSelectedToolWindow terminalHeight state tailWindow { twCapacity = 2 * size }
  | otherwise = window { twCapacity = max (twCapacity window) (2 * size) }
  where
    window = tsHistoryWindow state
    size = transcriptWindowSize terminalHeight
    tailWindow = TranscriptWindow (max 0 (transcriptLength (tsTranscript state) - size)) size

revealSelectedToolWindow :: Int -> TuiState -> TranscriptWindow -> TranscriptWindow
revealSelectedToolWindow height state window@(TranscriptWindow start size)
  | Just index <- selectedTranscriptItem state
  , index < start || index >= start + size - height =
      window { twStart = max 0 (index - size `div` 2) }
  | otherwise = window

selectedTranscriptItem :: TuiState -> Maybe Int
selectedTranscriptItem state
  | tsTranscriptScrollMode state == FollowSelectedTool =
      transcriptToolItemIndex (tsSelectedToolIndex state) (tsTranscript state)
  | otherwise = Nothing

renderTranscriptItems :: TuiState -> Maybe Int -> Int -> Int -> [Widget Name]
renderTranscriptItems TuiState{..} selected start end =
  concatMap renderIndexed (transcriptSlice start end tsTranscript)
  where
    focusedItem
      | tsFocus == FocusTranscript = transcriptToolItemIndex tsSelectedToolIndex tsTranscript
      | otherwise = Nothing
    renderIndexed (idx, item) =
      let card = case item of
            TiUser u -> renderUser u
            TiAssistant a -> renderAssistant a
            TiSystem s -> renderSystem s
            TiNotice n -> renderNotice n
            TiToolCard tc -> renderToolCard (focusedItem == Just idx) tc
      in [if selected == Just idx then visible card else card]
           ++ [withAttr inactiveBorderAttr hBorder | idx + 1 < transcriptLength tsTranscript]

-- | Ephemeral thinking indicator drawn under the last transcript item
-- while the Harness is waiting on the model.
renderThinkingLine :: Widget Name
renderThinkingLine =
  padBottom (Pad 1) $
  padLeft (Pad 2) $
  withAttr statusThinkingAttr (txt "✻ Thinking...")

renderUser :: Text -> Widget Name
renderUser u =
  tintBand (Vty.rgbColor (25 :: Int) (34 :: Int) (39 :: Int)) [userAttr, userTextAttr, userPromptAttr] $
  withAttr userTextAttr $ padRight Max $
  padBottom (Pad 1) $
  vBox
    [ hBox
        [ withAttr userPromptAttr (txt "❯ ")
        , withAttr userAttr (txt "You")
        ]
    , padLeft (Pad 2) $
      withAttr userTextAttr (txtWrap (expandPromptTabs u))
    ]

tintBand :: Vty.Color -> [AttrName] -> Widget Name -> Widget Name
tintBand color names = updateAttrMap $ \attrs ->
  applyAttrMappings [(n, Vty.withBackColor (attrMapLookup n attrs) color) | n <- names] attrs

renderAssistant :: Text -> Widget Name
renderAssistant a =
  padBottom (Pad 1) $
  vBox
    [ hBox
        [ withAttr asstAttr (txt "✦ ")
        , withAttr asstAttr (txt "Assistant")
        ]
    , padLeft (Pad 2) $
      renderAssistantBody a
    ]

renderSystem :: Text -> Widget Name
renderSystem s =
  padBottom (Pad 1) $
  padLeft (Pad 2) $
  withAttr sysAttr (txtWrap ("⚙ " <> s))

renderNotice :: Text -> Widget Name
renderNotice n =
  padBottom (Pad 1) $
  padLeft (Pad 2) $
  withAttr noticeAttr (txtWrap ("! " <> n))

-- | Render assistant response text, formatting code blocks cleanly.
renderAssistantBody :: Text -> Widget Name
renderAssistantBody content =
  let lns = T.lines content
      blocks = groupCodeBlocks lns
  in vBox (map renderBlock blocks)
  where
    renderBlock (Left textLines) =
      withAttr asstTextAttr (txtWrap (T.unlines textLines))
    renderBlock (Right (lang, codeLines)) =
      padTop (Pad 1) $
      padBottom (Pad 1) $
      (withAttr dimAttr (txt (if T.null lang then " code " else " " <> lang <> " ")) <=>) $
      padLeftRight 1 $
      withAttr codeBlockAttr (vBox (map (\l -> if T.null l then txt " " else txt l) codeLines))

-- | Group text lines into prose and fenced code blocks.
groupCodeBlocks :: [Text] -> [Either [Text] (Text, [Text])]
groupCodeBlocks = go []
  where
    go acc [] = case reverse acc of
      [] -> []
      xs -> [Left xs]
    go acc (l:ls)
      | "```" `T.isPrefixOf` T.stripStart l =
          let before = case reverse acc of
                [] -> []
                xs -> [Left xs]
              lang = T.strip (T.drop 3 (T.stripStart l))
              (code, rest) = break (\x -> "```" `T.isPrefixOf` T.stripStart x) ls
              after = case rest of
                (_:remLines) -> remLines
                []           -> []
          in before ++ [Right (lang, code)] ++ go [] after
      | otherwise =
          go (l:acc) ls

-- | Extract a clean, human-readable summary of tool arguments (Claude Code style).
formatToolTarget :: Text -> Text -> Text
formatToolTarget name rawArgs =
  maybe (truncateText 30 rawArgs) id (toolTarget (ToolCall "" name rawArgs))

truncateText :: Int -> Text -> Text
truncateText maxLen t
  | T.length t > maxLen = T.take maxLen t <> "..."
  | otherwise           = t

formatLifecycleSummary :: ToolLifecycle -> (Text, AttrName, AttrName)
formatLifecycleSummary = \case
  Pending ->
    ("◌ pending...", dimAttr, dimAttr)
  Running ->
    ("◌ running...", statusThinkingAttr, statusRunningAttr)
  Finished (ToolSuccess out) ->
    let chars = T.length out
        linesCount = length (T.lines out)
        tag = if linesCount > 1
                then "✓ success (" <> T.pack (show linesCount) <> " lines)"
                else "✓ success (" <> T.pack (show chars) <> " chars)"
    in (tag, toolSuccessAttr, toolSuccessAttr)
  Finished (ToolError err) ->
    ("✖ failed (" <> T.take 25 err <> ")", toolErrorAttr, toolErrorAttr)
  Denied reason ->
    ("✖ denied (" <> T.take 25 reason <> ")", toolErrorAttr, toolErrorAttr)
  Cancelled ->
    ("✖ cancelled", toolErrorAttr, toolErrorAttr)

renderToolCard :: Bool -> ToolCard -> Widget Name
renderToolCard isSelected ToolCardData{..} =
  let cursorMark = if isSelected then withAttr userPromptAttr (txt "▸ ") else txt "  "
      (statusTxt, statusAttr, iconAttr) = formatLifecycleSummary tcLifecycle
      icon = withAttr iconAttr (txt "⏺ ")
      nameWidget = withAttr toolNameAttr (txt tcName)
      targetText = formatToolTarget tcName tcArgs
      targetWidget = if T.null targetText
                       then emptyWidget
                       else withAttr toolTargetAttr (txt (" " <> targetText))
      statusWidget = withAttr statusAttr (txt statusTxt)

      headerLine = hBox [cursorMark, icon, nameWidget, targetWidget]
      subLine = padLeft (Pad 4) $
                hBox
                  [ withAttr dimAttr (txt "⎿  ")
                  , statusWidget
                  , if tcExpanded
                      then withAttr dimAttr (txt "  (expanded)")
                      else withAttr dimAttr (txt "  (↵ details)")
                  ]

      expandedBody = if tcExpanded
        then padLeft (Pad 4) $
             padTop (Pad 1) $
             vBox
               [ (withAttr dimAttr (txt " Arguments ") <=>) $
                 padLeftRight 1 (withAttr codeBlockAttr (txtWrap tcArgs))
               , case tcLifecycle of
                   Pending ->
                     padTop (Pad 1) (withAttr dimAttr (txt "Pending execution..."))
                   Running ->
                     padTop (Pad 1) (withAttr statusThinkingAttr (txt "Waiting for execution output..."))
                   Finished (ToolSuccess out) ->
                     padTop (Pad 1) $
                     (withAttr toolSuccessAttr (txt " Output ") <=>) $
                     padLeftRight 1 (withAttr codeBlockAttr (txtWrap (if T.null out then "(empty output)" else out)))
                   Finished (ToolError err) ->
                     padTop (Pad 1) $
                     (withAttr toolErrorAttr (txt " Error ") <=>) $
                     padLeftRight 1 (withAttr toolErrorAttr (txtWrap err))
                   Denied reason ->
                     padTop (Pad 1) $
                     (withAttr toolErrorAttr (txt " Denied ") <=>) $
                     padLeftRight 1 (withAttr toolErrorAttr (txtWrap reason))
                   Cancelled ->
                     padTop (Pad 1) (withAttr toolErrorAttr (txt "Tool call was cancelled."))
               ]
        else emptyWidget

      cardWidget =
        padBottom (Pad 1) $
        vBox [headerLine, subLine, expandedBody]

  in cardWidget

--------------------------------------------------------------------------------
-- Task Input Panel
--------------------------------------------------------------------------------

elideDisplay :: Int -> Text -> Text
elideDisplay width text
  | width <= 0 = ""
  | displayWidth text <= width = text
  | otherwise = T.unfoldr next (width - 1, text) <> "…"
  where
    next (remaining, rest) = do
      (c, cs) <- T.uncons rest
      let cols = displayColWidth c
      if cols <= remaining then Just (c, (remaining - cols, cs)) else Nothing

-- | Wrap at display-column width, breaking mid-token when a word is longer
-- than the line. Combining characters stay attached to the preceding mark;
-- a character wider than the line sits on its own row rather than being split.
wrapToDisplayWidth :: Int -> Text -> [Text]
wrapToDisplayWidth width text
  | width < 1 = [text]
  | otherwise = go [] 0 text
  where
    go line lineW rest =
      case T.uncons rest of
        Nothing -> [T.pack (reverse line)]
        Just (c, cs) ->
          let cw = displayColWidth c
          in if cw == 0
               then go (c : line) lineW cs
               else if lineW + cw <= width
                 then go (c : line) (lineW + cw) cs
                 else if null line
                   then T.singleton c : go [] 0 cs
                   else T.pack (reverse line) : go [c] cw cs

-- | Keep the input panel from crowding out the transcript: show at most this
-- many wrapped rows, always including the line that holds the typing cursor.
maxInputBodyLines :: Int
maxInputBodyLines = 6

promptPrefixText :: Text
promptPrefixText = "❯ "

promptPrefixCols :: Int
promptPrefixCols = displayWidth promptPrefixText

promptPadding :: Int
promptPadding = 1

promptWrapWidth :: Int -> Int
promptWrapWidth = bodyWrapWidth . subtract (2 * promptPadding)

bodyWrapWidth :: Int -> Int
bodyWrapWidth width = max 1 (width - promptPrefixCols)

-- | Modern prompt input bar.
-- Long prompts wrap on display columns so the typing position stays visible.
-- Trailing slash-token completion (built-in commands and user-invocable
-- skills) is shown as dim ghost text; Tab accepts.
renderInputPanel :: TuiState -> Widget Name
renderInputPanel state@TuiState{..} =
  let isFocused = tsFocus == FocusInput
      borderMod = if isFocused then withAttr activeBorderAttr else withAttr inactiveBorderAttr
      borderGlyph = if isFocused then unicodeBold else unicodeRounded
      promptLabel = if isFocused then " [ ❯ Prompt (Active) ] " else " ❯ Prompt "
      body
        | promptLength tsInputBuffer == 0 =
            let placeholder =
                  withAttr userPromptAttr (txt promptPrefixText)
                    <+> withAttr dimAttr (txt "Type a task prompt…")
            in if isFocused
                 then showCursor VpInput (Location (promptPrefixCols, 0)) placeholder
                 else placeholder
        | otherwise =
            wrappedPromptBody isFocused tsInputBuffer (promptCompletion state)
      promptBg = Vty.rgbColor (26 :: Int) (48 :: Int) (46 :: Int)
  in borderMod (withBorderStyle borderGlyph (hBorderWithLabel (txt promptLabel))) <=>
     tintBand promptBg [userTextAttr, userPromptAttr, dimAttr]
       (withAttr userTextAttr (padLeftRight promptPadding (padRight Max body)))

wrappedPromptBody :: Bool -> PromptBuffer -> Maybe Text -> Widget Name
wrappedPromptBody focused buffer mSuffix =
  Widget Greedy Fixed $ do
    ctx <- getContext
    let wrapW = bodyWrapWidth (ctx ^. availWidthL)
        takeN = min maxInputBodyLines (max 1 (ctx ^. availHeightL))
        (dropped, (cursorRow, cursorCol), shown) = promptWindow wrapW takeN buffer
        caretRow = dropped + cursorRow
        cursorLoc = Location (promptPrefixCols + cursorCol, cursorRow)
        indent = txt (T.replicate promptPrefixCols " ")
        lineWidget i ln =
          let lead
                | i == 0 = withAttr userPromptAttr (txt promptPrefixText)
                | otherwise = indent
              ghost
                | i == caretRow
                , Just suffix <- mSuffix
                = withAttr dimAttr (txt suffix)
                | otherwise = emptyWidget
          in lead <+> withAttr userTextAttr (txt (expandPromptTabs ln)) <+> ghost
        stacked = vBox (zipWith lineWidget [dropped..] shown)
        placed
          | focused = showCursor VpInput cursorLoc stacked
          | otherwise = stacked
    render placed

--------------------------------------------------------------------------------
-- Footer & Help
--------------------------------------------------------------------------------

renderFooter :: Maybe GoalState -> Widget Name
renderFooter goal = Widget Greedy Fixed $ do
  ctx <- getContext
  let width = ctx ^. availWidthL
      separator = " • "
      badge = maybe "" (("◎ goal " <>) . goalDurationText . gsElapsedSeconds) goal
      help = ("F1", "help")
      quit = ("^Q", "quit")
      compact = [("↵", "send"), help, quit]
      full = [("Tab", "complete/focus"), ("Enter", "send"), ("Esc", "cancel"), ("c", "clear"), help, quit]
      fits parts = displayWidth (T.intercalate separator parts) <= width
      labels = map (\(key, desc) -> key <> " " <> desc)
      choices = [full, compact, [help, quit]]
      withBadge = find (fits . (badge :) . labels) choices
      (badgeWidget, shortcuts) = case withBadge of
        Just first | not (T.null badge) -> ([withAttr brandAttr (txt badge)], first)
        _ -> ([], fromMaybe [help] (find (fits . labels) choices))
      shortcutWidget (key, desc) = withAttr shortcutKeyAttr (txt key) <+> withAttr dimAttr (txt (" " <> desc))
  render $ hCenter $ hBox $ intersperse (withAttr dimAttr (txt separator)) $
    badgeWidget ++ map shortcutWidget shortcuts

-- Keep the transcript's compact task target, but show what approval will run.
formatApprovalTarget :: Text -> Text -> Text
formatApprovalTarget name rawArgs
  | Just ("TaskCreate", _) <- resolveToolIdentity name
  , Right (TaskCreateArgs taskName (Just command)) <- parseTaskCreateArgs (ToolCall "" name rawArgs)
  , not (T.null (T.strip command)) = taskName <> "\n" <> command
  | otherwise = formatToolTarget name rawArgs

permissionOverlay :: ToolExecutionOwner -> PermissionPrompt -> Widget Name
permissionOverlay owner PermissionPrompt{..} = Widget Greedy Greedy $ do
  ctx <- getContext
  let width = max 1 (ctx ^. availWidthL - 6)
      wrap = concatMap (wrapToDisplayWidth width) . T.splitOn "\n"
      commandRows = wrap (formatApprovalTarget ppTool ppArgs)
      reasonRows = wrap ppReason
      title = case owner of
        ExternalAgentTools agent -> " " <> externalAgentName (externalAgentConfig agent) <> " approval required "
        HachOwnedTools -> " Approval required "
      -- Border and padding use six rows; reserve the remaining fixed content
      -- before sizing the command viewport so approval controls stay visible.
      commandHeight = max 1 (ctx ^. availHeightL - 11 - length reasonRows)
      needsScroll = length commandRows > commandHeight
  -- 'centerLayer', not 'center': 'center' fills the surrounding area
  -- with spaces, blanking the base layout underneath this overlay.
  render $ centerLayer $
    withBorderStyle unicodeBold $
    withAttr activeBorderAttr $
    borderWithLabel (withAttr brandAttr (txt title)) $
    padAll 2 $
    vBox
      [ withAttr toolNameAttr (txt ppTool)
      , withAttr toolTargetAttr $
          vLimit (min commandHeight (length commandRows)) $
          viewport (VpApproval ppId) Vertical (vBox (map txt commandRows))
      , withAttr dimAttr (txt (if needsScroll then "Up/Down/PgUp/PgDn: scroll command" else " "))
      , withAttr dimAttr (vBox (map txt reasonRows))
      , txt " "
      , hBox
          [ withAttr shortcutKeyAttr (txt "y")
          , withAttr dimAttr (txt " approve  •  ")
          , withAttr shortcutKeyAttr (txt "n")
          , withAttr dimAttr (txt " deny  •  ")
          , withAttr shortcutKeyAttr (txt "esc")
          , withAttr dimAttr (txt " cancel")
          ]
      ]

-- | Help guide content: a section title and its (key, description) pairs.
helpSections :: [(Text, [(Text, Text)])]
helpSections =
  [ ( "Navigation & Global:"
    , [ ("Tab / Shift+Tab", "Switch focus (Input ⇄ Transcript)")
      , ("Mouse wheel", "Scroll transcript (with --mouse)")
      , ("Native selection", "Drag to select and copy (default)")
      , ("Tab (in input)", "Accept a /skill autocomplete suggestion, else switch focus")
      , ("Ctrl+Q", "Quit the application immediately")
      , ("Ctrl+P", "Cycle favorite models while idle")
      , ("Esc / Ctrl+C", "Cancel running turn (Esc closes help first)")
      , ("? / F1", "Toggle this help overlay")
      ]
    )
  , ( "Task Input:"
    , [ ("Enter", "Submit prompt to the autonomous agent")
      , ("Ctrl+J", "Insert a newline in the prompt")
      , ("Left / Right", "Move caret (hold Option for words)")
      , ("Option+Backspace", "Delete the previous word")
      , ("Home / End", "Jump to the start / end of the prompt")
      , ("Up / Down", "Recall previous / next prompt history")
      , ("PgUp / PgDn", "Scroll transcript 5 lines")
      , ("Ctrl+U", "Clear the current prompt")
      , ("/model", "Search models, enter an ID, or press Tab to favorite a model")
      , ("/clear / /new", "Start a new conversation")
      , ("/logout", "Choose a provider to sign out of")
      , ("/effort", "Choose reasoning effort when the model supports it")
      ]
    )
  , ( "Transcript:"
    , [ ("Up / Down", "Select tool card (when present) or scroll 1 line")
      , ("End", "Return to latest and follow new output")
      , ("PgUp / PgDn", "Scroll transcript 5 lines")
      , ("Enter / Space", "Expand / collapse selected tool card")
      , ("c", "Clear transcript and reset context")
      , ("q", "Quit application (when idle)")
      ]
    )
  ]

-- | Column the help descriptions start at, counting the key column.
helpKeyWidth :: Int
helpKeyWidth = maximum (18 : map (displayWidth . fst) (concatMap snd helpSections))

-- | Greedy word wrap at display-column width. A single word longer
-- than the width falls back to 'wrapToDisplayWidth' so it is kept
-- whole-piece by piece instead of dropped.
wrapWords :: Int -> Text -> [Text]
wrapWords width text
  | width < 1 = [text]
  | T.null text = [""]
  | otherwise = go "" (T.words text)
  where
    go line [] = [line]
    go line (w : ws)
      | displayWidth w > width =
          let chunks = wrapToDisplayWidth width w
          in (if T.null line then [] else [line]) ++ init chunks ++ go (last chunks) ws
      | T.null line = go w ws
      | displayWidth line + 1 + displayWidth w <= width = go (line <> " " <> w) ws
      | otherwise = line : go w ws

-- | One help entry: the key in a fixed column, the description
-- wrapped to the remaining width with continuation lines aligned
-- under the first description line.
helpEntry :: Int -> Text -> Text -> [Widget Name]
helpEntry width key desc
  | width < 42 =
      map (withAttr shortcutKeyAttr . txt) (wrapWords width key) ++
      map (padLeft (Pad 1) . withAttr dimAttr . txt) (wrapWords (max 1 (width - 1)) desc)
  | otherwise = rows (wrapWords (width - helpKeyWidth) desc)
  where
    keyWidget = withAttr shortcutKeyAttr (txt (key <> T.replicate (helpKeyWidth - displayWidth key) " "))
    rows (c : cs) =
      hBox [keyWidget, withAttr dimAttr (txt c)]
        : map (\ch -> padLeft (Pad helpKeyWidth) (withAttr dimAttr (txt ch))) cs
    rows [] = [keyWidget]

-- | Help dialog overlay. 'centerLayer', not 'center': 'center' fills
-- the surrounding area with spaces, blanking the base layout
-- underneath. Descriptions wrap to the available width so narrow
-- terminals see the whole guide instead of clipped lines.
helpOverlay :: Widget Name
helpOverlay = Widget Greedy Greedy $ do
  ctx <- getContext
  let contentW = max 1 (min 78 (ctx ^. availWidthL - 2))
      entryW = max 1 (contentW - 4)
      section (title, entries) =
        withAttr brandAttr (txt title) :
        map (padLeft (Pad 2)) (concatMap (uncurry (helpEntry entryW)) entries)
      rows = concat (intersperse [txt " "] (map section helpSections))
      bodyHeight = max 1 (ctx ^. availHeightL - 3)
  render $ centerLayer $
    withBorderStyle unicodeBold $
    withAttr activeBorderAttr $
    borderWithLabel (withAttr brandAttr (txt " ✻ Agent Keyboard Guide ")) $
    hLimit contentW $ padLeftRight 1 $
    vBox
      [ vLimit (min bodyHeight (length rows)) $ viewport VpHelp Vertical (vBox rows)
      , withAttr dimAttr (txt (if length rows > bodyHeight then "↑/↓ scroll · Esc close" else "Esc close"))
      ]
