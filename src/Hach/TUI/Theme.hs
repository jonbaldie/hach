{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module Hach.TUI.Theme
  ( ThemePolarity(..)
  , ThemeSetting(..)
  , ThemeDetectionSource(..)
  , ThemeSource(..)
  , Rgb(..)
  , ThemeProbeInput(..)
  , ThemeResolution(..)
  , ThemePalette(..)
  , parseThemeSetting
  , shouldProbeTerminalTheme
  , parseOsc11Response
  , hasDa1Response
  , parseColorFgBg
  , relativeLuminance
  , contrastRatio
  , classifyBackground
  , vtyColorToRgb
  , resolveTheme
  , formatThemeNotice
  , brandAttr
  , modelAttr
  , turnAttr
  , tokenAttr
  , tokenWarnAttr
  , tokenCritAttr
  , dimAttr
  , statusIdleAttr
  , statusThinkingAttr
  , statusRunningAttr
  , statusErrorAttr
  , userAttr
  , userPromptAttr
  , userTextAttr
  , asstAttr
  , asstTextAttr
  , codeBlockAttr
  , sysAttr
  , noticeAttr
  , toolIconAttr
  , toolNameAttr
  , toolTargetAttr
  , toolSuccessAttr
  , toolErrorAttr
  , shortcutKeyAttr
  , activeBorderAttr
  , inactiveBorderAttr
  , userBandLabelAttr
  , userBandPromptAttr
  , userBandTextAttr
  , promptBandPromptAttr
  , promptBandTextAttr
  , promptBandDimAttr
  , darkPalette
  , lightPalette
  , paletteFor
  , themeAttrMap
  , tuiAttrMap
  ) where

import Brick (AttrMap, AttrName, attrMap, attrName, fg)
import Control.Applicative ((<|>))
import Control.Monad (foldM, guard)
import qualified Data.ByteString as BS
import Data.Char (chr, digitToInt, isDigit, isHexDigit)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word8)
import qualified Graphics.Vty as Vty
import Graphics.Vty.Attributes.Color240 (color240CodeToRGB)
import Text.Read (readMaybe)

data ThemePolarity = DarkTheme | LightTheme
  deriving (Show, Eq, Ord, Enum, Bounded)

data ThemeSetting
  = SettingExplicit !ThemePolarity
  | SettingAuto
  | SettingUnknown !Text
  deriving (Show, Eq)

data ThemeDetectionSource
  = DetectedOsc11 !Rgb
  | DetectedColorFgBg !Text
  deriving (Show, Eq)

data ThemeSource
  = ThemeFromSettings
  | ThemeFromSession
  | ThemeFromDetection !ThemeDetectionSource
  | ThemeDefault
  deriving (Show, Eq)

data Rgb = Rgb !Word8 !Word8 !Word8
  deriving (Show, Eq, Ord)

data ThemeProbeInput = ThemeProbeInput
  { tpiSetting   :: !(Maybe Text)
  , tpiOsc11Bg   :: !(Maybe Rgb)
  , tpiColorFgBg :: !(Maybe Text)
  } deriving (Show, Eq)

data ThemeResolution = ThemeResolution
  { trPolarity :: !ThemePolarity
  , trSource   :: !ThemeSource
  , trDetected :: !(Maybe (ThemePolarity, ThemeDetectionSource))
  } deriving (Show, Eq)

data ThemePalette = ThemePalette
  { tpBrand          :: !Vty.Attr
  , tpModel          :: !Vty.Attr
  , tpTurn           :: !Vty.Attr
  , tpToken          :: !Vty.Attr
  , tpTokenWarn      :: !Vty.Attr
  , tpTokenCrit      :: !Vty.Attr
  , tpDim            :: !Vty.Attr
  , tpStatusIdle     :: !Vty.Attr
  , tpStatusThinking :: !Vty.Attr
  , tpStatusRunning  :: !Vty.Attr
  , tpStatusError    :: !Vty.Attr
  , tpUserPrompt     :: !Vty.Attr
  , tpUser           :: !Vty.Attr
  , tpUserText       :: !Vty.Attr
  , tpAsst           :: !Vty.Attr
  , tpAsstText       :: !Vty.Attr
  , tpCodeBlock      :: !Vty.Attr
  , tpSys            :: !Vty.Attr
  , tpNotice         :: !Vty.Attr
  , tpToolIcon       :: !Vty.Attr
  , tpToolName       :: !Vty.Attr
  , tpToolTarget     :: !Vty.Attr
  , tpToolSuccess    :: !Vty.Attr
  , tpToolError      :: !Vty.Attr
  , tpShortcutKey    :: !Vty.Attr
  , tpActiveBorder   :: !Vty.Attr
  , tpInactiveBorder :: !Vty.Attr
  , tpUserBandBg     :: !Vty.Color
  , tpPromptBandBg   :: !Vty.Color
  } deriving (Show, Eq)

parseThemeSetting :: Maybe Text -> ThemeSetting
parseThemeSetting Nothing = SettingAuto
parseThemeSetting (Just raw) = case T.toLower (T.strip raw) of
  ""      -> SettingAuto
  "auto"  -> SettingAuto
  "dark"  -> SettingExplicit DarkTheme
  "light" -> SettingExplicit LightTheme
  _       -> SettingUnknown raw

shouldProbeTerminalTheme :: Maybe Text -> Bool
shouldProbeTerminalTheme mSetting = case parseThemeSetting mSetting of
  SettingExplicit _ -> False
  SettingAuto       -> True
  SettingUnknown _  -> True

parseHexDigit :: Word8 -> Maybe Int
parseHexDigit b =
  let c = chr (fromIntegral b)
  in if isHexDigit c then Just (digitToInt c) else Nothing

scaleHex :: Int -> Int -> Word8
scaleHex len val =
  let maxVal = (16 ^ len) - 1
  in fromIntegral ((val * 255 + maxVal `div` 2) `div` maxVal)

parseHexChannel :: BS.ByteString -> Maybe Word8
parseHexChannel bs
  | len < 1 || len > 4 = Nothing
  | otherwise = scaleHex len <$> foldM step 0 (BS.unpack bs)
  where
    len = BS.length bs
    step acc b = (\d -> acc * 16 + d) <$> parseHexDigit b

findOscTerminator :: BS.ByteString -> Maybe Int
findOscTerminator payload = case (belIdx, stIdx) of
  (Just a, Just b) -> Just (min a b)
  (a, b)           -> a <|> b
  where
    belIdx = BS.elemIndex 7 payload
    stIdx =
      let (pre, rest) = BS.breakSubstring "\ESC\\" payload
      in if BS.null rest then Nothing else Just (BS.length pre)

parseOsc11Response :: BS.ByteString -> Maybe Rgb
parseOsc11Response bs = do
  let prefix = "\ESC]11;rgb:"
      (_, rest) = BS.breakSubstring prefix bs
  guard (not (BS.null rest))
  let payload = BS.drop (BS.length prefix) rest
  endIdx <- findOscTerminator payload
  case BS.split 47 (BS.take endIdx payload) of
    [rHex, gHex, bHex] ->
      Rgb <$> parseHexChannel rHex <*> parseHexChannel gHex <*> parseHexChannel bHex
    _ -> Nothing

isDa1Param :: Word8 -> Bool
isDa1Param b = (b >= 48 && b <= 57) || b == 59

startsWithDa1Body :: BS.ByteString -> Bool
startsWithDa1Body bs =
  let body = fromMaybe bs (BS.stripPrefix "?" bs)
      remBytes = BS.dropWhile isDa1Param body
  in BS.isPrefixOf "c" remBytes

hasDa1Response :: BS.ByteString -> Bool
hasDa1Response bs =
  let (_, rest) = BS.breakSubstring "\ESC[" bs
  in case BS.stripPrefix "\ESC[" rest of
       Nothing    -> False
       Just after -> startsWithDa1Body after || hasDa1Response after

color240Rgb :: Word8 -> Maybe Rgb
color240Rgb code =
  (\(r, g, b) -> Rgb (fromIntegral r) (fromIntegral g) (fromIntegral b)) <$> color240CodeToRGB code

isoPalette :: Map.Map Word8 Rgb
isoPalette = Map.fromList
  [ (0,  Rgb 0   0   0)
  , (1,  Rgb 205 0   0)
  , (2,  Rgb 0   205 0)
  , (3,  Rgb 205 205 0)
  , (4,  Rgb 0   0   238)
  , (5,  Rgb 205 0   205)
  , (6,  Rgb 0   205 205)
  , (7,  Rgb 229 229 229)
  , (8,  Rgb 127 127 127)
  , (9,  Rgb 255 0   0)
  , (10, Rgb 0   255 0)
  , (11, Rgb 255 255 0)
  , (12, Rgb 92  92  255)
  , (13, Rgb 255 0   255)
  , (14, Rgb 0   255 255)
  , (15, Rgb 255 255 255)
  ]

vtyColorToRgb :: Vty.Color -> Maybe Rgb
vtyColorToRgb = \case
  Vty.RGBColor r g b -> Just (Rgb r g b)
  Vty.Color240 code  -> color240Rgb code
  Vty.ISOColor idx   -> Map.lookup idx isoPalette

channelLuminance :: Word8 -> Double
channelLuminance c =
  let s = fromIntegral c / 255.0
  in if s <= 0.04045 then s / 12.92 else ((s + 0.055) / 1.055) ** 2.4

relativeLuminance :: Rgb -> Double
relativeLuminance (Rgb r g b) =
  0.2126 * channelLuminance r + 0.7152 * channelLuminance g + 0.0722 * channelLuminance b

contrastRatio :: Rgb -> Rgb -> Double
contrastRatio a b =
  let la = relativeLuminance a
      lb = relativeLuminance b
  in (max la lb + 0.05) / (min la lb + 0.05)

classifyBackground :: Rgb -> ThemePolarity
classifyBackground rgb =
  if relativeLuminance rgb >= 0.18 then LightTheme else DarkTheme

classifyAnsiBgCode :: Int -> Maybe ThemePolarity
classifyAnsiBgCode code
  | code < 0 || code > 255 = Nothing
  | code < 16 = Just (if code == 7 || code >= 9 then LightTheme else DarkTheme)
  | otherwise = classifyBackground <$> color240Rgb (fromIntegral (code - 16))

lastNonEmpty :: [Text] -> Maybe Text
lastNonEmpty = listToMaybe . reverse . filter (not . T.null)

parseColorFgBg :: Text -> Maybe ThemePolarity
parseColorFgBg raw = do
  token <- lastNonEmpty (map T.strip (T.splitOn ";" raw))
  guard (T.length token <= 3 && T.all isDigit token)
  code <- readMaybe (T.unpack token) :: Maybe Int
  classifyAnsiBgCode code

detectTheme :: ThemeProbeInput -> Maybe (ThemePolarity, ThemeDetectionSource)
detectTheme ThemeProbeInput{..} = fromOsc <|> fromFgBg
  where
    fromOsc = (\rgb -> (classifyBackground rgb, DetectedOsc11 rgb)) <$> tpiOsc11Bg
    fromFgBg = tpiColorFgBg >>= \raw -> (, DetectedColorFgBg raw) <$> parseColorFgBg raw

resolveTheme :: ThemeProbeInput -> ThemeResolution
resolveTheme input = case parseThemeSetting (tpiSetting input) of
  SettingExplicit pol -> ThemeResolution pol ThemeFromSettings detected
  SettingAuto         -> fromDetected
  SettingUnknown _    -> fromDetected
  where
    detected = detectTheme input
    fromDetected = case detected of
      Just (pol, src) -> ThemeResolution pol (ThemeFromDetection src) detected
      Nothing         -> ThemeResolution DarkTheme ThemeDefault Nothing

polarityName :: ThemePolarity -> Text
polarityName DarkTheme  = "dark"
polarityName LightTheme = "light"

sourceDescription :: ThemeSource -> Text
sourceDescription = \case
  ThemeFromSettings                     -> "from settings"
  ThemeFromSession                      -> "set for this session"
  ThemeFromDetection (DetectedOsc11 _)  -> "detected from terminal background"
  ThemeFromDetection (DetectedColorFgBg _) -> "detected from COLORFGBG"
  ThemeDefault                          -> "default"

formatThemeNotice :: Maybe Text -> ThemePolarity -> ThemeSource -> Text
formatThemeNotice mSetting polarity source =
  "Theme: " <> polarityName polarity <> " (" <> sourceDescription source <> ")" <> unknownNote <> "."
  where
    unknownNote = case parseThemeSetting mSetting of
      SettingUnknown raw -> "; unrecognized settings value \"" <> raw <> "\" (use dark, light, or auto)"
      SettingAuto        -> ""
      SettingExplicit _  -> ""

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
asstAttr      = attrName "assistant"
asstTextAttr  = attrName "assistantText"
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

userBandLabelAttr, userBandPromptAttr, userBandTextAttr :: AttrName
userBandLabelAttr  = attrName "userBandLabel"
userBandPromptAttr = attrName "userBandPrompt"
userBandTextAttr   = attrName "userBandText"

promptBandPromptAttr, promptBandTextAttr, promptBandDimAttr :: AttrName
promptBandPromptAttr = attrName "promptBandPrompt"
promptBandTextAttr   = attrName "promptBandText"
promptBandDimAttr    = attrName "promptBandDim"

vtyRgb :: Int -> Int -> Int -> Vty.Color
vtyRgb = Vty.rgbColor

boldFg :: Vty.Color -> Vty.Attr
boldFg color = Vty.withStyle (fg color) Vty.bold

darkPalette :: ThemePalette
darkPalette = ThemePalette
  { tpBrand          = boldFg (vtyRgb 249 115 22)
  , tpModel          = boldFg (vtyRgb 192 132 252)
  , tpTurn           = fg (vtyRgb 251 191 36)
  , tpToken          = boldFg (vtyRgb 56 189 248)
  , tpTokenWarn      = boldFg (vtyRgb 251 191 36)
  , tpTokenCrit      = boldFg (vtyRgb 248 113 113)
  , tpDim            = fg (vtyRgb 100 116 139)
  , tpStatusIdle     = boldFg (vtyRgb 52 211 153)
  , tpStatusThinking = boldFg (vtyRgb 251 191 36)
  , tpStatusRunning  = boldFg (vtyRgb 56 189 248)
  , tpStatusError    = boldFg (vtyRgb 248 113 113)
  , tpUserPrompt     = boldFg (vtyRgb 56 189 248)
  , tpUser           = boldFg (vtyRgb 241 245 249)
  , tpUserText       = fg (vtyRgb 248 250 252)
  , tpAsst           = boldFg (vtyRgb 249 115 22)
  , tpAsstText       = fg (vtyRgb 226 232 240)
  , tpCodeBlock      = fg (vtyRgb 148 163 184)
  , tpSys            = fg (vtyRgb 251 191 36)
  , tpNotice         = boldFg (vtyRgb 248 113 113)
  , tpToolIcon       = boldFg (vtyRgb 129 140 248)
  , tpToolName       = boldFg (vtyRgb 199 210 254)
  , tpToolTarget     = fg (vtyRgb 253 224 71)
  , tpToolSuccess    = boldFg (vtyRgb 52 211 153)
  , tpToolError      = boldFg (vtyRgb 248 113 113)
  , tpShortcutKey    = boldFg (vtyRgb 241 245 249)
  , tpActiveBorder   = boldFg (vtyRgb 56 189 248)
  , tpInactiveBorder = fg (vtyRgb 51 65 85)
  , tpUserBandBg     = vtyRgb 25 34 39
  , tpPromptBandBg   = vtyRgb 26 48 46
  }

lightPalette :: ThemePalette
lightPalette = ThemePalette
  { tpBrand          = boldFg (vtyRgb 175 95 0)
  , tpModel          = boldFg (vtyRgb 135 0 175)
  , tpTurn           = fg (vtyRgb 135 95 0)
  , tpToken          = boldFg (vtyRgb 0 95 135)
  , tpTokenWarn      = boldFg (vtyRgb 135 95 0)
  , tpTokenCrit      = boldFg (vtyRgb 175 0 0)
  , tpDim            = fg (Vty.Color240 224)
  , tpStatusIdle     = boldFg (vtyRgb 0 135 0)
  , tpStatusThinking = boldFg (vtyRgb 135 95 0)
  , tpStatusRunning  = boldFg (vtyRgb 0 95 135)
  , tpStatusError    = boldFg (vtyRgb 175 0 0)
  , tpUserPrompt     = boldFg (vtyRgb 0 95 135)
  , tpUser           = boldFg (Vty.Color240 218)
  , tpUserText       = fg (Vty.Color240 218)
  , tpAsst           = boldFg (vtyRgb 175 95 0)
  , tpAsstText       = fg (Vty.Color240 219)
  , tpCodeBlock      = fg (Vty.Color240 222)
  , tpSys            = fg (vtyRgb 135 95 0)
  , tpNotice         = boldFg (vtyRgb 175 0 0)
  , tpToolIcon       = boldFg (vtyRgb 0 95 175)
  , tpToolName       = boldFg (vtyRgb 95 0 175)
  , tpToolTarget     = fg (vtyRgb 135 95 0)
  , tpToolSuccess    = boldFg (vtyRgb 0 135 0)
  , tpToolError      = boldFg (vtyRgb 175 0 0)
  , tpShortcutKey    = boldFg (Vty.Color240 218)
  , tpActiveBorder   = boldFg (vtyRgb 0 95 135)
  , tpInactiveBorder = fg (Vty.Color240 226)
  , tpUserBandBg     = Vty.Color240 239
  , tpPromptBandBg   = Vty.Color240 179
  }

paletteFor :: ThemePolarity -> ThemePalette
paletteFor DarkTheme  = darkPalette
paletteFor LightTheme = lightPalette

themeAttrMap :: ThemePolarity -> AttrMap
themeAttrMap polarity = attrMap Vty.defAttr
  [ (brandAttr,            tpBrand)
  , (modelAttr,            tpModel)
  , (turnAttr,             tpTurn)
  , (tokenAttr,            tpToken)
  , (tokenWarnAttr,        tpTokenWarn)
  , (tokenCritAttr,        tpTokenCrit)
  , (dimAttr,              tpDim)
  , (statusIdleAttr,       tpStatusIdle)
  , (statusThinkingAttr,   tpStatusThinking)
  , (statusRunningAttr,    tpStatusRunning)
  , (statusErrorAttr,      tpStatusError)
  , (userPromptAttr,       tpUserPrompt)
  , (userAttr,             tpUser)
  , (userTextAttr,         tpUserText)
  , (asstAttr,             tpAsst)
  , (asstTextAttr,         tpAsstText)
  , (codeBlockAttr,        tpCodeBlock)
  , (sysAttr,              tpSys)
  , (noticeAttr,           tpNotice)
  , (toolIconAttr,         tpToolIcon)
  , (toolNameAttr,         tpToolName)
  , (toolTargetAttr,       tpToolTarget)
  , (toolSuccessAttr,      tpToolSuccess)
  , (toolErrorAttr,        tpToolError)
  , (shortcutKeyAttr,      tpShortcutKey)
  , (activeBorderAttr,     tpActiveBorder)
  , (inactiveBorderAttr,   tpInactiveBorder)
  , (userBandLabelAttr,    Vty.withBackColor tpUser tpUserBandBg)
  , (userBandPromptAttr,   Vty.withBackColor tpUserPrompt tpUserBandBg)
  , (userBandTextAttr,     Vty.withBackColor tpUserText tpUserBandBg)
  , (promptBandPromptAttr, Vty.withBackColor tpUserPrompt tpPromptBandBg)
  , (promptBandTextAttr,   Vty.withBackColor tpUserText tpPromptBandBg)
  , (promptBandDimAttr,    Vty.withBackColor tpDim tpPromptBandBg)
  ]
  where
    ThemePalette{..} = paletteFor polarity

tuiAttrMap :: AttrMap
tuiAttrMap = themeAttrMap DarkTheme
