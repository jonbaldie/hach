{-# LANGUAGE OverloadedStrings #-}

module Hach.ThemeSpec (spec) where

import qualified Data.Text as T
import qualified Graphics.Vty as Vty
import Hach.TUI.App (initialTuiLaunch)
import Hach.TUI.State (updateTui)
import Hach.TUI.Theme
  ( Rgb(..)
  , ThemeDetectionSource(..)
  , ThemePolarity(..)
  , ThemeProbeInput(..)
  , ThemeResolution(..)
  , ThemeSetting(..)
  , ThemeSource(..)
  , classifyBackground
  , contrastRatio
  , formatThemeNotice
  , hasDa1Response
  , parseColorFgBg
  , parseOsc11Response
  , parseThemeSetting
  , relativeLuminance
  , resolveTheme
  , shouldProbeTerminalTheme
  , vtyColorToRgb
  )
import Hach.TUI.Types
  ( TranscriptItem(..)
  , TuiEvent(..)
  , TuiState(..)
  , applyThemeResolution
  , initialTuiState
  , tsHistory
  )
import Test.Hspec

spec :: Spec
spec = describe "Hach.TUI.Theme" $ do
  describe "parseThemeSetting" $ do
    it "parses dark, light, auto, empty, and unknown values" $ do
      parseThemeSetting Nothing `shouldBe` SettingAuto
      parseThemeSetting (Just "") `shouldBe` SettingAuto
      parseThemeSetting (Just "   ") `shouldBe` SettingAuto
      parseThemeSetting (Just "auto") `shouldBe` SettingAuto
      parseThemeSetting (Just " AUTO ") `shouldBe` SettingAuto
      parseThemeSetting (Just "dark") `shouldBe` SettingExplicit DarkTheme
      parseThemeSetting (Just " Dark ") `shouldBe` SettingExplicit DarkTheme
      parseThemeSetting (Just "light") `shouldBe` SettingExplicit LightTheme
      parseThemeSetting (Just "LIGHT") `shouldBe` SettingExplicit LightTheme
      parseThemeSetting (Just "solarized") `shouldBe` SettingUnknown "solarized"

    it "skips terminal probing only for explicit dark or light settings" $ do
      shouldProbeTerminalTheme (Just "dark") `shouldBe` False
      shouldProbeTerminalTheme (Just "light") `shouldBe` False
      shouldProbeTerminalTheme Nothing `shouldBe` True
      shouldProbeTerminalTheme (Just "auto") `shouldBe` True
      shouldProbeTerminalTheme (Just "solarized") `shouldBe` True

  describe "parseOsc11Response" $ do
    it "parses BEL-terminated and ST-terminated OSC 11 replies with 1..4 hex digits" $ do
      parseOsc11Response "\ESC]11;rgb:ffff/ffff/ffff\BEL" `shouldBe` Just (Rgb 255 255 255)
      parseOsc11Response "\ESC]11;rgb:0000/0000/0000\ESC\\" `shouldBe` Just (Rgb 0 0 0)
      parseOsc11Response "\ESC]11;rgb:f/f/f\BEL" `shouldBe` Just (Rgb 255 255 255)
      parseOsc11Response "\ESC]11;rgb:ff/80/00\ESC\\" `shouldBe` Just (Rgb 255 128 0)
      parseOsc11Response "\ESC]11;rgb:fff/800/000\BEL" `shouldBe` Just (Rgb 255 128 0)
      parseOsc11Response "\ESC]11;rgb:fdfd/f6f6/e3e3\ESC\\\ESC[?1;2c" `shouldBe` Just (Rgb 253 246 227)

    it "tolerates leading noise before the OSC 11 reply" $ do
      parseOsc11Response "abc\ESC[1m\ESC]11;rgb:eeee/eeee/eeee\ESC\\\ESC[?62;1c"
        `shouldBe` Just (Rgb 238 238 238)

    it "rejects unterminated or malformed payloads" $ do
      parseOsc11Response "\ESC]11;rgb:ffff/ffff/ffff" `shouldBe` Nothing
      parseOsc11Response "\ESC]11;rgb:ffff/ffff\BEL" `shouldBe` Nothing
      parseOsc11Response "\ESC]11;rgb:ffff/ffff/ffff/ffff\BEL" `shouldBe` Nothing
      parseOsc11Response "\ESC]11;rgb:fffff/0000/0000\BEL" `shouldBe` Nothing
      parseOsc11Response "\ESC]11;rgb:zzzz/0000/0000\BEL" `shouldBe` Nothing
      parseOsc11Response "\ESC]11;rgb:/0000/0000\BEL" `shouldBe` Nothing
      parseOsc11Response "" `shouldBe` Nothing

  describe "hasDa1Response" $ do
    it "matches CSI DA1 replies with or without private prefix and ignores other CSI sequences" $ do
      hasDa1Response "\ESC[?1;2c" `shouldBe` True
      hasDa1Response "\ESC[?62;1;2;6;7;8;9c" `shouldBe` True
      hasDa1Response "\ESC[c" `shouldBe` True
      hasDa1Response "\ESC[1;2c" `shouldBe` True
      hasDa1Response "\ESC]11;rgb:ffff/ffff/ffff\ESC\\\ESC[?1;2c" `shouldBe` True
      hasDa1Response "\ESC[1m\ESC[?1;2c" `shouldBe` True
      hasDa1Response "\ESC[?1;2" `shouldBe` False
      hasDa1Response "\ESC[1m" `shouldBe` False
      hasDa1Response "" `shouldBe` False

  describe "parseColorFgBg" $ do
    it "classifies ANSI 0..15 and 256-color backgrounds and rejects invalid values" $ do
      parseColorFgBg "15;0" `shouldBe` Just DarkTheme
      parseColorFgBg "7;0" `shouldBe` Just DarkTheme
      parseColorFgBg "0;8" `shouldBe` Just DarkTheme
      parseColorFgBg "0;7" `shouldBe` Just LightTheme
      parseColorFgBg "0;15" `shouldBe` Just LightTheme
      parseColorFgBg "0;default;15" `shouldBe` Just LightTheme
      parseColorFgBg "0;15;" `shouldBe` Just LightTheme
      parseColorFgBg "15;231" `shouldBe` Just LightTheme
      parseColorFgBg "15;255" `shouldBe` Just LightTheme
      parseColorFgBg "15;16" `shouldBe` Just DarkTheme
      parseColorFgBg "15;232" `shouldBe` Just DarkTheme
      parseColorFgBg "" `shouldBe` Nothing
      parseColorFgBg "15;default" `shouldBe` Nothing
      parseColorFgBg "15;256" `shouldBe` Nothing
      parseColorFgBg "15;-1" `shouldBe` Nothing

  describe "luminance, contrast, and color conversion" $ do
    it "classifies light and dark backgrounds around the 0.18 luminance threshold" $ do
      classifyBackground (Rgb 255 255 255) `shouldBe` LightTheme
      classifyBackground (Rgb 253 246 227) `shouldBe` LightTheme
      classifyBackground (Rgb 0 0 0) `shouldBe` DarkTheme
      classifyBackground (Rgb 30 30 30) `shouldBe` DarkTheme
      relativeLuminance (Rgb 0 0 0) `shouldBe` 0.0
      relativeLuminance (Rgb 255 255 255) `shouldBe` 1.0
      contrastRatio (Rgb 0 0 0) (Rgb 255 255 255) `shouldBe` 21.0

    it "converts RGBColor, Color240, and ISOColor values to Rgb" $ do
      vtyColorToRgb (Vty.RGBColor 10 20 30) `shouldBe` Just (Rgb 10 20 30)
      vtyColorToRgb (Vty.Color240 239) `shouldBe` Just (Rgb 238 238 238)
      vtyColorToRgb (Vty.Color240 179) `shouldBe` Just (Rgb 215 255 255)
      vtyColorToRgb (Vty.ISOColor 0) `shouldBe` Just (Rgb 0 0 0)
      vtyColorToRgb (Vty.ISOColor 15) `shouldBe` Just (Rgb 255 255 255)

  describe "resolveTheme precedence" $ do
    it "prefers explicit settings over OSC 11 and COLORFGBG while retaining detected fallback" $ do
      let white = Rgb 255 255 255
          res = resolveTheme (ThemeProbeInput (Just "dark") (Just white) (Just "0;15"))
      res `shouldBe` ThemeResolution DarkTheme ThemeFromSettings (Just (LightTheme, DetectedOsc11 white))

    it "prefers OSC 11 over an inherited contradictory COLORFGBG" $ do
      let white = Rgb 255 255 255
          res = resolveTheme (ThemeProbeInput Nothing (Just white) (Just "7;0"))
      res `shouldBe` ThemeResolution LightTheme (ThemeFromDetection (DetectedOsc11 white)) (Just (LightTheme, DetectedOsc11 white))

    it "falls back to COLORFGBG when OSC 11 is absent" $ do
      let res = resolveTheme (ThemeProbeInput (Just "auto") Nothing (Just "0;15"))
      res `shouldBe` ThemeResolution LightTheme (ThemeFromDetection (DetectedColorFgBg "0;15")) (Just (LightTheme, DetectedColorFgBg "0;15"))

    it "defaults to dark when nothing is configured or detected" $ do
      let res = resolveTheme (ThemeProbeInput Nothing Nothing Nothing)
      res `shouldBe` ThemeResolution DarkTheme ThemeDefault Nothing

    it "uses detection for unrecognized settings values and notes the unrecognized setting" $ do
      let white = Rgb 255 255 255
          res = resolveTheme (ThemeProbeInput (Just "solarized") (Just white) Nothing)
      trPolarity res `shouldBe` LightTheme
      trSource res `shouldBe` ThemeFromDetection (DetectedOsc11 white)
      formatThemeNotice (Just "solarized") (trPolarity res) (trSource res)
        `shouldSatisfy` T.isInfixOf "solarized"

  describe "/theme slash command reducer transitions" $ do
    let base = initialTuiState "openai/gpt-5" Nothing
        white = Rgb 255 255 255
        detectedLight = applyThemeResolution
          (ThemeResolution LightTheme (ThemeFromDetection (DetectedOsc11 white)) (Just (LightTheme, DetectedOsc11 white)))
          base

    it "switches to light and dark for the session and restores detected theme on /theme auto" $ do
      let (sLight, a1) = updateTui (EvSubmit "/theme light") base
      a1 `shouldBe` []
      tsActiveTheme sLight `shouldBe` LightTheme
      tsThemeSource sLight `shouldBe` ThemeFromSession
      tsHistory sLight `shouldBe` [TiNotice "Theme: light (set for this session)."]

      let (sDark, a2) = updateTui (EvSubmit "/theme dark") detectedLight
      a2 `shouldBe` []
      tsActiveTheme sDark `shouldBe` DarkTheme
      tsThemeSource sDark `shouldBe` ThemeFromSession
      tsHistory sDark `shouldBe` [TiNotice "Theme: dark (set for this session)."]

      let (sAuto, a3) = updateTui (EvSubmit "/theme auto") sDark
      a3 `shouldBe` []
      tsActiveTheme sAuto `shouldBe` LightTheme
      tsThemeSource sAuto `shouldBe` ThemeFromDetection (DetectedOsc11 white)
      last (tsHistory sAuto) `shouldBe` TiNotice "Theme: light (detected from terminal background)."

    it "falls back to dark default on /theme auto when no theme was detected" $ do
      let (sLight, _) = updateTui (EvSubmit "/theme light") base
          (sAuto, _) = updateTui (EvSubmit "/theme auto") sLight
      tsActiveTheme sAuto `shouldBe` DarkTheme
      tsThemeSource sAuto `shouldBe` ThemeDefault
      last (tsHistory sAuto) `shouldBe` TiNotice "Theme: dark (default)."

    it "reports usage for unknown /theme arguments without changing the active theme" $ do
      let (sInvalid, actions) = updateTui (EvSubmit "/theme neon") detectedLight
      actions `shouldBe` []
      tsActiveTheme sInvalid `shouldBe` LightTheme
      tsThemeSource sInvalid `shouldBe` ThemeFromDetection (DetectedOsc11 white)
      tsHistory sInvalid `shouldBe` [TiNotice "Usage: /theme dark | light | auto"]

    it "evaluates initial /theme CLI prompts against the resolved terminal theme" $ do
      let (sQuery, a1) = initialTuiLaunch (Just "/theme") detectedLight
      a1 `shouldBe` []
      tsHistory sQuery `shouldBe` [TiNotice "Theme: light (detected from terminal background)."]

      let (sOverride, a2) = initialTuiLaunch (Just "/theme dark") detectedLight
      a2 `shouldBe` []
      tsActiveTheme sOverride `shouldBe` DarkTheme
      tsThemeSource sOverride `shouldBe` ThemeFromSession
      tsHistory sOverride `shouldBe` [TiNotice "Theme: dark (set for this session)."]
