module Hach.TUI.Terminal (buildTuiVty) where

import Control.Exception (finally, mask_, onException)
import Control.Monad (unless, when)
import Data.Bits (testBit)
import Data.Char (ord)
import Data.List (isPrefixOf)
import qualified Graphics.Vty as Vty
import qualified Graphics.Vty.CrossPlatform as VtyCross
import System.Environment (lookupEnv)

buildTuiVty :: Bool -> IO Vty.Vty
buildTuiVty mouseEnabled = mask_ $ do
  program <- lookupEnv "TERM_PROGRAM"
  term <- lookupEnv "TERM"
  multiplexers <- traverse lookupEnv ["TMUX", "STY"]
  let directITerm = program == Just "iTerm.app"
        && all (maybe True null) multiplexers
        && all (\prefix -> maybe True (not . isPrefixOf prefix) term) ["screen", "tmux"]
      config = Vty.defaultConfig { Vty.configInputMap = (Nothing, "\n", Vty.EvKey (Vty.KChar 'j') [Vty.MCtrl])
            : if directITerm then enhancedInput else [] }
  vty <- VtyCross.mkVty config
  let output = Vty.outputIface vty
      send = Vty.outputByteBuffer output
      shutdown = mask_ $ do
        closed <- Vty.isShutdown vty
        unless closed $ send "\ESC[<u" `finally` Vty.shutdown vty
  when mouseEnabled (Vty.setMode output Vty.Mouse True) `onException` Vty.shutdown vty
  if directITerm
    then do
      send "\ESC[>1u" `onException` Vty.shutdown vty
      pure vty { Vty.shutdown = shutdown }
    else pure vty

-- Disambiguation leaves normal text and navigation in their legacy forms,
-- but reports Escape and modified keys as CSI-u rather than raw control bytes.
enhancedInput :: Vty.InputMap
enhancedInput =
  mappings 'u' [(27, Vty.KEsc)] [0] lockBits ++
  mappings 'u' (specialKeys ++ printableKeys) [1..7] lockBits ++
  mappings 'u' (keypadKeys ++ upperFunctionKeys) [0..7] lockBits ++
  mappings '~' functionKeys [0..7] lockBits ++
  mappings '~' tildeNavigation [0..7] locked ++
  concat [mappings suffix [(1, key)] [0..7] locked | (suffix, key) <- letterNavigation]
  where
    mappings suffix keys modifierBits locks =
      [ (Nothing, sequenceFor code (bits + lock) suffix, keyEvent key modifiers)
      | (code, key) <- keys
      , bits <- modifierBits
      , let modifiers = [m | (bit, m) <- zip [0..] [Vty.MShift, Vty.MMeta, Vty.MCtrl], testBit bits bit]
      , lock <- locks
      ]
    -- Caps Lock and Num Lock may be reported but are not Vty modifiers.
    locked = [64, 128, 192 :: Int]
    lockBits = 0 : locked
    sequenceFor :: Int -> Int -> Char -> String
    sequenceFor code bits suffix = "\ESC[" ++ show code ++ parameter ++ [suffix]
      where parameter = if bits == 0 then "" else ';' : show (bits + 1)
    specialKeys = [(9, Vty.KChar '\t'), (13, Vty.KEnter), (27, Vty.KEsc), (127, Vty.KBS)]
    printableKeys = [(ord c, Vty.KChar c) | c <- [' ' .. '~']]
    keypadKeys = zip [57399..] (map Vty.KChar "0123456789./*-+" ++ [Vty.KEnter, Vty.KChar '='])
    functionKeys = zip [11, 12, 13, 14, 15, 17, 18, 19, 20, 21, 23, 24] (map Vty.KFun [1..12])
    upperFunctionKeys = zip [57376..57398] (map Vty.KFun [13..35])
    tildeNavigation = [(2, Vty.KIns), (3, Vty.KDel), (5, Vty.KPageUp), (6, Vty.KPageDown)]
    letterNavigation = zip "ABCDHF" [Vty.KUp, Vty.KDown, Vty.KRight, Vty.KLeft, Vty.KHome, Vty.KEnd]
    -- Preserve the legacy byte aliases now distinguished by CSI-u.
    keyEvent key modifiers = case (key, modifiers) of
      (Vty.KBS, [Vty.MShift]) -> plain Vty.KBS
      (Vty.KEnter, [Vty.MShift]) -> plain Vty.KEnter
      (Vty.KChar 'h', [Vty.MCtrl]) -> plain Vty.KBS
      (Vty.KChar 'i', [Vty.MCtrl]) -> plain (Vty.KChar '\t')
      (Vty.KChar 'm', [Vty.MCtrl]) -> plain Vty.KEnter
      (Vty.KChar '[', [Vty.MCtrl]) -> plain Vty.KEsc
      _ -> Vty.EvKey key modifiers
    plain key = Vty.EvKey key []
