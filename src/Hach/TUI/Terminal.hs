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
      config = Vty.defaultConfig { Vty.configInputMap = if directITerm then enhancedInput else [] }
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
  [ (Nothing, sequenceFor code locks '~', Vty.EvKey (Vty.KFun function) [])
  | (code, function) <- zip [11 :: Int .. 14] [1..]
  , locks <- lockBits
  ] ++
  [ (Nothing, sequenceFor code (bits + locks) 'u', keyEvent key modifiers)
  | ((code, key), bits) <- ((27, Vty.KEsc), 0) : modifiedKeys
  , let modifiers = [m | (bit, m) <- zip [0..] [Vty.MShift, Vty.MMeta, Vty.MCtrl], testBit bits bit]
  , locks <- lockBits
  ]
  where
    modifiedKeys = [(entry, bits) | entry <- specialKeys ++ printableKeys, bits <- [1..7]]
    printableKeys = [(ord c, Vty.KChar c) | c <- [' ' .. '~']]
    -- Caps Lock and Num Lock may be reported but are not Vty modifiers.
    lockBits = [0, 64, 128, 192 :: Int]
    sequenceFor code bits suffix = "\ESC[" ++ show code ++ parameter ++ [suffix]
      where parameter = if bits == 0 then "" else ';' : show (bits + 1)
    specialKeys = [(9, Vty.KChar '\t'), (13, Vty.KEnter), (27, Vty.KEsc), (127, Vty.KBS)]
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
