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
  [ (Nothing, "\ESC[27u", Vty.EvKey Vty.KEsc [])
  , (Nothing, "\ESC[11~", Vty.EvKey (Vty.KFun 1) [])
  ] ++
  [ (Nothing, "\ESC[" ++ show code ++ ";" ++ show (bits + 1) ++ "u", keyEvent key modifiers)
  | (code, key) <- specialKeys ++ [(ord c, Vty.KChar c) | c <- [' ' .. '~']]
  , bits <- [1 :: Int .. 7]
  , let modifiers = [m | (bit, m) <- zip [0..] [Vty.MShift, Vty.MMeta, Vty.MCtrl], testBit bits bit]
  ]
  where
    specialKeys = [(9, Vty.KChar '\t'), (13, Vty.KEnter), (27, Vty.KEsc), (127, Vty.KBS)]
    keyEvent Vty.KBS [Vty.MShift] = Vty.EvKey Vty.KBS []
    keyEvent key modifiers = Vty.EvKey key modifiers
