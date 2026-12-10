module Hach.TUI.Terminal (buildTuiVty) where

import Control.Exception (finally, mask_, onException)
import Control.Monad (unless, when)
import Data.Bits (testBit)
import Data.Char (ord)
import Data.List (isPrefixOf)
import Data.Maybe (isJust)
import qualified Graphics.Vty as Vty
import qualified Graphics.Vty.Platform.Unix as VtyUnix
import Graphics.Vty.Platform.Unix.Settings (defaultSettings)
import System.Console.Terminfo (getCapability, setupTerm, tiGetOutput)
import System.Environment (lookupEnv)
import System.Posix.IO (stdInput)
import System.Posix.Terminal

buildTuiVty :: Bool -> IO Vty.Vty
buildTuiVty mouseEnabled = mask_ $ do
  term <- resolveTermName
  validateTerminalCapabilities term
  directITerm <- isDirectITerm term
  original <- getTerminalAttributes stdInput
  vty <- initVtyWithInlcr (buildVtyConfig directITerm) original
  configureOutputModes mouseEnabled directITerm original vty

resolveTermName :: IO String
resolveTermName =
  lookupEnv "TERM" >>= \case
    Just name | not (null name) -> pure name
    _ -> fail "TERM is not set"

-- Vty requires a cursor address, reset, clear screen, and clear line.
-- Validate these before Vty changes buffering or writes to the terminal.
validateTerminalCapabilities :: String -> IO ()
validateTerminalCapabilities term = do
  termInfo <- setupTerm term
  outputInfo <- if term == "xterm-color" then setupTerm "xterm" else pure termInfo
  unless (all (isJust . getCapability outputInfo . tiGetOutput) ["cup", "sgr0", "clear", "el"]) $
    fail "TERM lacks display capabilities"

isDirectITerm :: String -> IO Bool
isDirectITerm term = do
  program <- lookupEnv "TERM_PROGRAM"
  multiplexers <- traverse lookupEnv ["TMUX", "STY"]
  pure $
    program == Just "iTerm.app"
      && all (maybe True null) multiplexers
      && not (any (`isPrefixOf` term) ["screen", "tmux"])

buildVtyConfig :: Bool -> Vty.VtyUserConfig
buildVtyConfig directITerm =
  Vty.defaultConfig { Vty.configInputMap = ctrlJ : [m | directITerm, m <- enhancedInput] }
  where
    ctrlJ = (Nothing, "\r", Vty.EvKey (Vty.KChar 'j') [Vty.MCtrl])

setTtyAttrs :: TerminalAttributes -> IO ()
setTtyAttrs attrs = setTerminalAttributes stdInput attrs Immediately

-- Vty sets ICRNL on startup and again on resize/resume. Set INLCR
-- before it snapshots the tty: Return becomes LF (Vty Enter), Ctrl+J CR.
-- defaultSettings changes stdin buffering, so the RTS must snapshot the
-- original tty before we set INLCR.
initVtyWithInlcr :: Vty.VtyUserConfig -> TerminalAttributes -> IO Vty.Vty
initVtyWithInlcr config original =
  (do
    settings <- defaultSettings
    setTtyAttrs (withMode original MapLFtoCR)
    VtyUnix.mkVtyWithSettings config settings)
    `onException` setTtyAttrs original

configureOutputModes :: Bool -> Bool -> TerminalAttributes -> Vty.Vty -> IO Vty.Vty
configureOutputModes mouseEnabled directITerm original vty = do
  let output = Vty.outputIface vty
      send = Vty.outputByteBuffer output
      -- Vty only advertises this mode for a few TERM prefixes. Modern terminals
      -- using its generic terminfo backend can understand the same sequences.
      managedPaste = Vty.supportsMode output Vty.BracketedPaste
      close =
        unless managedPaste (send "\ESC[?2004l")
          `finally` (Vty.shutdown vty `finally` setTtyAttrs original)
      shutdown = mask_ $ do
        closed <- Vty.isShutdown vty
        unless closed $ when directITerm (send "\ESC[<u") `finally` close
  enableOutputModes output managedPaste mouseEnabled directITerm `onException` close
  pure vty { Vty.shutdown = shutdown }

enableOutputModes :: Vty.Output -> Bool -> Bool -> Bool -> IO ()
enableOutputModes output managedPaste mouseEnabled directITerm = do
  if managedPaste
    then Vty.setMode output Vty.BracketedPaste True
    else Vty.outputByteBuffer output "\ESC[?2004h"
  when mouseEnabled (Vty.setMode output Vty.Mouse True)
  when directITerm (Vty.outputByteBuffer output "\ESC[>1u")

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
    legacyByteAliases =
      [ ((Vty.KBS, [Vty.MShift]), Vty.KBS)
      , ((Vty.KEnter, [Vty.MShift]), Vty.KEnter)
      , ((Vty.KChar 'h', [Vty.MCtrl]), Vty.KBS)
      , ((Vty.KChar 'i', [Vty.MCtrl]), Vty.KChar '\t')
      , ((Vty.KChar 'm', [Vty.MCtrl]), Vty.KEnter)
      , ((Vty.KChar '[', [Vty.MCtrl]), Vty.KEsc)
      ]
    -- Preserve the legacy byte aliases now distinguished by CSI-u.
    keyEvent key modifiers =
      maybe (Vty.EvKey key modifiers) plain (lookup (key, modifiers) legacyByteAliases)
    plain key = Vty.EvKey key []
