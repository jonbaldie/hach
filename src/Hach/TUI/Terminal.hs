module Hach.TUI.Terminal
  ( buildTuiVty
  , buildTuiVtyWithTheme
  ) where

import Control.Concurrent (threadWaitRead)
import Control.Exception (bracket_, finally, mask_, onException)
import Control.Monad (unless, when)
import Data.Bits (testBit)
import qualified Data.ByteString as BS
import Data.Char (ord)
import Data.Either (fromRight)
import Data.List (isPrefixOf)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (castPtr)
import GHC.Clock (getMonotonicTime)
import qualified Graphics.Vty as Vty
import qualified Graphics.Vty.Platform.Unix as VtyUnix
import Graphics.Vty.Platform.Unix.Settings (defaultSettings, settingTermName)
import Hach.Exception (trySync)
import Hach.TUI.Theme
  ( Rgb
  , ThemeProbeInput(..)
  , ThemeResolution
  , hasDa1Response
  , parseOsc11Response
  , resolveTheme
  , shouldProbeTerminalTheme
  )
import System.Console.Terminfo (getCapability, setupTerm, tiGetOutput)
import System.Environment (lookupEnv)
import System.Posix.IO (fdReadBuf, fdWriteBuf, stdInput, stdOutput)
import System.Posix.Terminal
import System.Posix.Types (Fd)
import System.Timeout (timeout)

buildTuiVty :: Bool -> IO Vty.Vty
buildTuiVty mouseEnabled = mask_ $ do
  term <- resolveTermName
  validateTerminalCapabilities term
  directITerm <- isDirectITerm term
  original <- getTerminalAttributes stdInput
  vty <- initVtyWithInlcr term (buildVtyConfig directITerm) original
  configureOutputModes mouseEnabled directITerm original vty

buildTuiVtyWithTheme :: Bool -> Maybe Text -> IO (Vty.Vty, ThemeResolution)
buildTuiVtyWithTheme mouseEnabled mSetting = do
  term <- resolveTermName
  validateTerminalCapabilities term
  directITerm <- isDirectITerm term
  original <- getTerminalAttributes stdInput
  resolved <- resolveStartupTheme mSetting term original
  vty <- mask_ $ do
    rawVty <- initVtyWithInlcr term (buildVtyConfig directITerm) original
    configureOutputModes mouseEnabled directITerm original rawVty
  pure (vty, resolved)

resolveStartupTheme :: Maybe Text -> String -> TerminalAttributes -> IO ThemeResolution
resolveStartupTheme mSetting term original
  | not (shouldProbeTerminalTheme mSetting) =
      pure (resolveTheme (ThemeProbeInput mSetting Nothing Nothing))
  | otherwise = do
      inMux <- isInMultiplexer term
      mOsc11 <- if inMux then pure Nothing else probeOsc11Background original
      mColorFgBg <- fmap T.pack <$> lookupEnv "COLORFGBG"
      pure (resolveTheme (ThemeProbeInput mSetting mOsc11 mColorFgBg))

-- BEL terminates the OSC 11 query for broadest terminal compatibility and
-- avoids hanging naive OSC strippers that only scan for BEL.
osc11Query :: BS.ByteString
osc11Query = "\ESC]11;?\BEL\ESC[c"

osc11DeadlineSeconds :: Double
osc11DeadlineSeconds = 0.08

osc11MaxBytes :: Int
osc11MaxBytes = 4096

probeAttrs :: TerminalAttributes -> TerminalAttributes
probeAttrs original =
  let noCanon = withoutMode original ProcessInput
      noEcho = withoutMode noCanon EnableEcho
      minZero = withMinInput noEcho 0
  in withTime minZero 0

writeAllFd :: Fd -> BS.ByteString -> IO ()
writeAllFd fd bs
  | BS.null bs = pure ()
  | otherwise = do
      written <- BS.useAsCStringLen bs $ \(ptr, len) ->
        fdWriteBuf fd (castPtr ptr) (fromIntegral len)
      when (written > 0) $
        writeAllFd fd (BS.drop (fromIntegral written) bs)

readFdChunk :: Fd -> Int -> IO BS.ByteString
readFdChunk fd maxBytes =
  allocaBytes maxBytes $ \buf -> do
    n <- fdReadBuf fd buf (fromIntegral maxBytes)
    if n == 0
      then pure BS.empty
      else BS.packCStringLen (castPtr buf, fromIntegral n)

readOsc11UntilDa1 :: Double -> BS.ByteString -> IO BS.ByteString
readOsc11UntilDa1 deadline acc
  | hasDa1Response acc || BS.length acc >= osc11MaxBytes = pure acc
  | otherwise = do
      now <- getMonotonicTime
      let remainingUs = floor ((deadline - now) * 1000000)
      if remainingUs <= 0
        then pure acc
        else timeout remainingUs (threadWaitRead stdInput) >>= \case
          Nothing -> pure acc
          Just () -> do
            chunk <- readFdChunk stdInput 256
            if BS.null chunk
              then pure acc
              else readOsc11UntilDa1 deadline (acc <> chunk)

probeOsc11Background :: TerminalAttributes -> IO (Maybe Rgb)
probeOsc11Background original =
  fromRight Nothing <$> trySync (bracket_ (setTtyAttrs (probeAttrs original)) (setTtyAttrs original) runProbe)
  where
    runProbe = do
      writeAllFd stdOutput osc11Query
      deadline <- (+ osc11DeadlineSeconds) <$> getMonotonicTime
      parseOsc11Response <$> readOsc11UntilDa1 deadline BS.empty

resolveTermName :: IO String
resolveTermName =
  lookupEnv "TERM" >>= \case
    -- Vty selects its mouse-capable backend by TERM prefix. These terminals
    -- support xterm mouse reports; keep the original TERM for subprocesses.
    Just name | name `elem` ["alacritty", "alacritty-direct", "foot", "foot-direct"] -> pure "xterm-256color"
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

isInMultiplexer :: String -> IO Bool
isInMultiplexer term = do
  multiplexers <- traverse lookupEnv ["TMUX", "STY"]
  pure $
    any (maybe False (not . null)) multiplexers
      || any (`isPrefixOf` term) ["screen", "tmux"]

isDirectITerm :: String -> IO Bool
isDirectITerm term = do
  program <- lookupEnv "TERM_PROGRAM"
  inMux <- isInMultiplexer term
  pure (program == Just "iTerm.app" && not inMux)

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
initVtyWithInlcr :: String -> Vty.VtyUserConfig -> TerminalAttributes -> IO Vty.Vty
initVtyWithInlcr term config original =
  (do
    settings <- defaultSettings
    setTtyAttrs (withMode original MapLFtoCR)
    VtyUnix.mkVtyWithSettings config settings { settingTermName = term })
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
