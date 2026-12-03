module Hach.TUI.Grapheme (graphemes) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Foreign.C.String (CString)
import Foreign.C.Types (CSize(..))
import System.IO.Unsafe (unsafePerformIO)

foreign import ccall unsafe "grapheme_next_character_break_utf8"
  c_nextCharacterBreak :: CString -> CSize -> IO CSize

-- | Split at Unicode extended grapheme cluster boundaries (UAX #29).
graphemes :: Text -> [Text]
graphemes = go . encodeUtf8
  where
    go bytes
      | BS.null bytes = []
      | otherwise =
          let (cluster, rest) = BS.splitAt (nextCharacterBreak bytes) bytes
          in decodeUtf8 cluster : go rest

-- The C function only reads the immutable bytes during this call. It returns
-- a byte count (not a Text character count) and advances on nonempty UTF-8.
nextCharacterBreak :: BS.ByteString -> Int
nextCharacterBreak bytes = unsafePerformIO $
  BSU.unsafeUseAsCStringLen bytes $ \(ptr, len) ->
    fromIntegral <$> c_nextCharacterBreak ptr (fromIntegral len)
{-# NOINLINE nextCharacterBreak #-}
