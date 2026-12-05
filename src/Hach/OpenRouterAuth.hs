module Hach.OpenRouterAuth (loginOpenRouter, savedOpenRouterKey) where

import Control.Exception (bracket, IOException, try)
import Control.Monad (unless)
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Hach.CredentialStore
import System.IO (hFlush, hGetEcho, hIsTerminalDevice, hPutStr, hPutStrLn, hSetEcho, stdin, stderr)

parseKey :: BS.ByteString -> Either Text Text
parseKey key
  | BS.null key || BS.length key > 4096 || BS.any (\b -> b < 33 || b > 126) key =
      Left "Expected a nonempty OpenRouter key without whitespace (4096 bytes maximum)."
  | otherwise = Right (TE.decodeUtf8 key)

savedOpenRouterKey :: IO (Either Text (Maybe Text))
savedOpenRouterKey = fmap (>>= traverse parseKey) (readRecord OpenRouterKey)

loginOpenRouter :: IO (Either Text ())
loginOpenRouter = do
  input <- try @IOException $ do
    tty <- hIsTerminalDevice stdin
    unless tty $ fail "interactive terminal required"
    bracket (hGetEcho stdin) (hSetEcho stdin) $ \_ -> do
      hSetEcho stdin False
      hPutStr stderr "OpenRouter API key (hidden): " >> hFlush stderr
      key <- B8.hGetLine stdin
      hPutStrLn stderr ""
      pure key
  case input of
    Left _ -> pure (Left "Enter the key at an interactive terminal.")
    Right bytes -> case parseKey bytes of
      Left err -> pure (Left err)
      Right _ -> writeRecord OpenRouterKey bytes
