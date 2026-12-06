{-# LANGUAGE OverloadedStrings #-}

module Hach.TUI.Prompt
  ( PromptBuffer
  , promptBuffer
  , promptText
  , promptLength
  , promptWidth
  , caretFromEnd
  , leftCharsReversed
  , rightChars
  , resizePrompt
  , wrapPrompt
  , moveCaretTo
  , editAtCaret
  , promptWindow
  , expandPromptTabs
  , displayColWidth
  , displayWidth
  ) where

import qualified Data.Foldable as Foldable
import Data.Sequence (Seq, ViewR(..), (|>))
import qualified Data.Sequence as Seq
import Data.String (IsString(..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Graphics.Vty as Vty

-- Rows before the caret keep their characters in reverse edit order and
-- share their rendered Text between frames. Counts are code points and columns.
data Row = Row !Int !Int [Char] Text

-- The suffix stays in reading order. Inserting at Home leaves it shared.
data PromptBuffer = PromptBuffer
  { promptWidth :: !Int
  , leftLength :: !Int
  , leftRows :: !(Seq Row)
  , caretFromEnd :: !Int
  , rightChars :: ![Char]
  }

instance IsString PromptBuffer where
  fromString = promptBuffer . T.pack

instance Eq PromptBuffer where
  a == b = caretFromEnd a == caretFromEnd b && promptText a == promptText b

instance Show PromptBuffer where
  showsPrec n = showsPrec n . promptText

promptBuffer :: Text -> PromptBuffer
promptBuffer = wrapPrompt 76

promptLength :: PromptBuffer -> Int
promptLength p = leftLength p + caretFromEnd p

promptText :: PromptBuffer -> Text
promptText p = T.concat (map rowText (Foldable.toList (leftRows p)) ++ [T.pack (rightChars p)])

resizePrompt :: Int -> PromptBuffer -> PromptBuffer
resizePrompt width p
  | width == promptWidth p = p
  | otherwise = p { promptWidth = width, leftRows = Foldable.foldl' (appendChar width) Seq.empty (reverse (leftCharsReversed p)) }

wrapPrompt :: Int -> Text -> PromptBuffer
wrapPrompt width text =
  PromptBuffer width (T.length text) (T.foldl' (appendChar width) Seq.empty text) 0 []

promptTabWidth :: Int
promptTabWidth = 4

expandPromptTabs :: Text -> Text
expandPromptTabs = T.replace "\t" (T.replicate promptTabWidth " ")

displayColWidth :: Char -> Int
displayColWidth '\t' = promptTabWidth
displayColWidth c = max 0 (Vty.safeWcwidth c)

displayWidth :: Text -> Int
displayWidth = T.foldl' (\n c -> n + displayColWidth c) 0

mkRow :: Int -> Int -> [Char] -> Row
mkRow count cols chars = Row count cols chars (T.pack (reverse chars))

rowText :: Row -> Text
rowText (Row _ _ _ contents) = contents

appendChar :: Int -> Seq Row -> Char -> Seq Row
-- Keep the hard break in the new row for text reconstruction and editing.
appendChar _ rows '\n' = (if Seq.null rows then Seq.singleton (mkRow 0 0 []) else rows) |> mkRow 1 0 "\n"
appendChar width rows c = case Seq.viewr rows of
  prefix :> Row n w chars _
    | cols == 0 || w + cols <= width -> prefix |> mkRow (n + 1) (w + cols) (c : chars)
  _ -> rows |> mkRow 1 cols [c]
  where
    cols = displayColWidth c

leftCharsReversed :: PromptBuffer -> [Char]
leftCharsReversed = go . leftRows
  where
    go rows = case Seq.viewr rows of
      EmptyR -> []
      prefix :> Row _ _ chars _ -> chars ++ go prefix

trimRows :: Int -> Seq Row -> Seq Row
trimRows 0 rows = rows
trimRows n rows = case Seq.viewr rows of
  EmptyR -> Seq.empty
  prefix :> Row len cols chars _
    | n >= len -> trimRows (n - len) prefix
    | otherwise ->
        let (gone, kept) = splitAt n chars
        in prefix |> mkRow (len - n) (cols - sum (map displayColWidth gone)) kept

editAtCaret :: Int -> Int -> [Char] -> PromptBuffer -> PromptBuffer
editAtCaret removeLeft removeRight inserted p = p
  { leftLength = leftLength p - removeLeft + length inserted
  , leftRows = Foldable.foldl' (appendChar (promptWidth p)) (trimRows removeLeft (leftRows p)) inserted
  , caretFromEnd = caretFromEnd p - removeRight
  , rightChars = drop removeRight (rightChars p)
  }

moveCaretTo :: Int -> PromptBuffer -> PromptBuffer
moveCaretTo offset p
  | delta > 0 = (editAtCaret delta 0 [] p)
      { caretFromEnd = offset, rightChars = reverse (take delta (leftCharsReversed p)) ++ rightChars p }
  | otherwise = editAtCaret 0 forward (take forward (rightChars p)) p
  where
    delta = offset - caretFromEnd p
    forward = negate delta

-- Reflow only the visible part of the suffix. One extra row determines
-- whether a caret on a wrap boundary belongs on the next line.
promptWindow :: Int -> Int -> PromptBuffer -> (Int, (Int, Int), [Text])
promptWindow width height prompt =
  (start, (caretRow - start, caretCol), map (T.dropWhile (== '\n') . rowText) (Foldable.toList visible))
  where
    p = resizePrompt width prompt
    prefix = leftRows p
    rowCount = Seq.length prefix
    rows = fill prefix (rightChars p)
    fill acc (c:cs) | Seq.length acc <= rowCount + height = fill (appendChar width acc c) cs
    fill acc _ = acc
    (caretRow, caretCol) = case Seq.viewr prefix of
      EmptyR -> (0, 0)
      _ :> Row n cols _ _ -> case Seq.index rows (rowCount - 1) of
        Row finalLen _ _ _
          | finalLen == n && (cols >= width || softContinuation) -> (rowCount, 0)
          | otherwise -> (rowCount - 1, cols)
    softContinuation = case Seq.lookup rowCount rows of
      Just row -> not ("\n" `T.isPrefixOf` rowText row)
      Nothing -> False
    laidOut
      | caretRow == rowCount && not softContinuation = Seq.insertAt rowCount (mkRow 0 0 []) rows
      | otherwise = rows
    start = min caretRow (max 0 (Seq.length laidOut - height))
    visible = Seq.take height (Seq.drop start laidOut)
