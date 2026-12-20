-- |
-- Module      : Aihc.Parser.FlatLayout.Tokens
-- Description : The compact token array of the flatparse prototype
-- License     : Unlicense
--
-- A 'TokTable' keeps each token in unboxed arrays: a tag byte, the start and
-- end byte offsets, and the byte offset of the start of its line. There is no
-- record and no 'Text' for each token. The parser gets the text of a token as
-- a slice of the source only when it needs it.
--
-- The tag bytes are also a 'ByteString', which flatparse reads. The byte
-- offset of a tag in that 'ByteString' is the token index.
module Aihc.Parser.FlatLayout.Tokens
  ( Tag (..),
    TokTable (..),
    tokenText,
    tokenLine,
    tokenCol,
    tokenAtLineStart,
    offsetLineCol,
  )
where

import Data.Array.Base (unsafeAt)
import Data.Array.Unboxed (UArray)
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe qualified as BSU
import Data.Int (Int32)
import Data.Text (Text)
import Data.Text.Unsafe qualified as TU

-- | The kind of a token, as the grammar of the prototype sees it.
data Tag
  = TagVarId
  | TagConId
  | TagVarSym
  | TagConSym
  | TagLiteral
  | TagLParen
  | TagRParen
  | TagLBracket
  | TagRBracket
  | TagComma
  | TagSemicolon
  | TagLBrace
  | TagRBrace
  | TagBacktick
  | TagUnderscore
  | TagEquals
  | TagPipe
  | TagLeftArrow
  | TagRightArrow
  | TagBackslash
  | TagLet
  | TagIn
  | TagWhere
  | TagCase
  | TagOf
  | TagDo
  | TagIf
  | TagThen
  | TagElse
  | TagModule
  | -- | A token that the prototype grammar does not use.
    TagUnsupported
  | TagEOF
  deriving (Eq, Show, Enum, Bounded)

-- | The tokens of one source. The arrays can be longer than
-- 'tokTableCount'; the entries after it have no meaning.
data TokTable = TokTable
  { tokTableCount :: !Int,
    -- | The source text. Token texts are slices of it.
    tokTableSource :: !Text,
    -- | The UTF-8 bytes of the source, the same bytes as 'tokTableSource'.
    tokTableSourceBytes :: !ByteString,
    tokTableStarts :: !(UArray Int Int32),
    tokTableEnds :: !(UArray Int Int32),
    -- | The byte offset of the start of the line of each token.
    tokTableLineStarts :: !(UArray Int Int32)
  }

-- | The source text of token @i@. The result shares the source; it is not a
-- copy.
tokenText :: TokTable -> Int -> Text
tokenText table i =
  TU.takeWord8 (end - start) (TU.dropWord8 start (tokTableSource table))
  where
    start = offsetAt (tokTableStarts table) i
    end = offsetAt (tokTableEnds table) i

-- | Token @i@ is the first token on its line.
tokenAtLineStart :: TokTable -> Int -> Bool
tokenAtLineStart table i =
  i == 0 || unsafeAt (tokTableEnds table) (i - 1) <= unsafeAt (tokTableLineStarts table) i

offsetAt :: UArray Int Int32 -> Int -> Int
offsetAt arr i = fromIntegral (unsafeAt arr i)
{-# INLINE offsetAt #-}

-- | The column of token @i@, from 1. A tab moves to the next multiple of 8
-- plus 1, and a UTF-8 character counts as one column. The function scans the
-- line from its start, so the parser calls it only when necessary.
tokenCol :: TokTable -> Int -> Int
tokenCol table i =
  columnBetween
    (tokTableSourceBytes table)
    (offsetAt (tokTableLineStarts table) i)
    (offsetAt (tokTableStarts table) i)

-- | The line of token @i@, from 1. This scans the source; use it for error
-- messages only.
tokenLine :: TokTable -> Int -> Int
tokenLine table i = fst (offsetLineCol (tokTableSourceBytes table) (offsetAt (tokTableStarts table) i))

-- | The line and column of a byte offset. This scans the source; use it for
-- error messages only.
offsetLineCol :: ByteString -> Int -> (Int, Int)
offsetLineCol bytes off = (line, columnBetween bytes lineStart off)
  where
    before = BS.take off bytes
    line = 1 + BS.count 10 before
    lineStart = maybe 0 (+ 1) (BS.elemIndexEnd 10 before)

columnBetween :: ByteString -> Int -> Int -> Int
columnBetween bytes from to = go from 1
  where
    go !k !col
      | k >= to = col
      | otherwise =
          let w = BSU.unsafeIndex bytes k
           in if w == 9
                then go (k + 1) (col + 8 - ((col - 1) `mod` 8))
                else
                  if w .&. 0xC0 == 0x80
                    then go (k + 1) col
                    else go (k + 1) (col + 1)
