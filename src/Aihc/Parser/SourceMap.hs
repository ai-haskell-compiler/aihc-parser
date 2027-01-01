{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Parser.SourceMap
-- Description : The file, line and column of a source span
-- License     : Unlicense
--
-- A 'SourceSpan' holds only byte offsets. This module finds the file name, the
-- lines and the columns of a span:
--
-- @
-- let sourceMap = 'mkSourceMap' config input
--  in 'locateSpan' sourceMap (moduleSourceSpan modu)
-- @
--
-- Make one 'SourceMap' for each input, and use it for all spans of the input.
-- The map is lazy: if a program does not locate a span, the map costs nothing.
module Aihc.Parser.SourceMap
  ( SourceMap,
    mkSourceMap,
    SourceLocation (..),
    locateSpan,
  )
where

import Aihc.Parser.Lex (LexerState (..), mkInitialLexerState, moduleExtensions, scanStates)
import Aihc.Parser.Lex.Directives (directiveSteps)
import Aihc.Parser.Lex.Types (advanceChars)
import Aihc.Parser.Syntax.Core (SourceSpan, noSourceSpan, sourceSpanEndOffset, sourceSpanStartOffset)
import Aihc.Parser.Types (ParserConfig (..))
import Data.Array.Unboxed (UArray, bounds, elems, listArray, (!))
import Data.Bits ((.&.))
import Data.Char (isSpace)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List qualified as List
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Array qualified as A
import Data.Text.Internal qualified as TI
import Data.Text.Unsafe qualified as TU

-- | The data that finds the lines and columns of one input.
data SourceMap = SourceMap
  { mapInput :: !Text,
    -- | The byte offset of the start of each line.
    mapLineStarts :: UArray Int Int,
    -- | Known positions by byte offset: the start of the input, the end of
    -- each directive, and points at fixed distances in each long line. The
    -- points keep the time to find a column independent of the length of the
    -- line.
    mapAnchors :: IntMap Anchor
  }

-- | A known position: the source name, the line and the column.
data Anchor = Anchor !Text !Int !Int

-- | The position of a span. The first line and the first column are 1. A tab
-- moves to the next tab stop, and the tab stops are 8 columns apart. The end
-- is the position after the last character.
data SourceLocation = SourceLocation
  { -- | The source name of the configuration, or the name that a @LINE@
    -- pragma or a @#line@ directive gives.
    locationSourceName :: !Text,
    locationStartLine :: !Int,
    locationStartCol :: !Int,
    locationEndLine :: !Int,
    locationEndCol :: !Int
  }
  deriving (Eq, Ord, Show)

-- | Make the map of an input. The arguments must be the arguments that the
-- parser got.
--
-- The extensions are necessary only for an input with a @LINE@ pragma, a
-- @COLUMN@ pragma or a @#line@ directive. For such an input, the function
-- searches for the directives. It runs the lexer only if the search of
-- "Aihc.Parser.Lex.Directives" cannot read the input.
mkSourceMap :: ParserConfig -> Text -> SourceMap
mkSourceMap cfg input =
  anchorLongLines
    SourceMap
      { mapInput = input,
        mapLineStarts = lineStarts input,
        mapAnchors =
          IntMap.fromDistinctAscList $
            (0, stateAnchor start) : if mayHaveDirective input then directiveAnchors steps else []
      }
  where
    (env, start) =
      mkInitialLexerState (parserSourceName cfg) (moduleExtensions (parserExtensions cfg) input) input
    steps = fromMaybe lexerSteps (directiveSteps env start)
    lexerSteps = let states = scanStates env start in zip (start : states) states

-- | Add an anchor to each long line at each 'anchorDistance' bytes. The
-- offsets increase, thus the position of a point starts at the point before it.
anchorLongLines :: SourceMap -> SourceMap
anchorLongLines sourceMap = sourceMap {mapAnchors = List.foldl' addAnchor (mapAnchors sourceMap) points}
  where
    input = mapInput sourceMap
    starts = elems (mapLineStarts sourceMap)
    points =
      [ until (isBoundary input) (subtract 1) point
      | (start, next) <- zip starts (drop 1 starts <> [TU.lengthWord8 input]),
        point <- takeWhile (< next) (drop 1 (iterate (+ anchorDistance) start))
      ]
    addAnchor anchors point =
      let !anchor = locateOffset sourceMap {mapAnchors = anchors} point
       in IntMap.insert point anchor anchors

-- | The maximum number of bytes between two known positions in one line. Few
-- lines are longer, thus most inputs have no anchors for long lines.
anchorDistance :: Int
anchorDistance = 1024

-- | The position of a span. The result is 'Nothing' for 'noSourceSpan'.
--
-- The span must come from the input of the map. The result is also 'Nothing'
-- if an offset is not in the input, or is not at the start of a character.
-- Such a span comes from a different input.
locateSpan :: SourceMap -> SourceSpan -> Maybe SourceLocation
locateSpan sourceMap span'
  | span' == noSourceSpan = Nothing
  | not (isBoundary input startOffset && isBoundary input endOffset) = Nothing
  | otherwise =
      let Anchor name startLine startCol = locateOffset sourceMap startOffset
          Anchor _ endLine endCol = locateOffset sourceMap endOffset
       in Just (SourceLocation name startLine startCol endLine endCol)
  where
    input = mapInput sourceMap
    startOffset = sourceSpanStartOffset span'
    endOffset = sourceSpanEndOffset span'

-- | Whether a byte offset is at the start of a character or at the end of the
-- text. 'locateOffset' uses functions that do not examine the bounds. Thus a
-- different offset can make them read memory that is not in the text.
isBoundary :: Text -> Int -> Bool
isBoundary (TI.Text arr off len) offset
  | offset < 0 || offset > len = False
  | offset == len = True
  | otherwise = A.unsafeIndex arr (off + offset) .&. 0xC0 /= 0x80

-- | The position of a byte offset. 'isBoundary' must be true for the offset.
locateOffset :: SourceMap -> Int -> Anchor
locateOffset sourceMap offset =
  case IntMap.lookupLE offset (mapAnchors sourceMap) of
    Nothing -> Anchor "" 1 1
    Just (anchorOffset, Anchor name line col)
      | lineStart > anchorOffset ->
          let anchorIndex = lineIndexAt starts anchorOffset
           in Anchor name (line + lineIndex - anchorIndex) (advanceCol lineStart 1)
      | otherwise -> Anchor name line (advanceCol anchorOffset col)
  where
    starts = mapLineStarts sourceMap
    lineIndex = lineIndexAt starts offset
    lineStart = starts ! lineIndex
    -- The column at the offset, from a known column at an offset before it on
    -- the same line.
    advanceCol from col = T.foldl' nextCol col (sliceBytes from offset (mapInput sourceMap))

-- | The column after a character that is not a line break. 'advanceChars' has
-- the same rule.
nextCol :: Int -> Char -> Int
nextCol !col '\t' = col + 8 - ((col - 1) `mod` 8)
nextCol !col _ = col + 1

sliceBytes :: Int -> Int -> Text -> Text
sliceBytes from to = TU.takeWord8 (to - from) . TU.dropWord8 from

-- | The index of the last line that starts at or before an offset.
lineIndexAt :: UArray Int Int -> Int -> Int
lineIndexAt starts offset = search low0 high0
  where
    (low0, high0) = bounds starts
    -- The line at @low@ starts at or before the offset, and each line after
    -- @high@ starts after it.
    search !low !high
      | low >= high = low
      | starts ! middle <= offset = search middle high
      | otherwise = search low (middle - 1)
      where
        middle = (low + high + 1) `div` 2

lineStarts :: Text -> UArray Int Int
lineStarts input = listArray (0, T.count "\n" input) (0 : go 0 input)
  where
    go !offset text =
      case T.break (== '\n') text of
        (line, rest)
          | T.null rest -> []
          | otherwise ->
              let next = offset + TU.lengthWord8 line + 1
               in next : go next (TU.dropWord8 1 rest)

-- | Whether the text can have a directive. The result can be 'True' for an
-- input without directives, but it is never 'False' for an input with one. A
-- @#line@ directive starts at the first column.
mayHaveDirective :: Text -> Bool
mayHaveDirective input =
  "#" `T.isPrefixOf` input
    || "\n#" `T.isInfixOf` input
    || any (isControlPragma . T.drop 3 . snd) (T.breakOnAll "{-#" input)
  where
    isControlPragma body =
      let keyword = T.toUpper (T.take 6 (T.dropWhile isSpace body))
       in "LINE" `T.isPrefixOf` keyword || keyword == "COLUMN"

-- | The positions after the steps of the lexer that changed the position in a
-- different way than the text of the step does. A step is the states before
-- and after it.
directiveAnchors :: [(LexerState, LexerState)] -> [(Int, Anchor)]
directiveAnchors steps =
  [ (lexerByteOffset after, stateAnchor after)
  | (from, after) <- steps,
    let consumed = TU.takeWord8 (lexerByteOffset after - lexerByteOffset from) (lexerInput from)
        natural = advanceChars consumed from,
    lexerLine natural /= lexerLine after
      || lexerCol natural /= lexerCol after
      || lexerLogicalSourceName natural /= lexerLogicalSourceName after
  ]

stateAnchor :: LexerState -> Anchor
stateAnchor st = Anchor (lexerLogicalSourceName st) (lexerLine st) (lexerCol st)
