{-# LANGUAGE BangPatterns #-}

-- |
-- Module      : Aihc.Parser.Internal.Flat.Tokens
-- Description : The compact token array of the flat parser
--
-- The lexer of the flat parser writes the tokens into a 'Tokens'
-- value. 'Tokens' keeps no 'LexToken' record and no token text:
--
-- * A boxed array holds the kind of each token.
--
-- * An unboxed array holds two words for each token. The first word is the
--   'SourceSpan': the start and end byte offsets. The second word holds the
--   start column in the high half, the line start flag in bit 0, and the
--   layout class ('LayoutClass') in bits 1 to 3. The layout rule reads the
--   column, the flag and the class from this array, thus it does not read the
--   kind of the token.
--
-- * The text of a token is the part of the input between its byte offsets.
--   'textAt' makes the 'Text' value only when the parser asks for it.
--
-- The parser sees a token as a 'Token': the arrays and an index. The
-- functions on a 'Token' have the names of the fields of 'LexToken'.
module Aihc.Parser.Internal.Flat.Tokens
  ( Tokens (..),
    tokenCount,
    kindAt,
    spanAt,
    spanBetween,
    emptySpanBefore,
    emptySpanAfter,
    textAt,
    atLineStartAt,
    bracketChange,
    bracketEnds,
    afterBracketAt,
    LayoutClass,
    layoutClassAt,
    layoutClassOf,
    classOrdinary,
    classPragma,
    classCloser,
    classWhereIn,
    classThenElse,
    flagsWord,
    startColAt,
    Token,
    tokenIndex,
    tokenAt,
    lexTokenKind,
    lexTokenText,
    lexTokenSpan,
    lexTokenAtLineStart,
    lexTokenAt,
    tokensToList,
    wordsPerToken,
  )
where

import Aihc.Parser.Internal.Testing (LexToken (LexToken), LexTokenKind (..), TokenOrigin (..))
import Aihc.Parser.Internal.Testing qualified as Lex
import Aihc.Parser.Internal.Types (SourceSpan (PackedSourceSpan))
import Data.Array.Base (UArray, newArray, unsafeAt, unsafeWrite)
import Data.Array.ST (runSTUArray)
import Data.Bits (shiftL, shiftR, testBit, (.&.), (.|.))
import Data.Text (Text)
import Data.Text.Internal (Text (..))
import Data.Word (Word64)
import GHC.Arr (Array)
import GHC.Arr qualified as Arr

-- | The tokens of an input. The last token is 'TkEOF'.
data Tokens = Tokens
  { -- | The count of tokens.
    tokensCount :: !Int,
    -- | The kind of each token.
    tokensKinds :: !(Array Int LexTokenKind),
    -- | 'wordsPerToken' words for each token.
    tokensWords :: !(UArray Int Word64),
    -- | The input. The byte offsets of the tokens are relative to its start.
    tokensInput :: !Text,
    -- | The result of 'bracketEnds'. The value is lazy, because the lexer
    -- makes the tokens also for callers that do not parse them.
    tokensBracketEnds :: UArray Int Int
  }

-- | The count of words for each token in 'tokensWords'.
wordsPerToken :: Int
wordsPerToken = 2

tokenCount :: Tokens -> Int
tokenCount = tokensCount
{-# INLINE tokenCount #-}

wordAt :: Tokens -> Int -> Int -> Word64
wordAt toks i k = unsafeAt (tokensWords toks) (wordsPerToken * i + k)
{-# INLINE wordAt #-}

-- | The kind of the token at an index. The index must be less than the
-- token count. This applies to all accessors.
kindAt :: Tokens -> Int -> LexTokenKind
kindAt toks = Arr.unsafeAt (tokensKinds toks)
{-# INLINE kindAt #-}

-- | The span of the token at an index.
spanAt :: Tokens -> Int -> SourceSpan
spanAt toks i = PackedSourceSpan (wordAt toks i 0)
{-# INLINE spanAt #-}

-- | The span from the start of the token at the first index to the end of
-- the token at the second index. This is 'mergeSourceSpans' of the two
-- token spans.
spanBetween :: Tokens -> Int -> Int -> SourceSpan
spanBetween toks i j =
  PackedSourceSpan ((wordAt toks i 0 .&. 0xffffffff00000000) .|. (wordAt toks j 0 .&. 0xffffffff))
{-# INLINE spanBetween #-}

-- | The empty span at the start of the token.
emptySpanBefore :: Tokens -> Int -> SourceSpan
emptySpanBefore toks i =
  let startOff = wordAt toks i 0 .&. 0xffffffff00000000
   in PackedSourceSpan (startOff .|. (startOff `shiftR` 32))
{-# INLINE emptySpanBefore #-}

-- | The empty span at the end of the token.
emptySpanAfter :: Tokens -> Int -> SourceSpan
emptySpanAfter toks i =
  let endOff = wordAt toks i 0 .&. 0xffffffff
   in PackedSourceSpan ((endOff `shiftL` 32) .|. endOff)
{-# INLINE emptySpanAfter #-}

textAt :: Tokens -> Int -> Text
textAt toks i =
  case tokensInput toks of
    Text arr off _ ->
      let offsets = wordAt toks i 0
          s = fromIntegral (offsets `shiftR` 32)
          e = fromIntegral (offsets .&. 0xffffffff)
       in Text arr (off + s) (e - s)
{-# INLINE textAt #-}

-- | 'True' if only white space comes before the token on its line.
atLineStartAt :: Tokens -> Int -> Bool
atLineStartAt toks i = testBit (wordAt toks i 1) 0
{-# INLINE atLineStartAt #-}

-- | 1 for an opening bracket, -1 for a closing bracket, and 0 for each
-- other token.
bracketChange :: LexTokenKind -> Int
bracketChange kind =
  case kind of
    TkSpecialLParen -> 1
    TkSpecialUnboxedLParen -> 1
    TkSpecialLBracket -> 1
    TkSpecialLBrace -> 1
    TkBananaOpen -> 1
    TkTHExpQuoteOpen -> 1
    TkTHTypedQuoteOpen -> 1
    TkTHDeclQuoteOpen -> 1
    TkTHTypeQuoteOpen -> 1
    TkTHPatQuoteOpen -> 1
    TkSpecialRParen -> -1
    TkSpecialUnboxedRParen -> -1
    TkSpecialRBracket -> -1
    TkSpecialRBrace -> -1
    TkBananaClose -> -1
    TkTHExpQuoteClose -> -1
    TkTHTypedQuoteClose -> -1
    _ -> 0

-- | For each opening bracket, the index after the bracket that closes it. The
-- index is the token count if no bracket closes it. The scan does not compare
-- the kinds of the two brackets. The values for other tokens have no meaning.
bracketEnds :: Int -> Array Int LexTokenKind -> UArray Int Int
bracketEnds count kinds = runSTUArray $ do
  ends <- newArray (0, count - 1) count
  let go !i open
        | i >= count = pure ()
        | otherwise =
            case bracketChange (Arr.unsafeAt kinds i) of
              0 -> go (i + 1) open
              1 -> go (i + 1) (i : open)
              _ ->
                case open of
                  [] -> go (i + 1) []
                  start : outer -> unsafeWrite ends start (i + 1) *> go (i + 1) outer
  go 0 []
  pure ends

-- | The index after the bracket that closes the opening bracket at an index.
afterBracketAt :: Tokens -> Int -> Int
afterBracketAt toks = unsafeAt (tokensBracketEnds toks)
{-# INLINE afterBracketAt #-}

-- | The class of a token for the layout rule.
type LayoutClass = Word64

-- | A token that the layout rule does not treat specially.
classOrdinary :: LayoutClass
classOrdinary = 0

-- | A 'TkPragma' token.
classPragma :: LayoutClass
classPragma = 1

-- | A token that always closes an implicit layout context: a closing
-- bracket, a closing quote bracket, @}@ or the end of the input.
classCloser :: LayoutClass
classCloser = 2

-- | @where@ or @in@.
classWhereIn :: LayoutClass
classWhereIn = 3

-- | @then@ or @else@.
classThenElse :: LayoutClass
classThenElse = 4

-- | The layout class of a token kind.
layoutClassOf :: LexTokenKind -> LayoutClass
layoutClassOf kind =
  case kind of
    TkPragma _ -> classPragma
    TkSpecialRParen -> classCloser
    TkSpecialUnboxedRParen -> classCloser
    TkSpecialRBracket -> classCloser
    TkTHExpQuoteClose -> classCloser
    TkTHTypedQuoteClose -> classCloser
    TkSpecialRBrace -> classCloser
    TkEOF -> classCloser
    TkKeywordWhere -> classWhereIn
    TkKeywordIn -> classWhereIn
    TkKeywordThen -> classThenElse
    TkKeywordElse -> classThenElse
    _ -> classOrdinary

-- | The second word of a token: the start column, the line start flag, and
-- the layout class of the kind.
flagsWord :: Bool -> LexTokenKind -> Int -> Word64
flagsWord atLS kind col =
  (fromIntegral col `shiftL` 32)
    .|. (layoutClassOf kind `shiftL` 1)
    .|. (if atLS then 1 else 0)
{-# INLINE flagsWord #-}

-- | The layout class of the token.
layoutClassAt :: Tokens -> Int -> LayoutClass
layoutClassAt toks i = (wordAt toks i 1 `shiftR` 1) .&. 7
{-# INLINE layoutClassAt #-}

-- | The start column of the token.
startColAt :: Tokens -> Int -> Int
startColAt toks i = fromIntegral (wordAt toks i 1 `shiftR` 32)
{-# INLINE startColAt #-}

-- | A token of the parser: the tokens and the index of the token. The
-- functions on a 'Token' read the arrays when the parser calls them.
data Token = Token !Tokens !Int

tokenAt :: Tokens -> Int -> Token
tokenAt = Token
{-# INLINE tokenAt #-}

-- | The index of the token.
tokenIndex :: Token -> Int
tokenIndex (Token _ i) = i
{-# INLINE tokenIndex #-}

lexTokenKind :: Token -> LexTokenKind
lexTokenKind (Token toks i) = kindAt toks i
{-# INLINE lexTokenKind #-}

lexTokenText :: Token -> Text
lexTokenText (Token toks i) = textAt toks i
{-# INLINE lexTokenText #-}

lexTokenSpan :: Token -> SourceSpan
lexTokenSpan (Token toks i) = spanAt toks i
{-# INLINE lexTokenSpan #-}

lexTokenAtLineStart :: Token -> Bool
lexTokenAtLineStart (Token toks i) = atLineStartAt toks i
{-# INLINE lexTokenAtLineStart #-}

-- | The token at an index as a 'LexToken'.
lexTokenAt :: Tokens -> Int -> LexToken
lexTokenAt toks i =
  LexToken
    { Lex.lexTokenKind = kindAt toks i,
      Lex.lexTokenText = textAt toks i,
      Lex.lexTokenSpan = spanAt toks i,
      Lex.lexTokenStartCol = startColAt toks i,
      Lex.lexTokenOrigin = FromSource,
      Lex.lexTokenAtLineStart = atLineStartAt toks i
    }

-- | All tokens as 'LexToken' values.
tokensToList :: Tokens -> [LexToken]
tokensToList toks = go 0
  where
    go !i
      | i >= tokensCount toks = []
      | otherwise = lexTokenAt toks i : go (i + 1)
