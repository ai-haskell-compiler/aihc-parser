{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Parser.Lex.Directives
-- Description : A fast search for the directives that change the position
--
-- The lexer finds each @LINE@ pragma and each @#line@ directive, but it also
-- makes a token for all other text. This module finds only the directives. It
-- skips the comments, the strings and the character literals, because text in
-- them is not a directive.
module Aihc.Parser.Lex.Directives
  ( directiveSteps,
  )
where

import Aihc.Parser.Lex.Pragmas (ghcPragmaKeyword)
import Aihc.Parser.Lex.Quoted (readMaybeChar, scanQuoted)
import Aihc.Parser.Lex.Trivia (tryConsumeControlPragma, tryConsumeLineDirective)
import Aihc.Parser.Lex.Types
import Aihc.Parser.Syntax.Core (Extension (..))
import Data.Char (chr)
import Data.Maybe (isJust)
import Data.Text qualified as T
import Data.Text.Array qualified as A
import Data.Text.Internal qualified as TI
import Data.Text.Unsafe qualified as TU
import Data.Word (Word8)

-- | The lexer states before and after each directive of an input, in source
-- order. The state must be the initial state of the input.
--
-- The result is 'Nothing' if the scan is not sure that it reads the text as
-- the lexer does. The caller must then run the lexer. This occurs for rare
-- text, such as a quasi-quote, a @COLUMN@ pragma or a string without an end.
-- Thus each case here must agree with the lexer, or it must give 'Nothing'.
directiveSteps :: LexerEnv -> LexerState -> Maybe [(LexerState, LexerState)]
directiveSteps env initial = go initial [] 0
  where
    input@(TI.Text arr off size) = lexerInput initial
    thQuotes = hasExt TemplateHaskellQuotes env || hasExt TemplateHaskell env
    multilineStrings = hasExt MultilineStrings env

    -- The byte at an offset. The result is 0 after the end and before the
    -- start of the input.
    byte :: Int -> Word8
    {-# INLINE byte #-}
    byte i
      | i < 0 || i >= size = 0
      | otherwise = A.unsafeIndex arr (off + i)

    -- The state is the state after the last directive. The offset is at the
    -- start of a token or of trivia.
    go :: LexerState -> [(LexerState, LexerState)] -> Int -> Maybe [(LexerState, LexerState)]
    go !st found !i
      | i >= size = Just (reverse found)
      | isWordStart c = go st found (skipWhile isWordTail (i + 1))
      | c <= 0x20 = go st found (i + 1)
      | otherwise =
          case c of
            -- A double quote.
            0x22 -> skipTo (stringEnd i)
            -- A number sign.
            0x23
              | byte (i - 1) == 0x0A || i == 0 -> directive tryConsumeLineDirective
              -- A shebang can have white space before it in the first line.
              -- A label can have a string or a quote after the @#@.
              | next == 0x21 || next == 0x22 || next == 0x27 -> Nothing
            -- A single quote.
            0x27 -> skipTo (quoteEnd i)
            -- A dash.
            0x2D
              | next == 0x2D -> skipTo (dashesEnd i)
            -- An open bracket, which can start a quasi-quote.
            0x5B
              | isWordStart next || next >= 0x80, byte (skipWhile isQuoterTail (i + 2)) == 0x7C -> Nothing
            -- An open brace, which can start a comment or a pragma.
            0x7B
              | next == 0x2D ->
                  if byte (i + 2) == 0x23
                    then pragma
                    else skipTo (commentEnd (1 :: Int) (i + 2))
            _
              | isDigitByte c ->
                  let end = skipWhile isDigitTail (i + 1)
                   in if byte end == 0x27 then Nothing else go st found end
            _ -> go st found (i + 1)
      where
        c = byte i
        next = byte (i + 1)

        skipTo end = end >>= go st found

        pragma =
          case ghcPragmaKeyword (TU.dropWord8 (i + 3) input) of
            "COLUMN" -> Nothing
            "LINE" -> directive tryConsumeControlPragma
            -- The lexer reads the body of this pragma as tokens.
            "RULES" -> skipTo (rulesStart (i + 3))
            _ -> skipTo (pragmaEnd (i + 3))

        directive consume =
          case consume before of
            Just (_, after) -> go after ((before, after) : found) (lexerByteOffset after)
            Nothing
              | c == 0x23 -> go st found (i + 1)
              | otherwise -> Nothing
          where
            before = stateAt st i

    -- The state at an offset after a state, if no directive is between them.
    -- Only the last line needs a look at each character.
    stateAt :: LexerState -> Int -> LexerState
    stateAt st i
      | newlines == 0 = advanceChars (slice from i) st
      | otherwise =
          advanceChars
            (slice lineStart i)
            st
              { lexerInput = TU.dropWord8 lineStart input,
                lexerLine = lexerLine st + newlines,
                lexerCol = 1,
                lexerByteOffset = lineStart,
                lexerAtLineStart = True
              }
      where
        from = lexerByteOffset st
        newlines = countNewlines 0 from
        lineStart = startOfLine i
        countNewlines :: Int -> Int -> Int
        countNewlines !count !j
          | j >= i = count
          | byte j == 0x0A = countNewlines (count + 1) (j + 1)
          | otherwise = countNewlines count (j + 1)
        startOfLine :: Int -> Int
        startOfLine !j
          | byte (j - 1) == 0x0A || j <= 0 = j
          | otherwise = startOfLine (j - 1)

    slice from to = TU.takeWord8 (to - from) (TU.dropWord8 from input)

    skipWhile :: (Word8 -> Bool) -> Int -> Int
    {-# INLINE skipWhile #-}
    skipWhile accept = loop
      where
        loop !i
          | i < size && accept (byte i) = loop (i + 1)
          | otherwise = i

    -- The end of a string that starts at the offset.
    stringEnd :: Int -> Maybe Int
    stringEnd start
      | multilineStrings && byte (start + 1) == 0x22 && byte (start + 2) == 0x22 = Nothing
      | otherwise = loop (start + 1)
      where
        loop !i
          | i >= size || c == 0x0A = Nothing
          | c == 0x22 = Just (i + 1)
          | c /= 0x5C = loop (i + 1)
          -- The string has an escape sequence, or a gap with a line break.
          | otherwise =
              case scanQuoted '"' (TU.dropWord8 i input) of
                Right (body, _) -> Just (i + TU.lengthWord8 body + 1)
                Left _ -> Nothing
          where
            c = byte i

    -- The end of a character literal, or of the tick of a name or of a
    -- promoted constructor.
    quoteEnd :: Int -> Maybe Int
    quoteEnd i
      | c >= 0x80 || byte (i - 1) >= 0x80 || c < 0x20 = Nothing
      | c == 0x5C =
          case scanQuoted '\'' (TU.dropWord8 (i + 1) input) of
            Right (body, _)
              | let end = i + TU.lengthWord8 body + 2,
                isJust (readMaybeChar (slice i end)) ->
                  Just end
            _ -> Nothing
      | c == 0x27 =
          if thQuotes && (isWordStart (byte (i + 2)) || byte (i + 2) == 0x28 || byte (i + 2) == 0x5B)
            then Just (i + 2)
            else Nothing
      | byte (i + 2) == 0x27 = Just (i + 3)
      | c == 0x28 || c == 0x5B || c == 0x3A || isUpperByte c || (thQuotes && isWordStart c) = Just (i + 1)
      | otherwise = Nothing
      where
        c = byte (i + 1)

    -- The end of a line comment, or of the dashes of an operator.
    dashesEnd :: Int -> Maybe Int
    dashesEnd i
      | before >= 0x80 || isSymbolByte before || after >= 0x80 = Nothing
      | isSymbolByte after = Just end
      | otherwise = Just (skipWhile (/= 0x0A) end)
      where
        before = byte (i - 1)
        end = skipWhile (== 0x2D) i
        after = byte end

    -- The end of a block comment. The count is the number of open comments.
    commentEnd :: Int -> Int -> Maybe Int
    commentEnd !depth !i
      | i >= size = Nothing
      | c == 0x2D && byte (i + 1) == 0x7D =
          if depth == 1 then Just (i + 2) else commentEnd (depth - 1) (i + 2)
      | c == 0x7B && byte (i + 1) == 0x2D = commentEnd (depth + 1) (i + 2)
      | otherwise = commentEnd depth (i + 1)
      where
        c = byte i

    -- The end of the keyword of a @RULES@ pragma.
    rulesStart :: Int -> Maybe Int
    rulesStart i
      | isSpaceByte (byte end), "#-}" `T.isInfixOf` TU.dropWord8 end input = Just end
      | otherwise = Nothing
      where
        end = skipWhile isWordStart (skipWhile isSpaceByte i)

    -- The end of a pragma that the lexer reads as one token. A pragma with an
    -- unknown keyword ends where a block comment ends. This is the same end if
    -- the pragma has no comment in it.
    pragmaEnd :: Int -> Maybe Int
    pragmaEnd !i
      | i >= size = Nothing
      | c == 0x23 && next == 0x2D && byte (i + 2) == 0x7D = Just (i + 3)
      | (c == 0x2D && next == 0x7D) || (c == 0x7B && next == 0x2D) = Nothing
      | otherwise = pragmaEnd (i + 1)
      where
        c = byte i
        next = byte (i + 1)

isSpaceByte :: Word8 -> Bool
isSpaceByte c = c == 0x20 || (c >= 0x09 && c <= 0x0D)

isDigitByte :: Word8 -> Bool
isDigitByte c = c >= 0x30 && c <= 0x39

isUpperByte :: Word8 -> Bool
isUpperByte c = c >= 0x41 && c <= 0x5A

-- | An ASCII letter or an underscore.
isWordStart :: Word8 -> Bool
isWordStart c = (c >= 0x61 && c <= 0x7A) || isUpperByte c || c == 0x5F

isDigitTail :: Word8 -> Bool
isDigitTail c = isWordStart c || isDigitByte c

isWordTail :: Word8 -> Bool
isWordTail c = isDigitTail c || c == 0x27

-- | A byte of a name with a qualifier. Each byte of a character that is not
-- ASCII is also such a byte.
isQuoterTail :: Word8 -> Bool
isQuoterTail c = isWordTail c || c == 0x2E || c >= 0x80

isSymbolByte :: Word8 -> Bool
isSymbolByte c = c < 0x80 && isSymbolicOpChar (chr (fromIntegral c))
