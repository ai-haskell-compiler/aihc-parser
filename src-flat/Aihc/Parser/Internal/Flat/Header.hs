{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Parser.Internal.Flat.Header
-- Description : Read the LANGUAGE and OPTIONS pragmas of a module header
--
-- A fast version of 'Aihc.Parser.Token.readModuleHeaderExtensions'. It
-- reads the UTF-8 bytes of the input and does not make tokens.
--
-- A tool reads the header before CPP, thus the input can be any text. The
-- scanner steps over white space, comments, and the pragmas that the
-- current reader steps over. It stops at the first other text, and it
-- never fails.
--
-- The result is always the same as the result of the current reader. For
-- some rare forms, the scanner does not know the result. Then it gives the
-- input to the current reader. These forms are:
--
-- * white space that is not ASCII,
-- * a @#@ that can start a line directive or a @#!@ line,
-- * a @LINE@ or @COLUMN@ pragma,
-- * a @{-#@ without a @#-}@ after it, and
-- * a @--@ with a character after it that is not ASCII.
module Aihc.Parser.Internal.Flat.Header
  ( flatReadModuleHeaderExtensions,
  )
where

import Aihc.Parser.Internal.Testing (commentPragmaType, isCommentPragma, parseControlPragma, parsePragmaType, readModuleHeaderExtensions)
import Aihc.Parser.Syntax (ExtensionSetting, PragmaType (..))
import Data.Char (chr, isSpace)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Array qualified as A
import Data.Text.Internal (Text (..))
import Data.Word (Word8)

-- | The extension settings of the LANGUAGE and OPTIONS pragmas at the top of
-- a module. This is the same as
-- 'Aihc.Parser.Token.readModuleHeaderExtensions'.
flatReadModuleHeaderExtensions :: Text -> [ExtensionSetting]
flatReadModuleHeaderExtensions input@(Text arr off len) =
  case go off [] of
    Just settings -> concat (reverse settings)
    Nothing -> readModuleHeaderExtensions input
  where
    end = off + len

    byteAt :: Int -> Word8
    byteAt i
      | i < end = A.unsafeIndex arr i
      | otherwise = 0
    {-# INLINE byteAt #-}

    slice :: Int -> Int -> Text
    slice s e = Text arr s (e - s)

    -- The settings of each pragma, in reverse order. 'Nothing' means: use
    -- the current reader.
    go :: Int -> [[ExtensionSetting]] -> Maybe [[ExtensionSetting]]
    go !p acc
      | p >= end = Just acc
      | otherwise =
          let b = byteAt p
           in if
                | isAsciiSpace b -> go (p + 1) acc
                | b >= 0x80 ->
                    -- A character that is not ASCII can be white space.
                    Nothing
                | b == 45 && byteAt (p + 1) == 45 -> lineComment (p + 2) acc
                | b == 123 && byteAt (p + 1) == 45 ->
                    if byteAt (p + 2) == 35
                      then pragma p acc
                      else blockComment p acc
                | b == 35 -> hash (p + 1) acc
                | otherwise -> Just acc

    -- A @--@ and more dashes start a line comment if the character after
    -- them is not a symbol character.
    lineComment !p acc
      | byteAt p == 45 = lineComment (p + 1) acc
      | p >= end = Just acc
      | byteAt p >= 0x80 = Nothing
      | isSymbolByte (byteAt p) = Just acc
      | otherwise = go (skipToNewline p) acc

    skipToNewline !p
      | p >= end = p
      | byteAt p == 10 = p
      | otherwise = skipToNewline (p + 1)

    -- A nested block comment. If it has no end, the current reader gives an
    -- error token and stops.
    blockComment start acc = maybe (Just acc) (`go` acc) (blockCommentEnd start)

    -- The index after the block comment at an index.
    blockCommentEnd :: Int -> Maybe Int
    blockCommentEnd start = nested (1 :: Int) (start + 2)
      where
        nested !depth !p
          | p + 1 >= end = Nothing
          | byteAt p == 123 && byteAt (p + 1) == 45 = nested (depth + 1) (p + 2)
          | byteAt p == 45 && byteAt (p + 1) == 125 =
              if depth == 1
                then Just (p + 2)
                else nested (depth - 1) (p + 2)
          | otherwise = nested depth (p + 1)

    -- A @#@ can start a line directive or a @#!@ line, which the current
    -- reader steps over. Any other @#@ starts a token.
    hash !p acc =
      let q = skipSpaceBytes p
          c = byteAt q
       in if c == 33 || (c >= 48 && c <= 57) || c == 108 || c >= 0x80
            then Nothing
            else Just acc

    skipSpaceBytes !p
      | p < end && isAsciiSpace (byteAt p) = skipSpaceBytes (p + 1)
      | otherwise = p

    -- A pragma that GHC does not know ends where a block comment ends.
    pragma start acc
      | isCommentPragma (slice (start + 3) end) =
          case blockCommentEnd start of
            Nothing -> Nothing
            Just next -> settingsOf (commentPragmaType (slice start next)) next acc
      | otherwise = knownPragma start acc

    settingsOf pragmaType next acc =
      case pragmaType of
        PragmaLanguage settings -> go next (settings : acc)
        PragmaWarning _ -> go next acc
        PragmaDeprecated _ -> go next acc
        PragmaUnknown _ -> go next acc
        _ -> Just acc

    knownPragma start acc =
      let rest = slice start end
       in case T.breakOn "#-}" (T.drop 3 rest) of
            (_, marker) | T.null marker -> Nothing
            (body, _)
              | isJust (parseControlPragma rest) -> Nothing
              | isOpenPragma body -> Just acc
              | otherwise -> settingsOf (parsePragmaType body) (start + 3 + byteLength body + 3) acc

    byteLength (Text _ _ n) = n

-- | A pragma that the lexer opens as a 'TkPragmaOpen' token, see
-- 'Aihc.Parser.Lex.Pragmas.openPragmaKeyword'.
isOpenPragma :: Text -> Bool
isOpenPragma body =
  T.toUpper (T.takeWhile (not . isSpace) (T.dropWhile isSpace body)) == "RULES"

isAsciiSpace :: Word8 -> Bool
isAsciiSpace b = b == 32 || (b >= 9 && b <= 13)
{-# INLINE isAsciiSpace #-}

-- | An ASCII symbol character, see 'Aihc.Parser.Lex.Types.isSymbolicOpChar'.
isSymbolByte :: Word8 -> Bool
isSymbolByte b = chr (fromIntegral b) `elem` (":!#$%&*+./<=>?@\\^|-~" :: String)
