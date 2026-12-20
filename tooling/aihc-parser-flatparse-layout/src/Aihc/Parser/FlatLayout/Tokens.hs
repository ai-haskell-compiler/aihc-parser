{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Parser.FlatLayout.Tokens
-- Description : Encode lexer tokens as bytes for flatparse
-- License     : Unlicense
--
-- flatparse reads only a strict 'ByteString'. Thus this module writes each
-- token as one byte, its 'Tag'. The byte offset of a token is its index in a
-- 'TokTable'. The table keeps the data that a byte cannot hold: the token
-- text, the column, and the line-start flag.
module Aihc.Parser.FlatLayout.Tokens
  ( Tag (..),
    TokTable,
    tokTableCount,
    encodeTokens,
    tokenAt,
    tokenText,
    tokenLine,
    tokenCol,
    tokenAtLineStart,
  )
where

import Aihc.Parser.Syntax (sourceSpanStartCol, sourceSpanStartLine)
import Aihc.Parser.Token (LexToken (..), LexTokenKind (..), TokenOrigin (..))
import Data.Array (Array, listArray, (!))
import Data.Array.Unboxed (UArray)
import Data.Array.Unboxed qualified as U
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)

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

-- | The data of each token, by token index.
data TokTable = TokTable
  { tokTableCount :: !Int,
    tokTableTokens :: !(Array Int LexToken),
    tokTableLines :: !(UArray Int Int),
    tokTableCols :: !(UArray Int Int),
    tokTableLineStart :: !(UArray Int Bool)
  }

-- | Encode the tokens of the lexer. The function removes the virtual layout
-- tokens of the lexer, the comments, and the pragmas, because the parser
-- makes all layout decisions itself. The last token is always 'TkEOF'.
encodeTokens :: [LexToken] -> (ByteString, TokTable)
encodeTokens lexed = (bytes, table)
  where
    kept = filter keep lexed
    toks = case reverse kept of
      lastTok : _ | lexTokenKind lastTok == TkEOF -> kept
      _ -> kept <> [eofAfter kept]
    count = length toks
    bytes = BS.pack (map (fromIntegral . fromEnum . tagOf . lexTokenKind) toks)
    bounds = (0, count - 1)
    table =
      TokTable
        { tokTableCount = count,
          tokTableTokens = listArray bounds toks,
          tokTableLines = U.listArray bounds (map (sourceSpanStartLine . lexTokenSpan) toks),
          tokTableCols = U.listArray bounds (map (sourceSpanStartCol . lexTokenSpan) toks),
          tokTableLineStart = U.listArray bounds (map lexTokenAtLineStart toks)
        }

keep :: LexToken -> Bool
keep tok =
  lexTokenOrigin tok == FromSource
    && case lexTokenKind tok of
      TkLineComment -> False
      TkBlockComment -> False
      TkPragma _ -> False
      _ -> True

-- | An end-of-input token for a token list that has none. The lexer always
-- adds one, thus this is only a fallback.
eofAfter :: [LexToken] -> LexToken
eofAfter toks =
  case reverse toks of
    lastTok : _ -> lastTok {lexTokenKind = TkEOF, lexTokenText = "", lexTokenAtLineStart = True}
    [] -> error "encodeTokens: no tokens and no end-of-input token"

tagOf :: LexTokenKind -> Tag
tagOf kind =
  case kind of
    TkVarId _ -> TagVarId
    TkQVarId _ _ -> TagVarId
    TkConId _ -> TagConId
    TkQConId _ _ -> TagConId
    TkVarSym _ -> TagVarSym
    TkQVarSym _ _ -> TagVarSym
    TkMinusOperator -> TagVarSym
    TkPrefixMinus -> TagVarSym
    TkConSym _ -> TagConSym
    TkQConSym _ _ -> TagConSym
    TkReservedColon -> TagConSym
    TkInteger _ _ -> TagLiteral
    TkFloat _ _ -> TagLiteral
    TkChar _ -> TagLiteral
    TkString _ -> TagLiteral
    TkSpecialLParen -> TagLParen
    TkSpecialRParen -> TagRParen
    TkSpecialLBracket -> TagLBracket
    TkSpecialRBracket -> TagRBracket
    TkSpecialComma -> TagComma
    TkSpecialSemicolon -> TagSemicolon
    TkSpecialLBrace -> TagLBrace
    TkSpecialRBrace -> TagRBrace
    TkSpecialBacktick -> TagBacktick
    TkKeywordUnderscore -> TagUnderscore
    TkReservedEquals -> TagEquals
    TkReservedPipe -> TagPipe
    TkReservedLeftArrow -> TagLeftArrow
    TkReservedRightArrow -> TagRightArrow
    TkReservedBackslash -> TagBackslash
    TkKeywordLet -> TagLet
    TkKeywordIn -> TagIn
    TkKeywordWhere -> TagWhere
    TkKeywordCase -> TagCase
    TkKeywordOf -> TagOf
    TkKeywordDo -> TagDo
    TkKeywordIf -> TagIf
    TkKeywordThen -> TagThen
    TkKeywordElse -> TagElse
    TkKeywordModule -> TagModule
    TkEOF -> TagEOF
    _ -> TagUnsupported

tokenAt :: TokTable -> Int -> LexToken
tokenAt table i = tokTableTokens table ! i

tokenText :: TokTable -> Int -> Text
tokenText table i = lexTokenText (tokenAt table i)

tokenLine :: TokTable -> Int -> Int
tokenLine table i = tokTableLines table U.! i

tokenCol :: TokTable -> Int -> Int
tokenCol table i = tokTableCols table U.! i

tokenAtLineStart :: TokTable -> Int -> Bool
tokenAtLineStart table i = tokTableLineStart table U.! i
