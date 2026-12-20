{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Parser.Internal.Flat
-- Description : Entry points of the flatparse parser
--
-- The flatparse parser is a second parser for the same AST. It is not
-- complete. The test suite runs it next to the megaparsec parser and makes
-- sure that the two parsers agree.
--
-- Each entry point has the same arguments as the entry point of
-- "Aihc.Parser" with the same name. The result is 'FlatUnsupported' if the
-- input has a form that the flatparse parser does not support yet. The
-- parser checks the tokens before it starts, thus it does not try a parse
-- that it cannot finish.
--
-- The parser uses the tokens of the current lexer. The layout algorithm of
-- the lexer does not run: the flatparse parser does the layout rule itself.
module Aihc.Parser.Internal.Flat
  ( FlatResult (..),
    flatParseExpr,
    flatParsePattern,
    flatParseType,
    flatParseSignatureType,
    flatParseDecl,
    flatParseModule,
  )
where

import Aihc.Parser.Internal.Flat.Expr (exprParser)
import Aihc.Parser.Internal.Flat.Monad (P, eofTok, runP)
import Aihc.Parser.Lex (LexToken (..), LexTokenKind (..), mkInitialLexerState, scanAllTokens)
import Aihc.Parser.Syntax
import Aihc.Parser.Types (ParseResult (..), ParserConfig (..))
import Data.Text (Text)
import Data.Text qualified as T

-- | The result of the flatparse parser.
data FlatResult a
  = -- | The parser does not support the input yet. The text tells why.
    FlatUnsupported Text
  | -- | The result of the parse.
    FlatParsed a
  deriving (Show)

-- | The flatparse version of 'Aihc.Parser.parseExpr'.
flatParseExpr :: ParserConfig -> Text -> FlatResult (ParseResult Expr)
flatParseExpr = runEntry (exprParser <* eofTok)

-- | The flatparse version of 'Aihc.Parser.parsePattern'.
flatParsePattern :: ParserConfig -> Text -> FlatResult (ParseResult Pattern)
flatParsePattern _ _ = FlatUnsupported "patterns are not ported"

-- | The flatparse version of 'Aihc.Parser.parseType'.
flatParseType :: ParserConfig -> Text -> FlatResult (ParseResult Type)
flatParseType _ _ = FlatUnsupported "types are not ported"

-- | The flatparse version of 'Aihc.Parser.parseSignatureType'.
flatParseSignatureType :: ParserConfig -> Text -> FlatResult (ParseResult Type)
flatParseSignatureType _ _ = FlatUnsupported "types are not ported"

-- | The flatparse version of 'Aihc.Parser.parseDecl'.
flatParseDecl :: ParserConfig -> Text -> FlatResult (ParseResult Decl)
flatParseDecl _ _ = FlatUnsupported "declarations are not ported"

-- | The flatparse version of 'Aihc.Parser.parseModule'.
flatParseModule :: ParserConfig -> Text -> FlatResult ([(SourceSpan, Text)], Module)
flatParseModule _ _ = FlatUnsupported "modules are not ported"

runEntry :: P a -> ParserConfig -> Text -> FlatResult (ParseResult a)
runEntry parser cfg input =
  case filter (not . isComment . lexTokenKind) rawTokens of
    tokens
      | (tok : _) <- filter (not . supportedToken . lexTokenKind) tokens ->
          FlatUnsupported ("the token " <> T.pack (show (lexTokenKind tok)) <> " is not supported")
      | otherwise ->
          FlatParsed $
            case runP parser (mkExtensionSet exts) tokens of
              Right value -> ParseOk value
              Left (Left reason) -> ParseErr [(noSourceSpan, "unsupported: " <> reason)]
              Left (Right failSpan) -> ParseErr [(failSpan, "flatparse parser: parse error")]
  where
    exts = applyImpliedExtensions (parserExtensions cfg)
    (lexerEnv, lexerState) = mkInitialLexerState (parserSourceName cfg) exts input
    rawTokens = scanAllTokens lexerEnv lexerState

isComment :: LexTokenKind -> Bool
isComment kind =
  case kind of
    TkLineComment -> True
    TkBlockComment -> True
    _ -> False

-- | The token kinds that the ported grammar supports. A token kind is here
-- only when each megaparsec branch that the token can start is ported.
supportedToken :: LexTokenKind -> Bool
supportedToken kind =
  case kind of
    TkVarId {} -> True
    TkConId {} -> True
    TkQVarId {} -> True
    TkQConId {} -> True
    TkVarSym {} -> True
    TkConSym {} -> True
    TkQVarSym {} -> True
    TkQConSym {} -> True
    TkReservedColon -> True
    TkReservedDotDot -> True
    TkInteger {} -> True
    TkFloat {} -> True
    TkChar {} -> True
    TkCharHash {} -> True
    TkString {} -> True
    TkStringHash {} -> True
    TkSpecialLParen -> True
    TkSpecialRParen -> True
    TkSpecialLBracket -> True
    TkSpecialRBracket -> True
    TkSpecialComma -> True
    TkSpecialBacktick -> True
    TkKeywordIf -> True
    TkKeywordThen -> True
    TkKeywordElse -> True
    TkEOF -> True
    _ -> False
