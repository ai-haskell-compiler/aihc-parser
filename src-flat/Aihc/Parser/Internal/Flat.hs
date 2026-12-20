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
-- that it cannot finish. A parse can still meet a form that is not ported:
-- then the parser stops, and the result is also 'FlatUnsupported'.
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

import Aihc.Parser (ParseResult (..), ParserConfig (..))
import Aihc.Parser.Internal.Flat.Decl (declParser)
import Aihc.Parser.Internal.Flat.Expr (exprParser)
import Aihc.Parser.Internal.Flat.Module (moduleParser)
import Aihc.Parser.Internal.Flat.Monad (P, eofTok, runP)
import Aihc.Parser.Internal.Flat.Pattern (patternParser)
import Aihc.Parser.Internal.Flat.Type (typeParser, typeSignatureParser)
import Aihc.Parser.Internal.Testing (LexToken (..), LexTokenKind (..), readModuleHeaderExtensions, scanRawTokens)
import Aihc.Parser.Syntax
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
flatParsePattern = runEntry (patternParser <* eofTok)

-- | The flatparse version of 'Aihc.Parser.parseType'.
flatParseType :: ParserConfig -> Text -> FlatResult (ParseResult Type)
flatParseType = runEntry (typeParser <* eofTok)

-- | The flatparse version of 'Aihc.Parser.parseSignatureType'.
flatParseSignatureType :: ParserConfig -> Text -> FlatResult (ParseResult Type)
flatParseSignatureType = runEntry (typeSignatureParser <* eofTok)

-- | The flatparse version of 'Aihc.Parser.parseDecl'.
flatParseDecl :: ParserConfig -> Text -> FlatResult (ParseResult Decl)
flatParseDecl = runEntry (declParser <* eofTok)

-- | The flatparse version of 'Aihc.Parser.parseModule'.
flatParseModule :: ParserConfig -> Text -> FlatResult ([(SourceSpan, Text)], Module)
flatParseModule cfg input =
  case runTokens moduleParser exts tokens of
    FlatUnsupported reason -> FlatUnsupported reason
    FlatParsed (ParseOk modu) -> FlatParsed ([], modu)
    FlatParsed (ParseErr errs) -> FlatParsed (errs, emptyModule)
  where
    -- The module parser of "Aihc.Parser" reads the LANGUAGE and OPTIONS
    -- pragmas of the module header before it lexes the module.
    exts =
      applyExtensionSettings
        (applyImpliedExtensions (parserExtensions cfg))
        (readModuleHeaderExtensions input)
    tokens = scanRawTokens (parserSourceName cfg) exts input
    emptyModule =
      Module
        { moduleSourceSpan = noSourceSpan,
          moduleHead = Nothing,
          moduleLanguagePragmas = [],
          moduleImports = [],
          moduleDecls = []
        }

runEntry :: P a -> ParserConfig -> Text -> FlatResult (ParseResult a)
runEntry parser cfg input =
  runTokens parser exts (scanRawTokens (parserSourceName cfg) exts input)
  where
    exts = applyImpliedExtensions (parserExtensions cfg)

-- | Run a parser on the tokens of the lexer, with comments.
runTokens :: P a -> [Extension] -> [LexToken] -> FlatResult (ParseResult a)
runTokens parser exts rawTokens =
  case filter (not . isComment . lexTokenKind) rawTokens of
    tokens
      | (tok : _) <- unsupportedTokens tokens ->
          FlatUnsupported ("the token " <> T.pack (show (lexTokenKind tok)) <> " is not supported")
      | otherwise ->
          case runP parser (mkExtensionSet exts) tokens of
            Right value -> FlatParsed (ParseOk value)
            -- The parser met a form that it does not support. Thus the
            -- result says nothing about the input.
            Left (Left reason) -> FlatUnsupported reason
            Left (Right failSpan) -> FlatParsed (ParseErr [(failSpan, "flatparse parser: parse error")])

isComment :: LexTokenKind -> Bool
isComment kind =
  case kind of
    TkLineComment -> True
    TkBlockComment -> True
    _ -> False

-- | The tokens that the ported grammar does not support.
unsupportedTokens :: [LexToken] -> [LexToken]
unsupportedTokens = go Nothing []
  where
    -- The arguments are the kind of the previous token and the stack of
    -- open brackets.
    go prev brackets tokens =
      case tokens of
        [] -> []
        tok : rest ->
          let kind = lexTokenKind tok
              brackets' =
                case kind of
                  TkSpecialLParen -> kind : brackets
                  TkSpecialUnboxedLParen -> kind : brackets
                  TkSpecialLBracket -> kind : brackets
                  TkSpecialLBrace -> kind : brackets
                  TkSpecialRParen -> drop 1 brackets
                  TkSpecialUnboxedRParen -> drop 1 brackets
                  TkSpecialRBracket -> drop 1 brackets
                  TkSpecialRBrace -> drop 1 brackets
                  _ -> brackets
              next = go (Just kind) brackets' rest
           in if supportedToken prev brackets tok then next else tok : next

-- | The token kinds that the ported grammar supports. A token kind is here
-- only when each megaparsec branch that the token can start is ported, or
-- the flatparse branch stops with 'unsupported'. The arguments are the kind
-- of the token before and the stack of open brackets.
supportedToken :: Maybe LexTokenKind -> [LexTokenKind] -> LexToken -> Bool
supportedToken prev brackets tok =
  case lexTokenKind tok of
    TkKeywordDo -> True
    TkKeywordCase -> True
    TkKeywordOf -> True
    TkKeywordLet -> True
    TkKeywordIn -> True
    TkKeywordWhere -> True
    TkReservedEquals -> True
    TkReservedRightArrow -> True
    -- Multi-way if and list comprehensions are not ported.
    TkReservedPipe -> prev /= Just TkKeywordIf && take 1 brackets /= [TkSpecialLBracket]
    TkSpecialSemicolon -> True
    -- Multi-way if in explicit braces is not ported.
    TkSpecialLBrace -> prev /= Just TkKeywordIf
    TkReservedBackslash -> True
    TkRecordDot -> True
    TkSpecialRBrace -> True
    TkKeywordUnderscore -> True
    TkReservedAt -> True
    TkPrefixBang -> True
    TkPrefixTilde -> True
    TkReservedLeftArrow -> True
    TkReservedDoubleColon -> True
    TkReservedDoubleArrow -> True
    TkKeywordForall -> True
    TkKeywordData -> True
    TkKeywordNewtype -> True
    TkKeywordClass -> True
    TkKeywordInstance -> True
    TkKeywordDeriving -> True
    TkKeywordDefault -> True
    TkKeywordForeign -> True
    TkKeywordImport -> True
    TkKeywordModule -> True
    TkKeywordInfix -> True
    TkKeywordInfixl -> True
    TkKeywordInfixr -> True
    TkKeywordType -> True
    TkKeywordPattern -> True
    TkPragma {} -> True
    TkPragmaOpen "RULES" -> True
    TkPragmaClose -> True
    TkPrefixPercent -> True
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
    -- Expressions and patterns stop with 'unsupported' at these tokens.
    TkSpecialUnboxedLParen -> True
    TkSpecialUnboxedRParen -> True
    TkTHQuoteTick -> True
    TkQuasiQuote {} -> True
    TkImplicitParam {} -> True
    TkSpecialLBracket -> True
    TkSpecialRBracket -> True
    TkSpecialComma -> True
    TkSpecialBacktick -> True
    TkKeywordIf -> True
    TkKeywordThen -> True
    TkKeywordElse -> True
    TkEOF -> True
    _ -> False
