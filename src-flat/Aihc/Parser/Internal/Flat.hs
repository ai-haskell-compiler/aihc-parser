{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Parser.Internal.Flat
-- Description : Entry points of the flatparse parser
--
-- The flatparse parser is a second parser for the same AST. The test suite
-- runs it next to the megaparsec parser and makes sure that the two parsers
-- agree.
--
-- Each entry point has the same arguments as the entry point of
-- "Aihc.Parser" with the same name. The result is 'FlatUnsupported' if the
-- parse meets one of the few rare forms that the flatparse parser does not
-- support. Then the result says nothing about the input.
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
  case runP parser (mkExtensionSet exts) (filter (not . isComment . lexTokenKind) rawTokens) of
    Right value -> FlatParsed (ParseOk value)
    -- The parser met a form that it does not support. Thus the result
    -- says nothing about the input.
    Left (Left reason) -> FlatUnsupported reason
    Left (Right failSpan) -> FlatParsed (ParseErr [(failSpan, "flatparse parser: parse error")])

isComment :: LexTokenKind -> Bool
isComment kind =
  case kind of
    TkLineComment -> True
    TkBlockComment -> True
    _ -> False
