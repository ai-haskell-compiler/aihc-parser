-- |
-- Module      : Aihc.Parser.Internal.Flat
-- Description : Entry points of the flat parser
--
-- The flat parser is a second parser for the same AST. The test suite
-- runs it next to the megaparsec parser and makes sure that the two parsers
-- agree.
--
-- Each entry point has the same arguments as the entry point of
-- "Aihc.Parser" with the same name. The result is 'FlatUnsupported' if the
-- parse meets one of the few rare forms that the flat parser does not
-- support. Then the result says nothing about the input.
--
-- The parser uses the tokens of "Aihc.Parser.Internal.Flat.Lexer". These
-- are the tokens of the current lexer before its layout algorithm, without
-- the comments: the flat parser does the layout rule itself.
module Aihc.Parser.Internal.Flat
  ( FlatResult (..),
    flatParseExpr,
    flatParsePattern,
    flatParseType,
    flatParseSignatureType,
    flatParseDecl,
    flatParseModule,
    flatParseModuleImports,
    flatReadModuleHeaderExtensions,
    flatModuleTokens,
    lexFlatTokens,
    lexFlatImportTokens,
    Tokens (..),
    tokenCount,
    tokensToList,
  )
where

import Aihc.Parser (ParseResult (..), ParserConfig (..))
import Aihc.Parser.Internal.Flat.Decl (declParser)
import Aihc.Parser.Internal.Flat.Expr (exprParser)
import Aihc.Parser.Internal.Flat.Header (flatReadModuleHeaderExtensions)
import Aihc.Parser.Internal.Flat.Lexer (lexFlatImportTokens, lexFlatTokens)
import Aihc.Parser.Internal.Flat.Module (moduleImportsParser, moduleParser)
import Aihc.Parser.Internal.Flat.Monad (P, eofTok, runP, unexpectedToken)
import Aihc.Parser.Internal.Flat.Pattern (patternParser)
import Aihc.Parser.Internal.Flat.Tokens (Tokens (..), tokenCount, tokensToList)
import Aihc.Parser.Internal.Flat.Type (typeParser, typeSignatureParser)
import Aihc.Parser.Syntax
import Data.Text (Text)

-- | The result of the flat parser.
data FlatResult a
  = -- | The parser does not support the input yet. The text tells why.
    FlatUnsupported Text
  | -- | The result of the parse.
    FlatParsed a
  deriving (Show)

-- | The flat version of 'Aihc.Parser.parseExpr'.
flatParseExpr :: ParserConfig -> Text -> FlatResult (ParseResult Expr)
flatParseExpr = runEntry (exprParser <* eofTok)

-- | The flat version of 'Aihc.Parser.parsePattern'.
flatParsePattern :: ParserConfig -> Text -> FlatResult (ParseResult Pattern)
flatParsePattern = runEntry (patternParser <* eofTok)

-- | The flat version of 'Aihc.Parser.parseType'.
flatParseType :: ParserConfig -> Text -> FlatResult (ParseResult Type)
flatParseType = runEntry (typeParser <* eofTok)

-- | The flat version of 'Aihc.Parser.parseSignatureType'.
flatParseSignatureType :: ParserConfig -> Text -> FlatResult (ParseResult Type)
flatParseSignatureType = runEntry (typeSignatureParser <* eofTok)

-- | The flat version of 'Aihc.Parser.parseDecl'.
flatParseDecl :: ParserConfig -> Text -> FlatResult (ParseResult Decl)
flatParseDecl = runEntry (declParser <* eofTok)

-- | The flat version of 'Aihc.Parser.parseModule'.
--
-- After an error in an import or a declaration, the parser continues at the
-- next top-level item. The result has each error, in source order, and a
-- module with the items that the parser could read. An error in the module header
-- gives one error and an empty module.
flatParseModule :: ParserConfig -> Text -> FlatResult ([(SourceSpan, Text)], Module)
flatParseModule cfg input =
  case runTokens moduleParser exts (lexFlatTokens (parserSourceName cfg) exts input) of
    FlatUnsupported reason -> FlatUnsupported reason
    FlatParsed (ParseOk result) -> FlatParsed result
    FlatParsed (ParseErr errs) -> FlatParsed (errs, emptyModule)
  where
    exts = moduleExtensions cfg input
    emptyModule =
      Module
        { moduleSourceSpan = noSourceSpan,
          moduleHead = Nothing,
          moduleLanguagePragmas = [],
          moduleImports = [],
          moduleDecls = []
        }

-- | Parse the module header and the imports of a module. The parser stops
-- at the first item of the module body that is not an import, thus it does
-- not find errors in the declarations.
--
-- For a module that 'Aihc.Parser.parseModule' parses without errors, the
-- result is the same as 'moduleHead' and 'moduleImports' of the module.
--
-- The lexer stops after the imports (see 'lexFlatImportTokens'), thus this
-- function does not lex the declarations.
flatParseModuleImports :: ParserConfig -> Text -> FlatResult (ParseResult (Maybe ModuleHead, [ImportDecl]))
flatParseModuleImports cfg input =
  runTokens moduleImportsParser exts (lexFlatImportTokens (parserSourceName cfg) exts input)
  where
    exts = moduleExtensions cfg input

-- | The tokens that 'flatParseModule' parses: the tokens of the module
-- without comments. The last token is 'TkEOF'.
flatModuleTokens :: ParserConfig -> Text -> Tokens
flatModuleTokens cfg input =
  lexFlatTokens (parserSourceName cfg) (moduleExtensions cfg input) input

-- | The module parser of "Aihc.Parser" reads the LANGUAGE and OPTIONS
-- pragmas of the module header before it lexes the module.
moduleExtensions :: ParserConfig -> Text -> [Extension]
moduleExtensions cfg input =
  applyExtensionSettings
    (applyImpliedExtensions (parserExtensions cfg))
    (flatReadModuleHeaderExtensions input)

runEntry :: P a -> ParserConfig -> Text -> FlatResult (ParseResult a)
runEntry parser cfg input =
  runTokens parser exts (lexFlatTokens (parserSourceName cfg) exts input)
  where
    exts = applyImpliedExtensions (parserExtensions cfg)

-- | Run a parser on the tokens of the lexer.
runTokens :: P a -> [Extension] -> Tokens -> FlatResult (ParseResult a)
runTokens parser exts tokens =
  case runP parser (mkExtensionSet exts) tokens of
    Right value -> FlatParsed (ParseOk value)
    -- The parser met a form that it does not support. Thus the result
    -- says nothing about the input.
    Left (Left reason) -> FlatUnsupported reason
    Left (Right i) -> FlatParsed (ParseErr [unexpectedToken tokens i])
