-- |
-- Module      : Aihc.Parser.Internal.Flat
-- Description : Entry points of the flat parser
--
-- The flat parser is a second parser for the same AST. The test suite
-- runs it next to the megaparsec parser and makes sure that the two parsers
-- agree.
--
-- This module is for the tests and the tools of this repository. It also gives
-- the tokens of the parser. For other code, use "Aihc.Parser.Flat".
--
-- Each entry point has the same arguments as the entry point of
-- "Aihc.Parser" with the same name, and a result of the same type.
--
-- The parser uses the tokens of "Aihc.Parser.Internal.Flat.Lexer". These
-- are the tokens of the current lexer before its layout algorithm, without
-- the comments: the flat parser does the layout rule itself.
module Aihc.Parser.Internal.Flat
  ( flatParseExpr,
    flatParsePattern,
    flatParseType,
    flatParseSignatureType,
    flatParseDecl,
    flatParseModule,
    flatParseModuleWithWarnings,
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

import Aihc.Parser (ParseResult (..), ParserConfig (..), ParserWarning)
import Aihc.Parser.Internal.Flat.Decl (declParser)
import Aihc.Parser.Internal.Flat.Expr (exprParser)
import Aihc.Parser.Internal.Flat.Header (flatReadModuleHeaderExtensions)
import Aihc.Parser.Internal.Flat.Lexer (lexFlatImportTokens, lexFlatTokens)
import Aihc.Parser.Internal.Flat.Module (moduleImportsParser, moduleParser)
import Aihc.Parser.Internal.Flat.Monad (P, eofTok, runP)
import Aihc.Parser.Internal.Flat.Pattern (patternParser)
import Aihc.Parser.Internal.Flat.Tokens (Tokens (..), tokenCount, tokensToList)
import Aihc.Parser.Internal.Flat.Type (typeParser, typeSignatureParser)
import Aihc.Parser.Internal.Flat.Warnings (tokenWarnings)
import Aihc.Parser.Syntax
import Data.Text (Text)

-- | The flat version of 'Aihc.Parser.parseExpr'.
flatParseExpr :: ParserConfig -> Text -> ParseResult Expr
flatParseExpr = runEntry (exprParser <* eofTok)

-- | The flat version of 'Aihc.Parser.parsePattern'.
flatParsePattern :: ParserConfig -> Text -> ParseResult Pattern
flatParsePattern = runEntry (patternParser <* eofTok)

-- | The flat version of 'Aihc.Parser.parseType'.
flatParseType :: ParserConfig -> Text -> ParseResult Type
flatParseType = runEntry (typeParser <* eofTok)

-- | The flat version of 'Aihc.Parser.parseSignatureType'.
flatParseSignatureType :: ParserConfig -> Text -> ParseResult Type
flatParseSignatureType = runEntry (typeSignatureParser <* eofTok)

-- | The flat version of 'Aihc.Parser.parseDecl'.
flatParseDecl :: ParserConfig -> Text -> ParseResult Decl
flatParseDecl = runEntry (declParser <* eofTok)

-- | The flat version of 'Aihc.Parser.parseModule'.
--
-- After an error in an import or a declaration, the parser continues at the
-- next top-level item. The result has each error, in source order, and a
-- module with the items that the parser could read. An error in the module header
-- gives one error and an empty module.
flatParseModule :: ParserConfig -> Text -> ([(SourceSpan, Text)], Module)
flatParseModule cfg input =
  moduleResult (runTokens moduleParser exts (lexFlatTokens (parserSourceName cfg) exts input))
  where
    exts = moduleExtensions cfg input

-- | The flat version of 'Aihc.Parser.parseModuleWithWarnings'.
--
-- The parser reads each token of a module, also after an error in an import or
-- a declaration. Thus the warnings come from the token array, and the parser
-- does not collect them. After an error in the module header, the parser reads
-- no more tokens, and there are no warnings.
flatParseModuleWithWarnings :: ParserConfig -> Text -> ([(SourceSpan, Text)], [ParserWarning], Module)
flatParseModuleWithWarnings cfg input = (errs, warnings, modu)
  where
    exts = moduleExtensions cfg input
    tokens = lexFlatTokens (parserSourceName cfg) exts input
    result = runTokens moduleParser exts tokens
    (errs, modu) = moduleResult result
    warnings =
      case result of
        ParseOk _ -> tokenWarnings (mkExtensionSet exts) tokens
        ParseErr _ -> []

-- | The errors and the module. If the parser failed, the module is empty.
moduleResult :: ParseResult ([(SourceSpan, Text)], Module) -> ([(SourceSpan, Text)], Module)
moduleResult result =
  case result of
    ParseOk value -> value
    ParseErr errs -> (errs, emptyModule)
  where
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
-- After an error in an import, the parser continues at the next import, as
-- 'flatParseModule' does. The result is then a 'ParseErr' with each error.
--
-- The lexer stops after the imports (see 'lexFlatImportTokens'), thus this
-- function does not lex the declarations.
flatParseModuleImports :: ParserConfig -> Text -> ParseResult (Maybe ModuleHead, [ImportDecl])
flatParseModuleImports cfg input =
  case runTokens moduleImportsParser exts (lexFlatImportTokens (parserSourceName cfg) exts input) of
    ParseOk ([], result) -> ParseOk result
    ParseOk (errs, _) -> ParseErr errs
    ParseErr errs -> ParseErr errs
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

runEntry :: P a -> ParserConfig -> Text -> ParseResult a
runEntry parser cfg input =
  runTokens parser exts (lexFlatTokens (parserSourceName cfg) exts input)
  where
    exts = applyImpliedExtensions (parserExtensions cfg)

-- | Run a parser on the tokens of the lexer.
runTokens :: P a -> [Extension] -> Tokens -> ParseResult a
runTokens parser exts tokens =
  case runP parser (mkExtensionSet exts) tokens of
    Right value -> ParseOk value
    Left failure -> ParseErr [failure]
