-- |
-- Module      : Aihc.Parser.Flat
-- Description : A faster parser with the same AST as "Aihc.Parser"
--
-- The flat parser is a second, faster parser for the full grammar. It makes
-- the same AST as "Aihc.Parser", with the same source spans. The test suite
-- runs the two parsers on the same input and makes sure that they agree.
--
-- The functions have the same names, arguments, and result types as the
-- functions of "Aihc.Parser". Thus you can change the import to change the
-- parser:
--
-- @
-- import "Aihc.Parser.Flat"
--
-- (errors, modu) = 'parseModule' 'defaultConfig' "main = pure ()"
-- @
--
-- To use the two parsers in one module, import this module qualified.
--
-- For a module without errors, the flat parser gives the same warnings as
-- "Aihc.Parser". After an error, the warnings can be different, because the
-- two parsers do not continue at the same token. The flat parser gives no token
-- trace. The text of an error message can be different from that of
-- "Aihc.Parser".
module Aihc.Parser.Flat
  ( -- * Parsing modules
    parseModule,
    parseModuleWithWarnings,
    parseModuleImports,
    readModuleHeaderExtensions,

    -- * Configuration
    ParserConfig (..),
    defaultConfig,

    -- * Parser warnings
    ParserWarning (..),

    -- * Parse results
    ParseResult (..),
    formatParseErrors,

    -- * Parsing expressions, patterns, types, and declarations
    parseExpr,
    parseSignatureType,
    parseType,
    parsePattern,
    parseDecl,
  )
where

import Aihc.Parser (ParseResult (..), ParserConfig (..), ParserWarning (..), defaultConfig, formatParseErrors)
import Aihc.Parser.Internal.Flat
import Aihc.Parser.Syntax
import Data.Text (Text)

-- | Parse a module.
--
-- After an error in an import or a declaration, the parser continues at the
-- next top-level item. The result has each error, in source order, and a
-- module with the items that the parser could read. If there are no errors,
-- the list is empty. An error in the module header gives one error and an
-- empty module.
--
-- An item in the imports that is not an import and not a declaration, such as
-- @imprt A@, does not end the imports. An import after a declaration is an
-- error. The imports directly after such an import give no more errors.
--
-- This function reads the @LANGUAGE@ and @OPTIONS@ pragmas at the top of the
-- module, and adds their extensions to those of the configuration.
parseModule :: ParserConfig -> Text -> ([(SourceSpan, Text)], Module)
parseModule = flatParseModule

-- | Parse a module and return the warnings of the parser with it.
--
-- A warning does not change the errors or the 'Module'. The warnings are in
-- source order. The list is empty after an error in the module header.
parseModuleWithWarnings :: ParserConfig -> Text -> ([(SourceSpan, Text)], [ParserWarning], Module)
parseModuleWithWarnings = flatParseModuleWithWarnings

-- | Parse the module header and the imports of a module. The parser does not
-- read the declarations, thus it is faster than 'parseModule' and does not
-- find errors in the declarations.
--
-- For a module that 'parseModule' parses without errors, the result is the
-- same as 'moduleHead' and 'moduleImports' of the module.
--
-- If there is an error in the module header or in an import, the result is a
-- 'ParseErr' with each of these errors, in source order. They are the same
-- errors as those of 'parseModule'. The parser stops at the first item that
-- is not an import. It does not find an error in this item or after it.
parseModuleImports :: ParserConfig -> Text -> ParseResult (Maybe ModuleHead, [ImportDecl])
parseModuleImports = flatParseModuleImports

-- | The extension settings of the @LANGUAGE@ and @OPTIONS@ pragmas at the top
-- of a module. The function reads only the start of the source.
readModuleHeaderExtensions :: Text -> [ExtensionSetting]
readModuleHeaderExtensions = flatReadModuleHeaderExtensions

-- | Parse an expression.
parseExpr :: ParserConfig -> Text -> ParseResult Expr
parseExpr = flatParseExpr

-- | Parse a pattern.
parsePattern :: ParserConfig -> Text -> ParseResult Pattern
parsePattern = flatParsePattern

-- | Parse a type.
parseType :: ParserConfig -> Text -> ParseResult Type
parseType = flatParseType

-- | Parse a type as it occurs after the @::@ of a type signature.
parseSignatureType :: ParserConfig -> Text -> ParseResult Type
parseSignatureType = flatParseSignatureType

-- | Parse a declaration.
parseDecl :: ParserConfig -> Text -> ParseResult Decl
parseDecl = flatParseDecl
