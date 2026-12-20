-- |
-- Module      : BothParsers
-- Description : Run the megaparsec parser and the flatparse parser together
--
-- This module has the same API as "Aihc.Parser". Each parse function runs
-- the megaparsec parser and the flatparse parser on the same input, and
-- gives the result of the megaparsec parser.
--
-- If the two parsers disagree, the result is an exception that shows the
-- input and the two results. The parsers agree when:
--
-- * both succeed and give the same AST, spans included, or
-- * both fail. The error messages are not compared.
--
-- If the flatparse parser does not support the input yet, only the
-- megaparsec parser runs.
module BothParsers
  ( module Aihc.Parser,
    parseExpr,
    parsePattern,
    parseType,
    parseSignatureType,
    parseDecl,
    parseModule,
    parseModuleWithWarnings,
    parseModuleWithTrace,
  )
where

import Aihc.Parser hiding
  ( parseDecl,
    parseExpr,
    parseModule,
    parseModuleWithTrace,
    parseModuleWithWarnings,
    parsePattern,
    parseSignatureType,
    parseType,
  )
import Aihc.Parser qualified as Megaparsec
import Aihc.Parser.Internal.Flat
  ( FlatResult (..),
    flatParseDecl,
    flatParseExpr,
    flatParseModule,
    flatParsePattern,
    flatParseSignatureType,
    flatParseType,
  )
import Aihc.Parser.Syntax (Decl, Expr, Module, Pattern, SourceSpan, Type)
import Data.Text (Text)
import Data.Text qualified as T

parseExpr :: ParserConfig -> Text -> ParseResult Expr
parseExpr = compareEntry "parseExpr" Megaparsec.parseExpr flatParseExpr

parsePattern :: ParserConfig -> Text -> ParseResult Pattern
parsePattern = compareEntry "parsePattern" Megaparsec.parsePattern flatParsePattern

parseType :: ParserConfig -> Text -> ParseResult Type
parseType = compareEntry "parseType" Megaparsec.parseType flatParseType

parseSignatureType :: ParserConfig -> Text -> ParseResult Type
parseSignatureType = compareEntry "parseSignatureType" Megaparsec.parseSignatureType flatParseSignatureType

parseDecl :: ParserConfig -> Text -> ParseResult Decl
parseDecl = compareEntry "parseDecl" Megaparsec.parseDecl flatParseDecl

parseModule :: ParserConfig -> Text -> ([(SourceSpan, Text)], Module)
parseModule cfg input =
  checkModule "parseModule" cfg input (Megaparsec.parseModule cfg input)

parseModuleWithWarnings :: ParserConfig -> Text -> ([(SourceSpan, Text)], [ParserWarning], Module)
parseModuleWithWarnings cfg input =
  let result@(errs, _, modu) = Megaparsec.parseModuleWithWarnings cfg input
   in checkModule "parseModuleWithWarnings" cfg input (errs, modu) `seq` result

parseModuleWithTrace :: ParserConfig -> Text -> ([(SourceSpan, Text)], Module, [TraceEntry])
parseModuleWithTrace cfg input =
  let result@(errs, modu, _) = Megaparsec.parseModuleWithTrace cfg input
   in checkModule "parseModuleWithTrace" cfg input (errs, modu) `seq` result

compareEntry ::
  (Eq a, Show a) =>
  String ->
  (ParserConfig -> Text -> ParseResult a) ->
  (ParserConfig -> Text -> FlatResult (ParseResult a)) ->
  ParserConfig ->
  Text ->
  ParseResult a
compareEntry name megaparsec flat cfg input =
  let expected = megaparsec cfg input
   in case flat cfg input of
        FlatUnsupported _ -> expected
        FlatParsed actual ->
          case (expected, actual) of
            (ParseOk a, ParseOk b)
              | a == b -> expected
            (ParseErr _, ParseErr _) -> expected
            _ -> disagree name cfg input (showResult expected) (showResult actual)

showResult :: (Show a) => ParseResult a -> String
showResult result =
  case result of
    ParseOk value -> "ParseOk " <> show value
    ParseErr errs -> "ParseErr " <> show errs

checkModule :: String -> ParserConfig -> Text -> ([(SourceSpan, Text)], Module) -> ([(SourceSpan, Text)], Module)
checkModule name cfg input expected@(errs, modu) =
  case flatParseModule cfg input of
    FlatUnsupported _ -> expected
    FlatParsed actual@(flatErrs, flatModu)
      | null errs && null flatErrs && modu == flatModu -> expected
      | not (null errs) && not (null flatErrs) -> expected
      | otherwise -> disagree name cfg input (show expected) (show actual)

disagree :: String -> ParserConfig -> Text -> String -> String -> a
disagree name cfg input expected actual =
  error . unlines $
    [ "The megaparsec parser and the flatparse parser disagree in " <> name <> ".",
      "Extensions: " <> show (parserExtensions cfg),
      "Input:",
      T.unpack input,
      "megaparsec: " <> expected,
      "flatparse:  " <> actual
    ]
