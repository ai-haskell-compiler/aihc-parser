-- |
-- Module      : BothParsers
-- Description : Run the megaparsec parser and the flat parser together
--
-- This module has the same API as "Aihc.Parser". Each parse function runs
-- the megaparsec parser and the flat parser on the same input, and
-- gives the result of the megaparsec parser.
--
-- The flat parser runs through its public module, "Aihc.Parser.Flat".
--
-- If the two parsers disagree, the result is an exception that shows the
-- input and the two results. The parsers agree when:
--
-- * both succeed and give the same AST, spans included, or
-- * both fail. The error messages are not compared.
--
-- Each parse function also compares the tokens of the flat lexer with
-- the tokens of the old lexer, without the comments. The token lists must
-- be equal.
--
-- Each module parse function also compares:
--
-- * the header extensions of the flat header scanner with the header
--   extensions of the old reader, and
-- * the tokens of 'lexFlatImportTokens' with the tokens of 'lexFlatTokens':
--   they must be the same up to the last token, which is 'TkEOF', and
-- * the module header and the imports of 'Flat.parseModuleImports' with the
--   module header and the imports of the megaparsec parser, if the
--   megaparsec parser gives no errors,
-- * the errors and the imports of 'Flat.parseModuleImports' with those of
--   'Flat.parseModule', if the megaparsec parser gives errors, and
-- * the warnings of 'Flat.parseModuleWithWarnings' with the warnings of the
--   megaparsec parser, if the two parsers give no errors.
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
import Aihc.Parser.Flat qualified as Flat
import Aihc.Parser.Internal.Flat (lexFlatImportTokens, lexFlatTokens, tokensToList)
import Aihc.Parser.Internal.Testing (LexToken (..), LexTokenKind (..), readModuleHeaderExtensions, scanRawTokens)
import Aihc.Parser.Syntax (Decl, Expr, Extension, Module (..), Pattern, SourceSpan, Type, applyExtensionSettings, applyImpliedExtensions)
import Data.List (isPrefixOf)
import Data.Text (Text)
import Data.Text qualified as T

parseExpr :: ParserConfig -> Text -> ParseResult Expr
parseExpr = compareEntry "parseExpr" Megaparsec.parseExpr Flat.parseExpr

parsePattern :: ParserConfig -> Text -> ParseResult Pattern
parsePattern = compareEntry "parsePattern" Megaparsec.parsePattern Flat.parsePattern

parseType :: ParserConfig -> Text -> ParseResult Type
parseType = compareEntry "parseType" Megaparsec.parseType Flat.parseType

parseSignatureType :: ParserConfig -> Text -> ParseResult Type
parseSignatureType = compareEntry "parseSignatureType" Megaparsec.parseSignatureType Flat.parseSignatureType

parseDecl :: ParserConfig -> Text -> ParseResult Decl
parseDecl = compareEntry "parseDecl" Megaparsec.parseDecl Flat.parseDecl

parseModule :: ParserConfig -> Text -> ([(SourceSpan, Text)], Module)
parseModule cfg input =
  let result@(errs, _, modu) = Megaparsec.parseModuleWithWarnings cfg input
   in checkModule "parseModule" cfg input result `seq` (errs, modu)

parseModuleWithWarnings :: ParserConfig -> Text -> ([(SourceSpan, Text)], [ParserWarning], Module)
parseModuleWithWarnings cfg input =
  checkModule "parseModuleWithWarnings" cfg input (Megaparsec.parseModuleWithWarnings cfg input)

parseModuleWithTrace :: ParserConfig -> Text -> ([(SourceSpan, Text)], Module, [TraceEntry])
parseModuleWithTrace cfg input =
  let result@(errs, modu, _) = Megaparsec.parseModuleWithTrace cfg input
      (_, warnings, _) = Megaparsec.parseModuleWithWarnings cfg input
   in checkModule "parseModuleWithTrace" cfg input (errs, warnings, modu) `seq` result

compareEntry ::
  (Eq a, Show a) =>
  String ->
  (ParserConfig -> Text -> ParseResult a) ->
  (ParserConfig -> Text -> ParseResult a) ->
  ParserConfig ->
  Text ->
  ParseResult a
compareEntry name megaparsec flat cfg input =
  let expected = megaparsec cfg input
      actual = flat cfg input
   in checkTokens name cfg (applyImpliedExtensions (parserExtensions cfg)) input $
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

checkModule :: String -> ParserConfig -> Text -> ([(SourceSpan, Text)], [ParserWarning], Module) -> ([(SourceSpan, Text)], [ParserWarning], Module)
checkModule name cfg input expected@(errs, warnings, modu) =
  checkTokens name cfg moduleExts input $
    checkHeaderExtensions name cfg input $
      checkImports name cfg input (errs, modu) $
        case Flat.parseModuleWithWarnings cfg input of
          actual@(flatErrs, flatWarnings, flatModu)
            | null errs && null flatErrs && modu == flatModu && warnings == flatWarnings -> expected
            | not (null errs) && not (null flatErrs) -> expected
            | otherwise -> disagree name cfg input (show expected) (show actual)
  where
    moduleExts =
      applyExtensionSettings
        (applyImpliedExtensions (parserExtensions cfg))
        (readModuleHeaderExtensions input)

-- | Compare the header extensions of the flat header scanner with the
-- header extensions of the old reader, then give the value.
checkHeaderExtensions :: String -> ParserConfig -> Text -> a -> a
checkHeaderExtensions name cfg input value
  | expected == actual = value
  | otherwise = disagree (name <> " (header extensions)") cfg input (show expected) (show actual)
  where
    expected = readModuleHeaderExtensions input
    actual = Flat.readModuleHeaderExtensions input

-- | Compare the module header and the imports of 'Flat.parseModuleImports'
-- with the result of the megaparsec parser, then give the value. If the
-- megaparsec parser gives errors, compare with 'Flat.parseModule'. Then
-- 'Flat.parseModuleImports' must give the first errors, or the first imports:
-- it does not parse the declarations, which can have the other errors.
checkImports :: String -> ParserConfig -> Text -> ([(SourceSpan, Text)], Module) -> a -> a
checkImports name cfg input (errs, modu) value
  | not (isTokenPrefix importTokens fullTokens) =
      disagree (name <> " (import tokens)") cfg input (show fullTokens) (show importTokens)
  | not (null errs) =
      let (flatErrs, flatModu) = Flat.parseModule cfg input
          agrees = case Flat.parseModuleImports cfg input of
            ParseErr importErrs -> not (null importErrs) && importErrs `isPrefixOf` flatErrs
            ParseOk (_, imports) -> imports `isPrefixOf` moduleImports flatModu
       in if agrees
            then value
            else disagree (name <> " (imports)") cfg input (show (flatErrs, moduleImports flatModu)) (showResult (Flat.parseModuleImports cfg input))
  | otherwise =
      case Flat.parseModuleImports cfg input of
        ParseOk actual
          | actual == expected -> value
        actual -> disagree (name <> " (imports)") cfg input (show expected) (showResult actual)
  where
    expected = (moduleHead modu, moduleImports modu)
    exts =
      applyExtensionSettings
        (applyImpliedExtensions (parserExtensions cfg))
        (readModuleHeaderExtensions input)
    importTokens = tokensToList (lexFlatImportTokens (parserSourceName cfg) exts input)
    fullTokens = tokensToList (lexFlatTokens (parserSourceName cfg) exts input)
    -- The import tokens are the full tokens up to a point, then 'TkEOF'.
    isTokenPrefix imports full =
      case reverse imports of
        lastTok : rest
          | lexTokenKind lastTok == TkEOF ->
              let before = reverse rest
               in take (length before) full == before
        _ -> False

-- | Compare the tokens of the flat lexer with the tokens of the old
-- lexer, then give the value.
checkTokens :: String -> ParserConfig -> [Extension] -> Text -> a -> a
checkTokens name cfg exts input value
  | expected == actual = value
  | otherwise =
      disagree
        (name <> " (lexer)")
        cfg
        input
        (show (firstDifference expected actual))
        (show (firstDifference actual expected))
  where
    expected = filter (not . isComment . lexTokenKind) (scanRawTokens (parserSourceName cfg) exts input)
    actual = tokensToList (lexFlatTokens (parserSourceName cfg) exts input)
    isComment kind =
      case kind of
        TkLineComment -> True
        TkBlockComment -> True
        _ -> False
    firstDifference xs ys =
      take 3 [x | (x, i) <- zip xs [0 :: Int ..], Just x /= lookupIndex i ys]
    lookupIndex i ys =
      case drop i ys of
        y : _ -> Just y
        [] -> Nothing

disagree :: String -> ParserConfig -> Text -> String -> String -> a
disagree name cfg input expected actual =
  error . unlines $
    [ "The megaparsec parser and the flat parser disagree in " <> name <> ".",
      "Extensions: " <> show (parserExtensions cfg),
      "Input:",
      T.unpack input,
      "megaparsec: " <> expected,
      "flat:       " <> actual
    ]
