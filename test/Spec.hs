{-# LANGUAGE MultilineStrings #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Aihc.Parser.Instances.Data ()
import Aihc.Parser.Instances.NFData ()
import Aihc.Parser.Internal.Common (TokParser, lazy)
import Aihc.Parser.Internal.Flat (flatParseModule, flatParseModuleImports, flatReadModuleHeaderExtensions)
import Aihc.Parser.Internal.Testing (readModuleHeaderExtensions)
import Aihc.Parser.Lex (LexToken (..), LexTokenKind (..), LexerState (..), lexModuleTokensWithExtensions, lexTokens, lexTokensWithExtensions, mkInitialLexerState, scanStates)
import Aihc.Parser.Lex.Directives (directiveSteps)
import Aihc.Parser.Lex.Types (advanceChars)
import Aihc.Parser.Parens (addDeclParens, addExprParens, addTypeParens)
import Aihc.Parser.Pretty ()
import Aihc.Parser.Shorthand (Shorthand (shorthand))
import Aihc.Parser.SourceMap (SourceLocation (..), locateSpan, mkSourceMap)
import Aihc.Parser.Syntax
import Aihc.Parser.Types (mkTokStreamFromTokens)
import BothParsers
import Control.DeepSeq (rnf)
import Control.Exception (ErrorCall, evaluate, try)
import Data.Char (ord)
import Data.Data (Data, dataTypeConstrs, dataTypeOf, gmapQl, isAlgType, showConstr, toConstr)
import Data.Maybe (isNothing, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GhcOracle (parseWithGhcWithExtensions, toGhcExtension)
import Numeric (showHex, showOct)
import ParserValidation (formatDiff, stripParens, stripSourceSpans, validateParser)
import Prettyprinter (Pretty (..), defaultLayoutOptions, layoutPretty)
import Prettyprinter.Render.Text (renderStrict)
import Test.ErrorMessages.Suite (errorMessageTests)
import Test.ExtensionMapping.Suite (extensionMappingTests)
import Test.Lexer.Suite (lexerTests)
import Test.Oracle.Suite (oracleTests)
import Test.Parser.Suite (parserGoldenTests)
import Test.Performance.Suite (parserPerformanceTests)
import Test.Properties.Arb.Decl (genDeclClass, genDeclDataFamilyInst, shrinkDecl)
import Test.Properties.Arb.Expr (shrinkExpr)
import Test.Properties.Arb.Identifiers
  ( genConSym,
    genVarSym,
    isValidConIdent,
    isValidGeneratedConSym,
    isValidGeneratedIdent,
    isValidGeneratedVarSym,
    shrinkIdent,
  )
import Test.Properties.Arb.Module (genTypeName)
import Test.Properties.Arb.Pattern (shrinkPattern)
import Test.Properties.Arb.Utils (requiredExtensions)
import Test.Properties.DeclRoundTrip (prop_declPrettyRoundTrip)
import Test.Properties.ExprRoundTrip (prop_exprPrettyRoundTrip)
import Test.Properties.MinimalParentheses (prop_minimalParenthesesExpr, prop_minimalParenthesesPattern, prop_minimalParenthesesSignatureType, prop_minimalParenthesesType)
import Test.Properties.ModuleRoundTrip (prop_modulePrettyRoundTrip, prop_moduleValidator)
import Test.Properties.NoExceptions
  ( prop_declParserArbitraryTokensNoExceptions,
    prop_exprParserArbitraryTokensNoExceptions,
    prop_genLexTokenKindConstructorCoverage,
    prop_importDeclParserArbitraryTokensNoExceptions,
    prop_lexerArbitraryTextNoExceptions,
    prop_moduleHeaderParserArbitraryTokensNoExceptions,
    prop_moduleParserArbitraryTokensNoExceptions,
    prop_patternParserArbitraryTokensNoExceptions,
    prop_preprocessorArbitraryTextNoExceptions,
    prop_typeParserArbitraryTokensNoExceptions,
  )
import Test.Properties.ParensIdempotency
  ( prop_declParensIdempotent,
    prop_exprParensIdempotent,
    prop_moduleParensIdempotent,
    prop_patternParensIdempotent,
    prop_typeParensIdempotent,
  )
import Test.Properties.PatternRoundTrip (prop_patternPrettyRoundTrip)
import Test.Properties.ShorthandSubset
  ( prop_shorthandDeclSubsetOfShow,
    prop_shorthandExprSubsetOfShow,
    prop_shorthandLexTokenSubsetOfShow,
    prop_shorthandModuleSubsetOfShow,
    prop_shorthandTypeSubsetOfShow,
  )
import Test.Properties.TypeRoundTrip (prop_existsTypePrettyRoundTrip, prop_typePrettyRoundTrip)
import Test.QuickCheck (Arbitrary (arbitrary), Gen, Property, counterexample, shrink)
import Test.QuickCheck.Gen qualified as QGen
import Test.QuickCheck.Random qualified as QRandom
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck qualified as QC
import Text.Megaparsec (runParser)
import Text.Megaparsec qualified as MP
import Text.Megaparsec.Error qualified as MPE
import Text.Read (readMaybe)

tenMinutes :: Timeout
tenMinutes = Timeout (10 * 60 * 1000000) "10m"

sampleGen :: Int -> Gen a -> [a]
sampleGen count gen = QGen.unGen (QC.vectorOf count gen) (QRandom.mkQCGen 20260415) 5

renderPretty :: (Pretty a) => a -> Text
renderPretty = renderStrict . layoutPretty defaultLayoutOptions . pretty

assertEqualShorthand :: (Shorthand a, Eq a) => String -> a -> a -> Assertion
assertEqualShorthand context expected actual
  | expected == actual = return ()
  | otherwise = assertFailure ("context: " <> context <> "\nexpected:\n" <> show (shorthand expected) <> "\nactual:\n" <> show (shorthand actual))

assertParsedStrippedExprShapeRoundTrip :: ParserConfig -> Text -> Assertion
assertParsedStrippedExprShapeRoundTrip config source =
  case parseExpr config source of
    ParseOk expr ->
      let stripped = stripParens (stripSourceSpans expr)
          rendered = renderPretty stripped
       in case parseExpr config rendered of
            ParseOk reparsed -> do
              assertEqualShorthand (T.unpack rendered) (stripSourceSpans stripped) (stripSourceSpans (stripParens reparsed))
            ParseErr bundle ->
              assertFailure ("expected pretty-printed expression to reparse, got:\n" <> formatParseErrors "<test>" Nothing bundle)
    ParseErr bundle ->
      assertFailure ("expected parse success for:\n" <> T.unpack source <> "\n" <> formatParseErrors "<test>" Nothing bundle)

assertParsedStrippedPatternShapeRoundTrip :: ParserConfig -> Text -> Assertion
assertParsedStrippedPatternShapeRoundTrip config source =
  case parsePattern config source of
    ParseOk pat ->
      let stripped = stripParens pat
          rendered = renderPretty stripped
       in case parsePattern config rendered of
            ParseOk reparsed ->
              assertEqual "reparsed pattern" (stripSourceSpans stripped) (stripSourceSpans (stripParens reparsed))
            ParseErr bundle ->
              assertFailure ("expected pretty-printed pattern to reparse:\n" <> T.unpack rendered <> "\ngot:\n" <> formatParseErrors "<test>" Nothing bundle)
    ParseErr bundle ->
      assertFailure ("expected parse success for " <> T.unpack source <> "\n" <> formatParseErrors "<test>" Nothing bundle)

assertParsedStrippedDeclShapeRoundTrip :: ParserConfig -> Text -> Assertion
assertParsedStrippedDeclShapeRoundTrip config source =
  case parseDecl config source of
    ParseOk decl ->
      let stripped = stripParens decl
          rendered = renderPretty stripped
       in case parseDecl config rendered of
            ParseOk reparsed ->
              assertEqual "reparsed declaration" (stripSourceSpans stripped) (stripSourceSpans (stripParens reparsed))
            ParseErr bundle ->
              assertFailure ("expected pretty-printed declaration to reparse, got:\n" <> formatParseErrors "<test>" Nothing bundle)
    ParseErr bundle ->
      assertFailure ("expected parse success for " <> T.unpack source <> "\n" <> formatParseErrors "<test>" Nothing bundle)

assertParsedStrippedModuleShapeRoundTrip :: ParserConfig -> Text -> Assertion
assertParsedStrippedModuleShapeRoundTrip config source =
  case parseModule config source of
    ([], modu) ->
      let stripped = stripParens (stripSourceSpans modu)
          rendered = renderPretty stripped
       in case parseModule config rendered of
            ([], reparsed) ->
              assertEqualShorthand (T.unpack rendered) stripped (stripSourceSpans (stripParens reparsed))
            (errs, _) ->
              assertFailure ("expected pretty-printed module to reparse, got:\n" <> formatParseErrors "<test>" (Just rendered) errs)
    (errs, _) ->
      assertFailure ("expected parse success for:\n" <> T.unpack source <> "\n" <> formatParseErrors "<test>" (Just source) errs)

assertParsedModulePrettyContains :: Text -> Text -> Assertion
assertParsedModulePrettyContains source expected =
  case parseModule defaultConfig source of
    ([], modu) ->
      let rendered = renderPretty modu
       in assertBool ("expected rendered module to contain " <> T.unpack expected) (expected `T.isInfixOf` rendered)
    (errs, _) ->
      assertFailure ("expected parse success, got: " <> show errs)

assertExprRenderingRoundTrip :: ParserConfig -> Expr -> Text -> Assertion
assertExprRenderingRoundTrip config expr rendered =
  case parseExpr config rendered of
    ParseOk reparsed ->
      assertEqual "reparsed expression" (stripSourceSpans (addExprParens expr)) (stripSourceSpans reparsed)
    ParseErr bundle ->
      assertFailure ("expected pretty-printed expression to reparse, got:\n" <> formatParseErrors "<test>" Nothing bundle)

lazyExceptionParser :: TokParser ()
lazyExceptionParser = error "lazy parser was forced"

test_lazyDoesNotForceParser :: Assertion
test_lazyDoesNotForceParser =
  case runParser parser "<lazy-test>" (mkTokStreamFromTokens []) of
    Left bundle -> assertFailure (show bundle)
    Right () -> pure ()
  where
    parser = do
      _ <- lazy lazyExceptionParser
      pure ()

test_lazyForcesParserWhenResultIsForced :: Assertion
test_lazyForcesParserWhenResultIsForced =
  case runParser ((\(value, _, _) -> value) <$> lazy lazyExceptionParser) "<lazy-test>" (mkTokStreamFromTokens []) of
    Left bundle -> assertFailure (show bundle)
    Right value -> do
      result <- try (evaluate value) :: IO (Either ErrorCall ())
      case result of
        Left _ -> pure ()
        Right () -> assertFailure "expected the lazy parser to be forced"

test_lazyPreservesErrors :: Assertion
test_lazyPreservesErrors =
  case runParser ((\(_, finalState, _) -> finalState) <$> lazy lazyErrorParser) "<lazy-test>" (mkTokStreamFromTokens []) of
    Left bundle -> assertFailure (show bundle)
    Right finalState -> assertEqual "error count" 1 (length (MP.stateParseErrors finalState))
  where
    lazyErrorParser :: TokParser ()
    lazyErrorParser = MP.registerParseError (MPE.TrivialError 0 Nothing Set.empty)

main :: IO ()
main = buildTests >>= defaultMain

test_operatorWhitespaceExtConflictWarnings :: Assertion
test_operatorWhitespaceExtConflictWarnings =
  mapM_
    check
    [ ("x = f $y", [("$", 7)]),
      ("x = f $$y", [("$$", 7)]),
      ("x = f %y", [("%", 7)]),
      ("x = f $(y)", [("$", 7)]),
      ("x = f {- c -}$y", [("$", 14)]),
      ("x = f $y\ny = g $$z", [("$", 7), ("$$", 7)]),
      ("x = f $ y", []),
      ("x = f$y", []),
      -- A virtual layout token or a pragma is not the token before the operator.
      ("x = case y of$z", []),
      ("x = (do y;$z)", [("$", 11)]),
      ("x = f {-# SCC \"a\" #-}$y", [("$", 22)]),
      ("x = (f)$y", []),
      ("x = f $! y", []),
      ("x = f % y", []),
      ("{-# LANGUAGE TemplateHaskell #-}\nx = f $y", []),
      ("{-# LANGUAGE LinearTypes #-}\nx :: a %m -> a\nx = undefined", [])
    ]
  where
    check :: (Text, [(Text, Int)]) -> Assertion
    check (source, expected) =
      let (errs, warnings, _) = parseModuleWithWarnings defaultConfig source
       in do
            assertEqual ("parse errors of " <> T.unpack source) [] errs
            assertEqual
              ("warnings of " <> T.unpack source)
              [("operator-whitespace-ext-conflict", "The prefix operator `" <> operator <> "` starts", column) | (operator, column) <- expected]
              [ (parserWarningFlag warning, T.unwords (take 5 (T.words (parserWarningMessage warning))), snd (spanStart source (parserWarningSpan warning)))
              | warning <- warnings
              ]

buildTests :: IO TestTree
buildTests = do
  parserGolden <- parserGoldenTests
  performance <- parserPerformanceTests
  errorMessages <- errorMessageTests
  oracle <- oracleTests
  lexer <- lexerTests
  pure $
    testGroup
      "aihc-parser"
      [ parserGolden,
        performance,
        errorMessages,
        lexer,
        testGroup
          "parser"
          [ testGroup
              "lazy"
              [ testCase "does not run the parser until its result is forced" test_lazyDoesNotForceParser,
                testCase "runs the parser when its result is forced" test_lazyForcesParserWhenResultIsForced,
                testCase "preserves errors from the lazy parser" test_lazyPreservesErrors
              ],
            testCase "preserves patterns in expression and binding positions" test_bindingPatternFallback,
            testCase "warns for a prefix operator that an extension reads differently" test_operatorWhitespaceExtConflictWarnings,
            testCase "emits lexer error token for unterminated strings" test_unterminatedStringProducesErrorToken,
            testCase "emits lexer error token for unterminated block comments" test_unterminatedBlockCommentProducesErrorToken,
            testCase "applies hash line directives to subsequent tokens" test_hashLineDirectiveUpdatesSpan,
            testCase "applies gcc-style hash line directives to subsequent tokens" test_gccHashLineDirectiveUpdatesSpan,
            testCase "skips leading shebang lines as trivia" test_leadingShebangIsSkipped,
            testCase "skips space-prefixed shebang lines as trivia" test_spacedLeadingShebangIsSkipped,
            testCase "skips mid-stream shebang lines as trivia" test_midStreamShebangIsSkipped,
            testCase "does not misclassify line-start #) as a directive" test_lineStartHashTokenIsNotDirective,
            testCase "lexes overloaded labels as single tokens" test_overloadedLabelLexesAsSingleToken,
            testCase "applies module header LANGUAGE pragmas in source order" test_headerPragmasApplyInSourceOrder,
            testCase "preserves bundled export wildcard position" test_bundledExportWildcardPosition,
            testCase "parses associated data family operator names" test_associatedDataFamilyOperatorName,
            testCase "parses infix associated data family operator names" test_associatedDataFamilyInfixOperatorName,
            testCase "lexes quoted overloaded labels" test_quotedOverloadedLabelLexes,
            testCase "does not lex symbolic unicode as overloaded labels" test_unicodeSymbolIsNotOverloadedLabel,
            testCase "lexes string gaps before a closing quote" test_stringGapBeforeClosingQuoteLexes,
            testCase "pretty-prints overloaded labels with delimiter spacing" test_overloadedLabelPrettyPrintsWithDelimiterSpacing,
            testCase "applies LINE pragmas to subsequent tokens" test_linePragmaUpdatesSpan,
            testCase "applies a LINE pragma file name to subsequent tokens" test_linePragmaUpdatesSourceName,
            testCase "applies COLUMN pragmas to subsequent tokens" test_columnPragmaUpdatesSpan,
            testCase "source map gives the positions of tokens" test_sourceMapPositions,
            testCase "source map gives the positions of edge spans" test_sourceMapEdgeSpans,
            testCase "applies COLUMN pragmas in the middle of a line" test_inlineColumnPragmaUpdatesSpan,
            testCase "a LINE pragma in the middle of a line keeps the column" test_inlineLinePragmaKeepsColumn,
            testCase "sets lexTokenAtLineStart correctly" test_tokenAtLineStartWithoutDirective,
            testCase "hash line directive sets lexTokenAtLineStart" test_hashLineDirectiveSetsAtLineStart,
            testCase "hash line directive preserves layout" test_hashLineDirectivePreservesLayout,
            testCase "inserts empty case layout at EOF" test_emptyCaseLayoutAtEof,
            testCase "comments are ignored in module headers" test_commentsIgnoredInModuleHeaders,
            testCase "comments are ignored by layout" test_commentsIgnoredByLayout,
            testCase "comments preserve trivia for negative literals" test_commentsPreserveTriviaForNegativeLiterals,
            testCase "indented hash-line is operator, not directive" test_indentedHashLineIsOperator,
            testCase "TransformListComp reserves by and using" test_transformListCompReservesByAndUsing,
            testCase "lexes alternate valid character literal spellings" test_alternateCharLiteralSpellingsLexLikeGhc,
            testCase "lexes control-backslash character literal" test_controlBackslashCharLiteralLexes,
            testCase "parses character literals after escaped backslash cons patterns" test_escapedBackslashConsPatternCharLiteralParses,
            testCase "generated identifiers reject lexer keywords" test_generatedIdentifiersRejectLexerKeywords,
            testCase "generated identifiers reject standalone underscore" test_generatedIdentifiersRejectStandaloneUnderscore,
            testCase "shrunk identifiers reject standalone underscore" test_shrunkIdentifiersRejectStandaloneUnderscore,
            testCase "shrunk pattern type signatures shrink their types" test_shrunkPatternTypeSignaturesShrinkTypes,
            testCase "shrunk standalone kind signatures shrink binder kinds" test_shrunkStandaloneKindSignaturesShrinkBinderKinds,
            testCase "shrunk module headers without warnings make progress" test_shrunkModuleHeaderWithoutWarningMakesProgress,
            testCase "syntax utility functions cover public edge cases" test_syntaxUtilityFunctions,
            testCase "parse errors without a token are located at the parser offset" test_parseErrorOffsetSpan,
            testCase "shrunk class default pattern binds make progress" test_shrunkClassDefaultPatternBindMakesProgress,
            testCase "parsed binders carry source spans" test_parsedBindersCarrySourceSpans,
            testCase "function binding matches carry the equation span" test_functionMatchesCarryEquationSpan,
            testCase "every top-level declaration carries a source span" test_everyTopLevelDeclarationCarriesSourceSpan,
            testCase "implicit layout blocks end at their last token" test_implicitLayoutBlocksEndAtLastToken,
            testCase "blocks closed by the parse-error rule end at their last token" test_parseErrorClosedBlocksEndAtLastToken,
            testCase "empty blocks closed by the parse-error rule end at their last token" test_emptyParseErrorClosedBlocksEndAtLastToken,
            testCase "pragma items have the span of the pragma" test_pragmaItemsHavePragmaSpan,
            testCase "the flat parser supports a semicolon after a pragma" test_flatSemicolonAfterPragma,
            testCase "an or-pattern needs no parentheses in a case alternative" test_orPatternsWithoutParens,
            testCase "the flat parser continues after an error in a top-level item" test_flatRecovery,
            testCase "flat parser errors tell what the parser expected" test_flatExpected,
            QC.testProperty "the flat parser gives one error for each broken top-level item" prop_flatRecovery,
            testCase "the flat parser supports a pragma in a rare position" test_flatRarePragmas,
            testCase "the flat parser supports a multi-way if in braces after then" test_flatBracedMultiWayIf,
            testCase "a float literal can have a very large exponent" test_floatLargeExponents,
            testCase "float values with very large exponents can be compared" test_floatValueLargeComparison,
            testCase "a float value can be a rational number" test_floatValueRational,
            QC.testProperty "float values are equal if they are the same number" prop_floatValueEquality,
            testCase "the flat parser continues after a token that cannot follow an import" test_flatTokenAfterImport,
            testCase "the flat parser continues the imports after an item that is not an import" test_flatWrongItemInImports,
            testCase "the flat parser gives one error for the imports after a declaration" test_flatImportsAfterDeclaration,
            testCase "the flat parser stops at a line to the left of the module" test_flatLineLeftOfModule,
            testCase "the flat import parser gives the errors of the imports" test_flatImportErrors,
            testCase "the span of a module does not contain the file-header pragmas" test_moduleSpanAfterPragmas,
            testCase "a bracket does not stop the layout rule" test_layoutInBrackets,
            testCase "a declaration pragma opens the block of a module without a header" test_moduleBlockAtPragma,
            testCase "a pragma without a keyword is a block comment" test_pragmaWithoutKeyword,
            testCase "a pragma with an unknown keyword is a nested block comment" test_unknownPragmaNests,
            testCase "a comment pragma does not separate or join the items of a block" test_commentPragmaInBlock,
            testCase "a LINE or COLUMN pragma keeps the layout" test_positionPragmaKeepsLayout,
            QC.testProperty "the flat header scanner agrees with the header reader" prop_flatHeaderExtensionsAgree,
            localOption (QC.QuickCheckTests 2000) $
              QC.testProperty "the scan for directives agrees with the lexer" prop_directiveStepsAgree,
            testCase "the flat imports parser does not parse the declarations" test_flatImportsSkipDeclarations,
            testCase "shrunk arrow command infix lhs modules make progress" test_shrunkArrowCommandInfixLhsModuleMakesProgress,
            testCase "shrunk wildcard pattern binds do not cycle" test_shrunkWildcardPatternBindsDoNotCycle,
            testCase "shrunk infix expression left operands do not cycle" test_shrunkInfixExprLeftOperandsDoNotCycle,
            testCase "shrunk right sections do not keep prefix minus" test_shrunkRightSectionsDoNotKeepPrefixMinus,
            testCase "shrunk let expressions do not cycle through simple lets" test_shrunkLetExpressionsDoNotCycleThroughSimpleLets,
            testCase "shrunk wildcard let expressions do not cycle through simple lets" test_shrunkWildcardLetExpressionsDoNotCycleThroughSimpleLets,
            testCase "generated identifiers accept unicode variable characters" test_generatedIdentifiersAcceptUnicodeVariableCharacters,
            testCase "lexes unicode identifier continuation characters" test_unicodeIdentifierContinuationCharactersLex,
            testCase "generated identifiers accept MagicHash suffixes" test_generatedIdentifiersAcceptMagicHashSuffixes,
            testCase "generated constructor identifiers accept unicode uppercase and number tails" test_generatedConstructorIdentifiersAcceptUnicodeCharacters,
            testCase "data CTYPE pragmas round-trip" test_dataDeclCTypePragmaRoundTrips,
            testCase "newtype CTYPE pragmas round-trip" test_newtypeCTypePragmaRoundTrips,
            testCase "generated constructor identifiers accept MagicHash suffixes" test_generatedConstructorIdentifiersAcceptMagicHashSuffixes,
            testCase "lexes identifiers with repeated MagicHash suffixes" test_magicHashIdentifierLexes,
            testCase "parses repeated MagicHash suffixes in exports" test_magicHashExportParses,
            testCase "quasiquotes do not enable Template Haskell name quotes" test_quasiQuotesDoNotEnableTHNameQuotes,
            testCase "generated constructor symbols reject reserved spellings" test_generatedConstructorSymbolsRejectReservedSpellings,
            testCase "generated variable symbols reject reserved spellings" test_generatedVariableSymbolsRejectReservedSpellings,
            testCase "generated operators reject arrow tail spellings" test_generatedOperatorsRejectArrowTailSpellings,
            testCase "generated expressions can include mdo" test_generatedExpressionsCanIncludeMdo,
            testCase "generated expressions can include SCC pragmas" test_generatedExpressionsCanIncludeSccPragmas,
            testCase "generated expressions can include explicit type syntax" test_generatedExpressionsCanIncludeExplicitTypeSyntax,
            testCase "pretty-prints negated layout-ending list-comprehension bodies" test_prettyNegatedLayoutEndingListCompBody,
            testCase "pretty-prints layout let guards in multi-way if" test_prettyLayoutLetGuardInMultiWayIf,
            testCase "pretty-prints typed let guards in case alternatives on separate lines" test_prettyTypedLetGuardInCaseAlt,
            testCase "pretty-prints multi-way if left operands using layout" test_prettyMultiWayIfInfixLhs,
            testCase "pretty-prints multi-way if left operands inside do using layout" test_prettyMultiWayIfInfixLhsInsideDo,
            testCase "pretty-prints multi-way if left operands inside unboxed tuples with parentheses" test_prettyMultiWayIfInfixLhsInsideUnboxedTuple,
            testCase "pretty-prints multi-way if left operands inside unboxed sums with parentheses" test_prettyMultiWayIfInfixLhsInsideUnboxedSum,
            testCase "pretty-prints multi-way if left operands in infix chains using layout" test_prettyMultiWayIfNestedInfixLhs,
            testCase "pretty-prints multi-way if parallel comprehension bodies using layout" test_prettyMultiWayIfParallelListCompBody,
            testCase "pretty-prints lambda-case applicative chains without extra parens" test_prettyLambdaCaseApplicativeChain,
            testCase "pretty-prints TH splices before record dots with parentheses" test_prettySpliceRecordDotBase,
            testCase "pretty-prints qualified variable TH splices before record dots without parentheses" test_prettyQualifiedVarSpliceRecordDotBase,
            testCase "rejects compact explicit type namespace TH splices" test_compactExplicitTypeNamespaceTHSplicesReject,
            testCase "pretty-prints infix RHS open-ended expressions inside sections" test_prettyInfixRhsOpenEndedInsideSection,
            testCase "pretty-prints nested infix RHS expressions inside sections" test_prettyNestedInfixRhsInsideSection,
            testCase "pretty-prints right sections with bare infix operands" test_prettyRightSectionInfixOperand,
            testCase "pretty-prints infix RHS open-ended expressions before following infix operators" test_prettyInfixRhsOpenEndedBeforeFollowingInfix,
            testCase "parenthesizes transform-list-comp group-by infix RHS before using" test_transformListCompGroupByInfixRhsParens,
            testCase "preserves transform-list-comp then-by lambda-case RHS" test_transformListCompThenByLambdaCaseRhs,
            testCase "parenthesizes lambda RHS before following infix operators" test_lambdaInfixRhsBeforeFollowingInfixParens,
            testCase "parenthesizes if RHS before following infix operators" test_ifInfixRhsBeforeFollowingInfixParens,
            testCase "parenthesizes infix RHS operands inside left sections" test_infixRhsInsideLeftSectionParens,
            testCase "pretty-prints reserved at right sections" test_prettyReservedAtRightSection,
            testCase "pretty-prints reserved at operator variables" test_prettyReservedAtOperatorVariable,
            testCase "parses applications of reserved at operator variables" test_reservedAtOperatorVariableApplication,
            testCase "parses reserved at operator variables in pattern splices" test_reservedAtOperatorVariableInPatternSplice,
            testCase "rejects reserved operators as parenthesized operator expressions" test_parenOperatorExprRejectsReservedOperators,
            testCase "pretty-prints type applications after layout-ending functions" test_prettyTypeAppAfterLayoutEndingFunction,
            testCase "pretty-prints type signatures after layout-ending functions" test_prettyTypeSigAfterLayoutEndingFunction,
            testCase "pretty-prints operators after layout-rendered do blocks" test_prettyOperatorAfterLayoutDoBlock,
            testCase "pretty-prints negated open-ended expressions inside left sections" test_prettyNegatedOpenEndedSectionLhs,
            testCase "pretty-prints negated open-ended type signature bodies" test_prettyNegatedOpenEndedTypeSigBody,
            testCase "parenthesizes command lambda RHS before following infix operators" test_commandLambdaRhsBeforeFollowingInfixParens,
            testCase "pretty-prints record-dot TH splice bases" test_prettyRecordDotTHSpliceBase,
            testCase "inserts required parentheses" test_parenthesesInsertion,
            testCase "parses TH type quotes before constrained expression signatures" test_thTypeQuoteBeforeConstraintExprSig,
            testCase "parenthesizes view expressions ending with applied type signatures" test_viewExprAppliedTypeSigParens,
            testCase "parenthesizes the kinds of binders in declaration heads" test_declHeadBinderKindParens,
            testCase "parenthesizes multi-way if view expressions ending with type signatures in decls" test_viewExprMultiWayIfTypeSigParens,
            testCase "parenthesizes infix view expressions in lambda-cases" test_viewExprInfixLambdaCasesParens,
            testCase "leaves block infix lhs view expressions bare" test_viewExprBlockInfixLhsNoParens,
            testCase "breaks a long record after each comma" test_prettyLongRecordBreaksAfterCommas,
            testCase "fills the arguments of a long application" test_prettyLongApplicationFillsArguments,
            testCase "breaks a long type signature before each arrow" test_prettyLongTypeSignatureBreaksArrows,
            testCase "breaks a long data declaration before each constructor" test_prettyLongDataDeclBreaksConstructors,
            testCase "fills a long import list" test_prettyLongImportListFills,
            testCase "breaks a long instance head after its context" test_prettyLongInstanceHeadBreaksContext,
            testCase "leaves view expression block arguments bare" test_viewExprBlockArgumentNoParens,
            testCase "leaves multi-way-if app infix lhs view expressions bare" test_viewExprMultiWayIfAppInfixLhsNoParens,
            testCase "parenthesizes non-final let block arguments in view expressions" test_viewExprNonfinalLetBlockArgumentParens,
            testCase "parenthesizes non-final proc block arguments in view expressions" test_viewExprNonfinalProcBlockArgumentParens,
            testCase "parenthesizes arrow-command lhs applications ending in lambda-case" test_arrowCommandLhsLambdaCaseParens,
            testCase "parenthesizes arrow-command lhs applications ending in mdo" test_arrowCommandLhsMdoParens,
            testCase "parenthesizes arrow-command lhs applications ending in lambda-cases" test_arrowCommandLhsLambdaCasesParens,
            testCase "parenthesizes typed arrow-command RHS inside view expressions" test_viewExprArrowCommandTypeSigRhsParens,
            testCase "parenthesizes negated typed view expressions" test_viewExprNegatedTypeSigParens,
            testCase "pretty-prints typed view expressions without invalid layout" test_typedViewExprPrettyLayout,
            testCase "parenthesizes typed classic-if tuple view expressions" test_tupleClassicIfViewExprTypeSigParens,
            testCase "parenthesizes typed record-field view expressions with layout blocks" test_recordFieldViewExprTypeSigParens,
            testCase "rejects bare kind signatures as signature types" test_signatureTypeParserRejectsBareKindSignature,
            testCase "parses parenthesized kind signatures as signature types" test_signatureTypeParserParsesParenthesizedKindSignature,
            testCase "parses delimited kind signatures as signature types" test_signatureTypeParserParsesDelimitedKindSignature,
            testCase "rejects nested bare delimited kind signatures" test_typeParserRejectsNestedBareDelimitedKindSignature,
            testCase "rejects bare kind signatures in signature type applications" test_signatureTypeParserRejectsAppArgBareKindSignature,
            testCase "parses parenthesized kind signatures in signature type applications" test_signatureTypeParserParsesAppArgParenthesizedKindSignature,
            testCase "rejects bare kind signatures in signature implicit parameter bodies" test_signatureTypeParserRejectsImplicitParamBareKindSignature,
            testCase "rejects bare implicit parameter type arguments in contexts" test_typeParserRejectsBareImplicitParamContextAppArg,
            testCase "rejects bare context result kind signatures before outer kind signatures" test_typeParserRejectsBareContextResultKindSignatureBeforeOuterKindSignature,
            testCase "parses parenthesized context result kind signatures before outer kind signatures" test_typeParserParsesParenthesizedContextResultKindSignatureBeforeOuterKindSignature,
            testCase "rejects bare kind signatures in value signatures" test_declParserRejectsBareKindSignature,
            testCase "parses bare kind signatures as types" test_typeParserParsesBareKindSignature,
            testCase "parenthesizes forall body kind signatures in standalone kind signatures" test_standaloneKindSignatureForallBodyKindSigParens,
            testCase "preserves nested context kind signatures" test_typeParensNestedContextKindSignatureIsPreserved,
            testCase "shrunk do expressions keep a final expression statement" test_shrunkDoExpressionsKeepFinalExpression,
            testCase "formats roundtrip diffs minimally" test_roundtripDiffIsMinimal,
            localOption (QC.QuickCheckTests 2000) $
              QC.testProperty "generated valid char literal spellings lex like GHC" prop_validGeneratedCharLiteralSpellingsLexLikeGhc,
            QC.testProperty "generated operators reject dash-only comment starters" prop_generatedOperatorsRejectDashOnlyCommentStarters,
            localOption (QC.QuickCheckTests 25) $
              QC.testProperty "generated operators can produce unicode asterism" prop_generatedOperatorsCanProduceUnicodeAsterism,
            QC.testProperty "generated constructor symbols are valid" prop_generatedConstructorSymbolsAreValid,
            QC.testProperty "generated variable symbols are valid" prop_generatedVariableSymbolsAreValid
          ],
        testGroup
          "checkPattern (do-bind)"
          [ testCase "rejects if-then-else in pattern context" test_doBindRejectsIfExpr
          ],
        adjustOption (const tenMinutes) $
          testGroup
            "properties"
            [ QC.testProperty "expr paren insertion is minimal" prop_minimalParenthesesExpr,
              QC.testProperty "pattern paren insertion is minimal" prop_minimalParenthesesPattern,
              QC.testProperty "signature type paren insertion is minimal" prop_minimalParenthesesSignatureType,
              QC.testProperty "type paren insertion is minimal" prop_minimalParenthesesType,
              QC.testProperty "generated expr AST pretty-printer round-trip" prop_exprPrettyRoundTrip,
              QC.testProperty "generated decl AST pretty-printer round-trip" prop_declPrettyRoundTrip,
              QC.testProperty "generated data family instances can include inline result kinds" prop_generatedDataFamilyInstancesCanIncludeInlineResultKinds,
              QC.testProperty "generated class declarations can include associated data family operators" prop_generatedClassDeclsCanIncludeAssociatedDataFamilyOperators,
              QC.testProperty "generated class items include explicit associated type family syntax" prop_generatedAssociatedTypeFamiliesCanUseExplicitFamilyKeyword,
              QC.testProperty "generated class declarations cover all class item constructors" prop_generatedClassDeclsCoverAllClassItemConstructors,
              QC.testProperty "generated modules can include empty bundled imports" prop_generatedModulesCanIncludeEmptyBundledImports,
              QC.testProperty "generated type names can appear in empty bundled import syntax" prop_generatedTypeNamesSupportEmptyBundledImports,
              QC.testProperty "generated module AST pretty-printer round-trip" prop_modulePrettyRoundTrip,
              QC.testProperty "generated module AST validator" prop_moduleValidator,
              QC.testProperty "generated pattern AST pretty-printer round-trip" prop_patternPrettyRoundTrip,
              QC.testProperty "generated type AST pretty-printer round-trip" prop_typePrettyRoundTrip,
              QC.testProperty "generated type AST with exists pretty-printer round-trip" prop_existsTypePrettyRoundTrip,
              QC.testProperty "module paren insertion is idempotent" prop_moduleParensIdempotent,
              QC.testProperty "decl paren insertion is idempotent" prop_declParensIdempotent,
              QC.testProperty "expr paren insertion is idempotent" prop_exprParensIdempotent,
              QC.testProperty "pattern paren insertion is idempotent" prop_patternParensIdempotent,
              QC.testProperty "type paren insertion is idempotent" prop_typeParensIdempotent,
              QC.testProperty "module shorthand is a subset of Show" prop_shorthandModuleSubsetOfShow,
              QC.testProperty "decl shorthand is a subset of Show" prop_shorthandDeclSubsetOfShow,
              QC.testProperty "expr shorthand is a subset of Show" prop_shorthandExprSubsetOfShow,
              QC.testProperty "type shorthand is a subset of Show" prop_shorthandTypeSubsetOfShow,
              QC.testProperty "lex token shorthand is a subset of Show" prop_shorthandLexTokenSubsetOfShow,
              QC.testProperty "lex token kind generator covers constructors" prop_genLexTokenKindConstructorCoverage,
              testGroup
                "no exceptions"
                [ QC.testProperty "preprocessor accepts arbitrary text" prop_preprocessorArbitraryTextNoExceptions,
                  QC.testProperty "lexer accepts arbitrary text" prop_lexerArbitraryTextNoExceptions,
                  QC.testProperty "module parser accepts arbitrary tokens" prop_moduleParserArbitraryTokensNoExceptions,
                  QC.testProperty "expr parser accepts arbitrary tokens" prop_exprParserArbitraryTokensNoExceptions,
                  QC.testProperty "type parser accepts arbitrary tokens" prop_typeParserArbitraryTokensNoExceptions,
                  QC.testProperty "pattern parser accepts arbitrary tokens" prop_patternParserArbitraryTokensNoExceptions,
                  QC.testProperty "decl parser accepts arbitrary tokens" prop_declParserArbitraryTokensNoExceptions,
                  QC.testProperty "import decl parser accepts arbitrary tokens" prop_importDeclParserArbitraryTokensNoExceptions,
                  QC.testProperty "module header parser accepts arbitrary tokens" prop_moduleHeaderParserArbitraryTokensNoExceptions
                ]
            ],
        oracle,
        extensionMappingTests
      ]

test_unterminatedStringProducesErrorToken :: Assertion
test_unterminatedStringProducesErrorToken =
  case lexTokens "\"unterminated" of
    [LexToken {lexTokenKind = TkError _}, LexToken {lexTokenKind = TkEOF}] -> pure ()
    other -> assertFailure ("expected TkError followed by TkEOF, got: " <> show other)

test_unterminatedBlockCommentProducesErrorToken :: Assertion
test_unterminatedBlockCommentProducesErrorToken =
  case lexTokens "{-" of
    [LexToken {lexTokenKind = TkError _}, LexToken {lexTokenKind = TkEOF}] -> pure ()
    other -> assertFailure ("expected TkError followed by TkEOF, got: " <> show other)

test_hashLineDirectiveUpdatesSpan :: Assertion
test_hashLineDirectiveUpdatesSpan =
  case lexTokens source of
    [LexToken {lexTokenKind = TkVarId "x", lexTokenSpan = span'}, LexToken {lexTokenKind = TkEOF}] ->
      assertSourceSpan source "<input>" 42 1 42 2 9 10 span'
    other -> assertFailure ("expected identifier at line 42, got: " <> show other)
  where
    source = "#line 42\nx"

test_gccHashLineDirectiveUpdatesSpan :: Assertion
test_gccHashLineDirectiveUpdatesSpan =
  case lexTokens source of
    [LexToken {lexTokenKind = TkVarId "x", lexTokenSpan = span'}, LexToken {lexTokenKind = TkEOF}] ->
      assertSourceSpan source "generated.h" 42 1 42 2 19 20 span'
    other -> assertFailure ("expected identifier at line 42 from gcc-style directive, got: " <> show other)
  where
    source = "# 42 \"generated.h\"\nx"

test_leadingShebangIsSkipped :: Assertion
test_leadingShebangIsSkipped =
  case lexTokens source of
    [LexToken {lexTokenKind = TkVarId "main", lexTokenSpan = span'}, LexToken {lexTokenKind = TkEOF}] ->
      assertSourceSpan source "<input>" 2 1 2 5 22 26 span'
    other -> assertFailure ("expected leading shebang to be skipped, got: " <> show other)
  where
    source = "#!/usr/bin/env runghc\nmain\n"

test_spacedLeadingShebangIsSkipped :: Assertion
test_spacedLeadingShebangIsSkipped =
  case lexTokens source of
    [LexToken {lexTokenKind = TkVarId "main", lexTokenSpan = span'}, LexToken {lexTokenKind = TkEOF}] ->
      assertSourceSpan source "<input>" 2 1 2 5 23 27 span'
    other -> assertFailure ("expected spaced leading shebang to be skipped, got: " <> show other)
  where
    source = " #!/usr/bin/env runghc\nmain\n"

test_midStreamShebangIsSkipped :: Assertion
test_midStreamShebangIsSkipped =
  case lexTokens source of
    [ LexToken {lexTokenKind = TkVarId "x", lexTokenSpan = xSpan},
      LexToken {lexTokenKind = TkVarId "y", lexTokenSpan = ySpan},
      LexToken {lexTokenKind = TkEOF}
      ] -> do
        assertSourceSpan source "<input>" 1 1 1 2 0 1 xSpan
        assertSourceSpan source "<input>" 3 1 3 2 24 25 ySpan
    other -> assertFailure ("expected mid-stream shebang to be skipped, got: " <> show other)
  where
    source = "x\n#!/usr/bin/env runghc\ny"

test_lineStartHashTokenIsNotDirective :: Assertion
test_lineStartHashTokenIsNotDirective =
  case lexTokensWithExtensions [UnboxedTuples] "(#\n  x\n  #)" of
    [ LexToken {lexTokenKind = TkSpecialUnboxedLParen},
      LexToken {lexTokenKind = TkVarId "x"},
      LexToken {lexTokenKind = TkSpecialUnboxedRParen},
      LexToken {lexTokenKind = TkEOF}
      ] -> pure ()
    other -> assertFailure ("expected line-start #) to lex as an unboxed tuple token, got: " <> show other)

test_headerPragmasApplyInSourceOrder :: Assertion
test_headerPragmasApplyInSourceOrder =
  case [kind | LexToken {lexTokenKind = kind} <- lexModuleTokensWithExtensions [] source, isMagicHashCandidate kind] of
    [TkVarId "y", TkVarSym "#"] -> pure ()
    other -> assertFailure ("expected NoMagicHash to win over the earlier MagicHash, got: " <> show other)
  where
    source = "{-# LANGUAGE MagicHash #-}\n{-# LANGUAGE NoMagicHash #-}\nmodule M where\nx = y#\n"
    isMagicHashCandidate kind =
      case kind of
        TkVarId name -> name == "y" || name == "y#"
        TkVarSym _ -> True
        _ -> False

test_overloadedLabelLexesAsSingleToken :: Assertion
test_overloadedLabelLexesAsSingleToken =
  case lexTokensWithExtensions [OverloadedLabels] "#typeUrl" of
    [LexToken {lexTokenKind = TkOverloadedLabel "typeUrl" "#typeUrl"}, LexToken {lexTokenKind = TkEOF}] -> pure ()
    other -> assertFailure ("expected overloaded label token, got: " <> show other)

test_quotedOverloadedLabelLexes :: Assertion
test_quotedOverloadedLabelLexes =
  case lexTokensWithExtensions [OverloadedLabels] "#\"The quick brown fox\"" of
    [LexToken {lexTokenKind = TkOverloadedLabel "The quick brown fox" "#\"The quick brown fox\""}, LexToken {lexTokenKind = TkEOF}] -> pure ()
    other -> assertFailure ("expected quoted overloaded label token, got: " <> show other)

test_unicodeSymbolIsNotOverloadedLabel :: Assertion
test_unicodeSymbolIsNotOverloadedLabel = do
  case lexTokensWithExtensions [OverloadedLabels] "#﹏" of
    [LexToken {lexTokenKind = TkVarSym "#﹏"}, LexToken {lexTokenKind = TkEOF}] -> pure ()
    other -> assertFailure ("expected symbolic operator tokens, got: " <> show other)
  let config = defaultConfig {parserExtensions = [Arrows, MagicHash, OverloadedLabels]}
      source = "0.0 = proc 0.0 -> 0 -<< 'w'# where { ( #﹏ ) = proc C -> [] -< [] }"
  case parseDecl config source of
    ParseOk _ -> pure ()
    ParseErr bundle ->
      assertFailure ("expected parse success for " <> T.unpack source <> "\n" <> formatParseErrors "<test>" Nothing bundle)

test_stringGapBeforeClosingQuoteLexes :: Assertion
test_stringGapBeforeClosingQuoteLexes = do
  case lexTokens (T.pack "\"\\\n\\\"") of
    [LexToken {lexTokenKind = TkString ""}, LexToken {lexTokenKind = TkEOF}] -> pure ()
    other -> assertFailure ("expected empty string token after string gap, got: " <> show other)
  case lexTokens (T.pack "\"\\\n\\c\"") of
    [LexToken {lexTokenKind = TkString "c"}, LexToken {lexTokenKind = TkEOF}] -> pure ()
    other -> assertFailure ("expected string token with literal c after string gap, got: " <> show other)

test_overloadedLabelPrettyPrintsWithDelimiterSpacing :: Assertion
test_overloadedLabelPrettyPrintsWithDelimiterSpacing = do
  let config = defaultConfig {parserExtensions = [OverloadedLabels, UnboxedTuples]}
      exprs =
        [ ETuple Boxed [Just (EOverloadedLabel "a" "#a"), Nothing],
          EList [EOverloadedLabel "a" "#a"],
          EParen (EOverloadedLabel "a" "#a")
        ]
      rendered = map (renderStrict . layoutPretty defaultLayoutOptions . pretty) exprs
      expected = ["( #a, )", "[ #a]", "( #a)"]
  assertEqual "pretty-printed forms" expected rendered
  mapM_
    ( \source ->
        case parseExpr config source of
          ParseErr err -> assertFailure ("expected parse success for " <> T.unpack source <> "\n" <> formatParseErrors "<test>" Nothing err)
          ParseOk _ -> pure ()
    )
    rendered

test_linePragmaUpdatesSpan :: Assertion
test_linePragmaUpdatesSpan =
  case lexTokens source of
    [LexToken {lexTokenKind = TkVarId "x", lexTokenSpan = span'}, LexToken {lexTokenKind = TkEOF}] ->
      assertSourceSpan source "<input>" 17 1 17 2 16 17 span'
    other -> assertFailure ("expected identifier at line 17, got: " <> show other)
  where
    source = "{-# LINE 17 #-}\nx"

test_linePragmaUpdatesSourceName :: Assertion
test_linePragmaUpdatesSourceName =
  case lexTokens source of
    [LexToken {lexTokenKind = TkVarId "x", lexTokenSpan = span'}, LexToken {lexTokenKind = TkEOF}] ->
      assertSourceSpan source "Demo.hsc" 14 1 14 2 27 28 span'
    other -> assertFailure ("expected identifier at Demo.hsc line 14, got: " <> show other)
  where
    source = "{-# LINE 14 \"Demo.hsc\" #-}\nx"

test_columnPragmaUpdatesSpan :: Assertion
test_columnPragmaUpdatesSpan =
  case lexTokens source of
    [ LexToken {lexTokenKind = TkVarId "x"},
      LexToken {lexTokenKind = TkVarId "y", lexTokenSpan = span'},
      LexToken {lexTokenKind = TkEOF}
      ] -> assertSourceSpan source "<input>" 2 7 2 8 18 19 span'
    other -> assertFailure ("expected second identifier at column 7, got: " <> show other)
  where
    source = "x\n{-# COLUMN 7 #-}y"

test_inlineColumnPragmaUpdatesSpan :: Assertion
test_inlineColumnPragmaUpdatesSpan =
  case lexTokens source of
    [ LexToken {lexTokenKind = TkVarId "x", lexTokenSpan = xSpan},
      LexToken {lexTokenKind = TkVarId "y", lexTokenSpan = ySpan},
      LexToken {lexTokenKind = TkEOF}
      ] -> do
        assertSourceSpan source "<input>" 1 1 1 2 0 1 xSpan
        assertSourceSpan source "<input>" 1 7 1 8 17 18 ySpan
    other -> assertFailure ("expected inline COLUMN pragma to update same-line column, got: " <> show other)
  where
    source = "x{-# COLUMN 7 #-}y"

test_inlineLinePragmaKeepsColumn :: Assertion
test_inlineLinePragmaKeepsColumn =
  case lexTokens source of
    [ LexToken {lexTokenKind = TkVarId "x"},
      LexToken {lexTokenKind = TkVarId "y", lexTokenSpan = ySpan, lexTokenStartCol = 18, lexTokenAtLineStart = False},
      LexToken {lexTokenKind = TkEOF}
      ] -> assertSourceSpan source "a" 3 18 3 19 17 18 ySpan
    other -> assertFailure ("expected y at column 18 in the line of x, got: " <> show other)
  where
    source = "x{-#LINE 3 \"a\"#-}y"

test_tokenAtLineStartWithoutDirective :: Assertion
test_tokenAtLineStartWithoutDirective =
  case lexTokens "x y" of
    [LexToken {lexTokenKind = TkVarId "x", lexTokenAtLineStart = True}, LexToken {lexTokenKind = TkVarId "y", lexTokenAtLineStart = False}, LexToken {lexTokenKind = TkEOF}] ->
      pure ()
    other -> assertFailure ("expected x at line start and y not at line start, got: " <> show other)

test_hashLineDirectiveSetsAtLineStart :: Assertion
test_hashLineDirectiveSetsAtLineStart =
  case lexTokens "x\n#line 1 \"foo.hs\"\ny" of
    [LexToken {lexTokenKind = TkVarId "x", lexTokenAtLineStart = True}, LexToken {lexTokenKind = TkVarId "y", lexTokenAtLineStart = True}, LexToken {lexTokenKind = TkEOF}] ->
      pure ()
    other -> assertFailure ("expected x and y both at line start, got: " <> show other)

test_hashLineDirectivePreservesLayout :: Assertion
test_hashLineDirectivePreservesLayout =
  let source = T.unlines ["module Test where", "x = 1", "#line 1 \"foo.hs\"", "y = 2"]
      (errs, modu) = parseModule defaultConfig source
   in do
        assertBool ("expected no parse errors, got: " <> show errs) (null errs)
        assertEqual "expected two declarations" 2 (length (moduleDecls modu))

test_functionMatchesCarryEquationSpan :: Assertion
test_functionMatchesCarryEquationSpan =
  let source =
        T.unlines
          [ "f x = x",
            "g = let h y = y in h",
            "instance C T where m z = z"
          ]
      (errs, modu) = parseModule defaultConfig source
      assertMatchSpan label equationSpan matches =
        case matches of
          [Match {matchSourceSpan}] -> do
            assertBool (label <> ": expected a source span, got noSourceSpan") (matchSourceSpan /= noSourceSpan)
            assertEqual (label <> ": match span") equationSpan matchSourceSpan
          other -> assertFailure (label <> ": expected one match, got: " <> show other)
   in do
        assertBool ("expected no parse errors, got: " <> show errs) (null errs)
        case moduleDecls modu of
          [ DeclSourceSpan topSpan (DeclValue (FunctionBind _ topMatches)),
            DeclSourceSpan _ (DeclValue (PatternBind _ _ (UnguardedRhs _ letExpr _))),
            DeclSourceSpan _ (DeclInstance InstanceDecl {instanceDeclItems = [InstanceItemSourceSpan itemSpan (InstanceItemBind (FunctionBind _ itemMatches))]})
            ] -> do
              assertMatchSpan "top-level function" topSpan topMatches
              assertMatchSpan "instance method" itemSpan itemMatches
              case peelExprSourceSpan letExpr of
                ELetDecls [DeclSourceSpan localSpan (DeclValue (FunctionBind _ localMatches))] _ ->
                  assertMatchSpan "local function" localSpan localMatches
                other -> assertFailure ("expected a let expression with one function, got: " <> show other)
          other -> assertFailure ("unexpected declarations: " <> show other)

-- | A virtual close brace has the span of the token before it. Thus the span
-- of an implicit layout block does not reach the token after the block.
test_implicitLayoutBlocksEndAtLastToken :: Assertion
test_implicitLayoutBlocksEndAtLastToken =
  let source =
        T.unlines
          [ "f = do",
            "  x",
            "g = (do y) z",
            "h = let a = 1 in a"
          ]
      (errs, modu) = parseModule defaultConfig source
   in do
        assertBool ("expected no parse errors, got: " <> show errs) (null errs)
        case moduleDecls modu of
          [ DeclSourceSpan fSpan (DeclValue (PatternBind _ _ (UnguardedRhs _ (ESourceSpan fDoSpan (EDo _ _)) _))),
            DeclSourceSpan _ (DeclValue (PatternBind _ _ (UnguardedRhs _ gExpr _))),
            DeclSourceSpan _ (DeclValue (PatternBind _ _ (UnguardedRhs _ hExpr _)))
            ] -> do
              -- Before the fix, these spans ended in the token @g@ (3:1-3:2).
              assertSourceSpan source "<input>" 1 1 2 4 0 10 fSpan
              assertSourceSpan source "<input>" 1 5 2 4 4 10 fDoSpan
              case peelExprSourceSpan gExpr of
                EApp paren _
                  | EParen (ESourceSpan gDoSpan (EDo _ _)) <- peelExprSourceSpan paren ->
                      assertSourceSpan source "<input>" 3 6 3 10 16 20 gDoSpan
                other -> assertFailure ("expected an application of a do block, got: " <> show other)
              case peelExprSourceSpan hExpr of
                ELetDecls [DeclSourceSpan localSpan _] _ ->
                  assertSourceSpan source "<input>" 4 9 4 14 32 37 localSpan
                other -> assertFailure ("expected a let expression with one declaration, got: " <> show other)
          other -> assertFailure ("unexpected declarations: " <> show other)

test_parseErrorClosedBlocksEndAtLastToken :: Assertion
test_parseErrorClosedBlocksEndAtLastToken =
  case parseExpr defaultConfig source of
    ParseOk expr ->
      case peelExprSourceSpan expr of
        EList [ESourceSpan firstDoSpan (EDo _ _), _] ->
          -- Before the fix, this span ended at the comma (1:7).
          assertSourceSpan source "<input>" 1 2 1 6 1 5 firstDoSpan
        other -> assertFailure ("expected a list of two do blocks, got: " <> show other)
    ParseErr errs -> assertFailure ("expected a parse, got: " <> show errs)
  where
    source = "[do x, do y]"

test_emptyParseErrorClosedBlocksEndAtLastToken :: Assertion
test_emptyParseErrorClosedBlocksEndAtLastToken =
  case parseExpr defaultConfig source of
    ParseOk expr ->
      case peelExprSourceSpan expr of
        EList [ESourceSpan caseSpan (ECase _ []), _] ->
          -- Before the fix, this span ended at the comma (1:12).
          assertSourceSpan source "<input>" 1 2 1 11 1 10 caseSpan
        other -> assertFailure ("expected a list with an empty case expression, got: " <> show other)
    ParseErr errs -> assertFailure ("expected a parse, got: " <> show errs)
  where
    source = "[case x of, 1]"

-- | A CPP macro can put a @;@ token after a pragma, as in
-- @{-# INLINE f #-}; f = 1@. The flat parser must support this form
-- and give the same module as the megaparsec parser.
test_flatSemicolonAfterPragma :: Assertion
test_flatSemicolonAfterPragma =
  mapM_
    (checkFlatModule [])
    [ "module M where\nf :: Int\n{-# INLINE f #-}; f = 1\n",
      "module M where\ng = 2 {-# FOO #-} ; {-# RULES \"r\" g = g #-} ; h = 3\n",
      "module M where\n{-# INLINE f #-} ; ; f = 1\n",
      "module M where\ninstance C T where\n  {-# INLINE f #-}; f = x\n  g = y\n",
      "module M where\ninstance C T where {-# INLINE f #-}; f = x\n",
      "module M where\nf = x\n  where\n    x = 1\n{-# INLINE g #-}; g = 2\n",
      "module M where\nf = do\n  x\n  {-# SCC \"s\" #-}; y\n",
      "{-# INLINE f #-}; f = 1\n",
      "{-# INLINE f #-}; f = 1; {-# INLINE g #-}; g = 2\n",
      "{-# LANGUAGE CPP #-} {-# INLINE f #-} ; ; {-# INLINE g #-} ; f = 1\n",
      "{-# LANGUAGE CPP #-}\n; f = 1\n; g = 2\n",
      "{-# FOO #-} import A\n            ; f = 1\n",
      "{-# FOO #-} import A; {-# INLINE f #-}; f = 1\n",
      "{-# INLINE f #-};\n",
      "; import A; import B\n; f = 1\n",
      "; f = 1\n",
      ";\n",
      -- The next line gets a virtual semicolon after the semicolon.
      "f = do\n  case x of\n    A -> y {-# FOO #-} ;\n  z\n",
      "class C a where\n  f :: a {-# FOO #-} ;\n  g :: a\nh = 1\n"
    ]

-- | The flat parser must give the same result as the megaparsec parser for a
-- pragma in a position where only few programs have one.
test_flatRarePragmas :: Assertion
test_flatRarePragmas = do
  mapM_
    (checkFlatModule [LambdaCase, MultiWayIf, OrPatterns, TupleSections])
    [ -- A pragma after @if@.
      "f = if {-# SCC \"s\" #-} a then b else c\n",
      "f = if {-# FOO #-} a then b else c\n",
      "f = if {-# FOO #-} { | a -> b | c -> d }\n",
      "f = do\n  if a then do\n    if {-# FOO #-} b\n    then c\n    else d\n  else e\n",
      -- A pragma after a different pending pragma.
      "f = {-# INLINE f #-} {-# SCC \"s\" #-} a\n",
      "f = {-# SCC \"s\" #-} {-# FOO #-} {-# SCC \"t\" #-} a\n",
      "data T = T {-# FOO #-} {-# UNPACK #-} !Int\n",
      "instance {-# WARNING \"w\" #-} {-# OVERLAPPING #-} C T\n",
      "instance {-# OVERLAPPING #-} {-# WARNING \"w\" #-} C T\n",
      "deriving instance {-# WARNING \"w\" #-} {-# OVERLAPPING #-} C T\n",
      "import {-# FOO #-} {-# SOURCE #-} A\n",
      "module M ({-# FOO #-} {-# WARNING \"w\" #-} f) where\n",
      -- A semicolon after a pragma that does not separate items.
      "f (A {-# FOO #-} ; B) = 1\n",
      "f = if a {-# FOO #-} ; then b {-# FOO #-} ; else c\n",
      -- A pragma without the form that comes after it.
      "f = ({-# SCC \"s\" #-} , 2)\n",
      -- A pragma at the end of a block.
      "f = do x {-# FOO #-}\ng = 1\n",
      "f = [case x of A -> do y {-# FOO #-} {-# BAR #-}, z]\n",
      "class C a where\n  {-# FOO #-} f = g\n",
      "f = a\n  where\n    x = 1\n    {-# FOO #-} y = 2\n",
      -- A pragma after a backslash.
      "f = \\ {-# FOO #-} case { A -> b }\n",
      "f = \\ {-# FOO #-} cases { A -> b }\n"
    ]
  mapM_
    checkFlatFails
    [ "f = if {-# FOO #-} | a -> b\n",
      "f = \\ {-# FOO #-} case A -> b\n",
      "f = \\ {-# FOO #-} cases A -> b\n",
      -- The parse-error rule does not close a block before a bracket.
      "f = a where [| b |]\n",
      "f = a\n  where\n   [| b |]\n",
      -- A pragma that is a token for GHC, without a separator.
      "class C a where\n  {-# INLINE f #-} f = g\n",
      "f = a\n  where\n    x = 1\n    {-# INLINE y #-} y = 2\n",
      "{-# INLINE f #-} f = 1\n",
      "f = 1\n{-# INLINE f #-} {-# INLINE g #-}\ng = 1\n",
      "f = 1 {-# INLINE f #-}\n",
      "f = 1 {-# INLINE f #-}\ng = 1\n",
      "f = 1; {-# INLINE f #-} g = 1\n",
      "module M where { f = 1 {-# INLINE f #-} }\n",
      "import A {-# INLINE f #-}\n",
      "f = do\n  a {-# INLINE f #-}\ng = 1\n",
      -- An import after such a pragma.
      "{-# INLINE f #-}; import A\n                ; f = 1\n",
      "{-# INLINE f #-}; {-# INLINE g #-} import A; f = 1\n",
      "{-# INLINE f #-} import A\n",
      "module M where { import B; {-# INLINE f #-} import A }\n",
      -- A part of a declaration is not a splice.
      "data T = A (f . 1.5)\n",
      "f = do { a } b\n",
      "infixl 5 + x = 1\n"
    ]
  where
    checkFlatFails input = do
      let config = defaultConfig {parserExtensions = [LambdaCase, MultiWayIf, TemplateHaskell]}
      assertBool ("expected an error for " <> show input) (not (null (fst (parseModule config input))))
      assertBool ("expected an error of the flat parser for " <> show input) (not (null (fst (flatParseModule config input))))

-- | A multi-way @if@ in braces can be in the block of a @do@ after @then@ or
-- @else@. It must not change the end of the block.
test_flatBracedMultiWayIf :: Assertion
test_flatBracedMultiWayIf =
  mapM_
    (checkFlatModule [MultiWayIf])
    [ "f = if a then do if { | p -> q | r -> s } else e\n",
      "f = do\n  if a then do\n    if { | p -> q }\n    x\n  else do\n    y\n  z\n",
      "f = do\n  if a then do\n    if { | p -> q }\n    else do\n    y\n",
      "f = do\n  if a then do\n    y <- if { | p -> q }\n    if b\n    then c\n    else d\n  else e\n",
      "f = if a then b else do\n  if { | p -> if c then d else e }\n  if g\n  then h\n  else i\n"
    ]

-- | No step from the lexer to the pretty printer computes the power of the
-- exponent. The power of these literals does not fit in the memory.
test_floatLargeExponents :: Assertion
test_floatLargeExponents =
  mapM_
    check
    [ "1e99999999999",
      "1e-99999999999",
      "1.5E+99999999999",
      "0e-99999999999",
      "1_0.0_1e-9999_9999999",
      "0x1p99999999999",
      "0x1.8P-99999999999",
      "1e-99999999999#",
      "0x1p99999999999##"
    ]
  where
    extensions = [HexFloatLiterals, MagicHash, NumericUnderscores]
    config = defaultConfig {parserExtensions = extensions}
    check literal = do
      let input = "x = " <> literal <> "\nf " <> literal <> " = " <> literal <> "\n"
          modu = stripSourceSpans (snd (parseModule config input))
          rendered = renderPretty modu
      checkFlatModule extensions input
      evaluate (rnf modu)
      assertBool ("expected " <> show literal <> " in " <> show rendered) (literal `T.isInfixOf` rendered)
      assertEqual "module from the pretty printer" ([], modu) (stripSourceSpans <$> parseModule config rendered)
      assertBool "expected a short shorthand text" (length (show (shorthand modu)) < 1000)

-- | The number 1/3 has no significand and exponent.
test_floatValueRational :: Assertion
test_floatValueRational = do
  assertEqual "the number" (1 / 3) (floatValueToRational third)
  assertEqual "the negative number" (negate (1 / 3)) (floatValueToRational (negateFloatValue third))
  assertEqual "the same number" (FloatValue 15 (-1) FloatBase10) (FloatRational (3 / 2))
  assertBool "a different number" (FloatValue 333 (-3) FloatBase10 /= third)
  assertEqual "shorthand" "EFloat 1%3 TFractional" (show (shorthand (EFloat third TFractional "1/3")))
  assertReadRoundTrip "float value read/show" [third, negateFloatValue third, FloatValue 15 (-2) FloatBase10]
  where
    third = FloatRational (1 / 3)

test_floatValueLargeComparison :: Assertion
test_floatValueLargeComparison = do
  assertEqual "the same decimal number" (FloatValue 1 large FloatBase10) (FloatValue 100 (large - 2) FloatBase10)
  assertEqual "the same hexadecimal number" (FloatValue 1 (-large) FloatBase2) (FloatValue 16 (-large - 4) FloatBase2)
  assertEqual "zero" (FloatValue 0 large FloatBase2) (FloatValue 0 (-large) FloatBase10)
  assertEqual "the number zero" 0 (floatValueToRational (FloatValue 0 large FloatBase10))
  assertBool "a rational number and a small number" (FloatRational (1 / 3) /= FloatValue 1 (-large) FloatBase10)
  assertBool "different exponents" (FloatValue 1 large FloatBase10 /= FloatValue 1 (large - 1) FloatBase10)
  assertBool "different bases" (FloatValue 1 large FloatBase10 /= FloatValue 1 large FloatBase2)
  assertBool "different signs" (FloatValue 1 large FloatBase10 /= negateFloatValue (FloatValue 10 (large - 1) FloatBase10))
  where
    large = 99999999999

-- | The numbers are small and have many factors of 2 and 5. Thus equal
-- numbers with different fields are frequent.
prop_floatValueEquality :: Property
prop_floatValueEquality =
  QC.forAll ((,) <$> genValue <*> genValue) $ \(x, y) ->
    let same = floatValueToRational x == floatValueToRational y
     in QC.checkCoverage $
          QC.cover 2 (same && show x /= show y) "equal, different fields" $
            (x == y, map (== EQ) [compare x y, compare y x]) QC.=== (same, [same, same])
  where
    genValue = do
      twos <- QC.chooseInt (0, 3)
      fives <- QC.chooseInt (0, 3)
      factor <- QC.elements [-1, 0, 1, 1, 1, 3]
      let mantissa = factor * 2 ^ twos * 5 ^ fives
      QC.oneof
        [ FloatValue mantissa
            <$> QC.chooseInteger (-3, 3)
            <*> QC.elements [FloatBase2, FloatBase10],
          FloatRational . (fromInteger mantissa /) <$> QC.elements [1, 2, 3, 5, 10, 12]
        ]

-- | A token after a complete import is an error at the token. The parser then
-- continues at the next import. Before the fix, the token started the
-- declarations, and each later import gave an error.
test_flatTokenAfterImport :: Assertion
test_flatTokenAfterImport =
  mapM_
    checkFlatRecovery
    [ ("import A as B C\nimport D\nf = 1\n", [(1, 15)], ["A", "D"], 1),
      -- The tokens after the import can be the start of a declaration.
      ("import A B (c))\nimport D\nf = 1\n", [(1, 10)], ["A", "D"], 1),
      ("{-# LANGUAGE TemplateHaskell #-}\nimport A B (c)\nimport D\nf = 1\n", [(2, 10)], ["A", "D"], 1),
      -- The tokens after the import can be a full declaration or an import.
      ("import A f = 1\nimport D\n", [(1, 10)], ["A", "D"], 0),
      ("import A import B\nimport D\n", [(1, 10)], ["A", "D"], 0),
      ("import A\n  import B\nimport D\n", [(2, 3)], ["A", "D"], 0),
      ("import A )\nimport D\n", [(1, 10)], ["A", "D"], 0),
      ("import A\n)\nimport D\n", [(2, 1)], ["A", "D"], 0),
      ("import A B; import D; f = 1", [(1, 10)], ["A", "D"], 1),
      ("import; import D; f = 1", [(1, 7)], ["D"], 1),
      ("{import A B; import D; f = 1}", [(1, 11)], ["A", "D"], 1),
      ("import A B\nimport C D\nimport E\nf = )\ng = 1\n", [(1, 10), (2, 10), (4, 5)], ["A", "C", "E"], 1)
    ]

-- | An item that is not an import and not a declaration does not end the
-- imports.
test_flatWrongItemInImports :: Assertion
test_flatWrongItemInImports =
  mapM_
    checkFlatRecovery
    [ ("import A\nimprt B\nimport C\nimport D\nf = 1\n", [(2, 7)], ["A", "C", "D"], 1),
      ("A\nimport B\nx\nimport C\nimport D\n", [(1, 1), (3, 1)], ["B", "C", "D"], 0),
      ("{import A; imprt B; import C; import D; f = 1}", [(1, 19)], ["A", "C", "D"], 1)
    ]

-- | A line to the left of the block of the module ends the block. The parser
-- must not continue at a later token that is at the indentation of the block
-- but in a different item.
test_flatLineLeftOfModule :: Assertion
test_flatLineLeftOfModule =
  mapM_
    checkFlatRecovery
    [ (" import A\nimport B\nf = x\n where\n x = 1\n", [(2, 1)], ["A"], 0),
      ("  f = 1\ng = do\n  x )\n  y )\n", [(2, 1)], [], 1)
    ]

-- | A declaration ends the imports. The imports together after it have the
-- same cause, thus they give one error.
test_flatImportsAfterDeclaration :: Assertion
test_flatImportsAfterDeclaration =
  mapM_
    checkFlatRecovery
    [ ("import A\nf = 1\nimport B\nimport C\ng = 2\n", [(3, 1)], ["A"], 2),
      ("f = 1\nimport B\nimport C\ng = 2\nimport D\nimport E\n", [(2, 1), (5, 1)], [], 2),
      ("{f = 1; import B; import C; g = 2}", [(1, 9)], [], 2)
    ]

-- | The errors of 'flatParseModuleImports' are the errors of
-- 'flatParseModule' in the imports.
test_flatImportErrors :: Assertion
test_flatImportErrors =
  mapM_
    check
    [ "import A as B C\nimport D\nf = 1\n",
      "import A )\nimport D\nf = 1\n",
      "import A B\nimport\nimport D\nf = 1\n",
      "import A (b,\nf = 1\n",
      "import A B; import; import D; f = 1\n",
      "import A (\n)\nimport D\nf = 1\n",
      "import A (b\n, c)\nimport D\nf = 1\n",
      "  import A (\n b)\n"
    ]
  where
    check input = do
      let errs = fst (flatParseModule defaultConfig input)
      assertBool ("expected an error of " <> show input) (not (null errs))
      case flatParseModuleImports defaultConfig input of
        ParseErr importErrs -> assertEqual ("import errors of " <> show input) errs importErrs
        ParseOk imports -> assertFailure ("expected errors in the imports of " <> show input <> ", got: " <> show imports)

-- | The span of a module without a header starts at the first token after the
-- file-header pragmas. If there is no such token, it starts at the last pragma.
test_moduleSpanAfterPragmas :: Assertion
test_moduleSpanAfterPragmas =
  mapM_
    check
    [ (pragmas <> "\nf = 1\n", (4, 1)),
      (pragmas <> "import A\n", (3, 1)),
      (pragmas <> ";f = 1\n", (3, 1)),
      (pragmas <> "{ f = 1 }\n", (3, 1)),
      (pragmas <> "{-# INLINE f #-}\nf = 1\n", (3, 1)),
      (pragmas <> "module M where\nf = 1\n", (3, 1)),
      (pragmas, (2, 1))
    ]
  where
    pragmas = "{-# LANGUAGE CPP #-}\n{-# LANGUAGE GADTs #-}\n"
    check (input, expected) = do
      assertEqual ("main parser: " <> show input) ([], expected) (moduleStart input <$> parseModule defaultConfig input)
      assertEqual ("flat parser: " <> show input) ([], expected) (moduleStart input <$> flatParseModule defaultConfig input)
    moduleStart input = spanStart input . moduleSourceSpan

-- | The flat parser must give errors at these lines and columns only. The
-- module must have these imports and this count of declarations. The
-- megaparsec parser must also give an error, but its errors are not examined.
checkFlatRecovery :: (Text, [(Int, Int)], [Text], Int) -> Assertion
checkFlatRecovery (input, expectedErrs, expectedImports, expectedDecls) = do
  let (errs, modu) = flatParseModule defaultConfig input
      positions = [spanStart input sp | (sp, _) <- errs]
  assertEqual ("errors of " <> show input <> ": " <> show errs) expectedErrs positions
  assertEqual ("imports of " <> show input) expectedImports (map importDeclModule (moduleImports modu))
  assertEqual ("declarations of " <> show input) expectedDecls (length (moduleDecls modu))
  assertBool ("expected an error of the megaparsec parser for " <> show input) (not (null (fst (parseModule defaultConfig input))))

-- | The two parsers must parse the module without an error, and must give
-- the same module.
checkFlatModule :: [Extension] -> Text -> Assertion
checkFlatModule extensions input = do
  let config = defaultConfig {parserExtensions = extensions}
      flat = flatParseModule config input
      expected = parseModule config input
  assertBool ("expected a parse of " <> show input <> ", got: " <> show (fst expected)) (null (fst expected))
  assertEqual ("module of " <> show input) (snd expected) (snd flat)
  assertEqual ("errors of " <> show input) [] (fst flat)
  case flatParseModuleImports config input of
    ParseOk imports ->
      assertEqual ("imports of " <> show input) (moduleHead (snd expected), moduleImports (snd expected)) imports
    ParseErr errs -> assertFailure ("expected the imports of " <> show input <> ", got: " <> show errs)

-- | A bracket does not stop the layout rule. A line in the bracket that is not
-- to the right of the block around it gives a virtual @;@ or @}@. Each case
-- runs GHC, the megaparsec parser, and the flat parser.
test_layoutInBrackets :: Assertion
test_layoutInBrackets = do
  mapM_
    (check False exts)
    [ -- The closing bracket is at the indentation of the module.
      "x = (1\n)\n",
      "x = [1\n]\n",
      "x = (# 1\n#)\n",
      "x = [| 1\n|]\n",
      "x = [d| f = 1\n|]\n",
      "x = $(a\n)\n",
      "x = (do\n  a\n)\n",
      "x = (case y of\n)\n",
      "x = R {a = 1} (\n)\n",
      "f (a\n) = 1\n",
      "f :: (Int\n) -> Int\n",
      "data T = A (Int\n)\n",
      "class (A a\n) => B a\n",
      "import A (b\n)\n",
      -- A different token is at the indentation.
      "x = [1\n, 2]\n",
      "x = (\n1)\n",
      "x = (1\n{-# FOO #-}\n )\n",
      -- The block is not the block of the module.
      "f = do\n  a (b\n  )\n",
      "f = do\n  a (b\n )\n",
      "f = do\n  let x = (1\n      )\n  a\n",
      "f = case a of\n  b -> (c\n  )\n",
      -- A multi-way if has no virtual @;@.
      "x = if | a -> (1\n      )\n       | b -> 2\n",
      -- A new block in the bracket must be to the right of the outer block.
      "f = do\n  a (do\n  b)\n",
      "x = [d| f y = case y of\n   A -> 1 |]\n",
      -- A brace that opens a block is to the left of the outer block.
      "f = do\n  a (do\n {b})\n"
    ]
  mapM_
    (check True exts)
    [ "x = (1\n )\n",
      "f = do\n  a (b\n   )\n",
      "x = (do\n  a\n  )\n",
      "x = (do\n  a\n )\n",
      "x = (case y of\n )\n",
      "x = [d|\n  f = 1\n |]\n",
      "x = if | a -> (1\n       )\n       | b -> 2\n",
      -- Explicit braces stop the layout rule.
      "x = R {a = 1\n}\n",
      "x = R {a = (1\n)\n}\n",
      "module M where {\nx = (1\n) }\n",
      -- There is no block around the export list.
      "module M (a\n) where\n",
      -- An @if@ and an or-pattern can have a virtual @;@.
      "x = (if a\nthen b\nelse c)\n",
      "f x = case x of\n  (A\n  B) -> 1\n",
      "f x = case x of\n  ((A, C)\n  a@B) -> 1\n",
      -- The layout rule does not look at the token after @if@ or at the brace
      -- after a layout keyword.
      "x = (if\na then b else c)\n",
      "f = do\n  a (if\n b then c else d)\n  e\n",
      "x = if\na then b else c\n",
      "x = (let\n{y = 1} in y)\n",
      "x = do\n{ y }\n"
    ]
  -- The inner block and the outer block have the same indentation.
  mapM_
    (check True (NondecreasingIndentation : exts))
    [ "f = do\n  a (do\n  b\n  )\n",
      "f = do\n  a (do\n  b\n  , c)\n",
      "x = [do\na\n]\n"
    ]
  where
    exts = applyImpliedExtensions [DoAndIfThenElse, LambdaCase, MultiWayIf, OrPatterns, TemplateHaskell, TraditionalRecordSyntax, UnboxedTuples]
    check = checkLayoutWithGhc

-- | A pragma that is a token for GHC opens the block of a module without a
-- header. To GHC, the file-header pragmas and the unknown pragmas are comments,
-- thus the block opens at the token after them.
test_moduleBlockAtPragma :: Assertion
test_moduleBlockAtPragma = do
  mapM_
    (check True)
    [ -- The next lines are to the left of the @;@, but not of the pragma.
      "{-# INLINE (|.) #-}; (|.\n  ) :: Int -> Int -> Int; (|.) a b = a + b\n",
      "{-# INLINE f #-}; f = 1\ng = 2\n",
      "{-# INLINE f #-}\nf = 1\n",
      "{-# INLINE f #-} ; f = a\n b\n",
      "  {-# INLINE f #-}; f = 1\n  g = 2\n",
      "{-# INLINE f #-}\n",
      "{-# inline f #-}; f = 1\ng = 2\n",
      "{-# RULES #-}; f = 1\ng = 2\n",
      -- The parser has no type for these pragmas, but GHC knows them.
      "{-# SPECIALISE f :: Int -> Int #-}; f = 1\ng = 2\n",
      "{-# ANN f 1 #-}; f = 1\ng = 2\n",
      "{-# COMPLETE A #-}; f = 1\ng = 2\n",
      "{-# OPAQUE f #-}; f = 1\ng = 2\n",
      -- A pragma that is a comment does not open the block.
      "{-# LANGUAGE CPP #-}\n  f = 1\n  g = 2\n",
      "{-# OPTIONS_GHC -Wall #-}\n  f = 1\n  g = 2\n",
      "{-# OPTIONS_HADDOCK hide #-}\n  f = 1\n  g = 2\n",
      "{-# FOO #-}\n  f = 1\n  g = 2\n",
      "{-# FOO #-} f = 1\n",
      "{-# FOO #-}; f = 1\n           g = 2\n",
      "{-# LANGUAGE CPP #-}\n{-# FOO #-}\n  {-# INLINE f #-}; f = 1\n  g = 2\n",
      "{-# LANGUAGE CPP #-} {-# INLINE f #-}; f = 1\n                     g = 2\n",
      "{-# FOO #-} { f = 1\n}\n",
      "{-# FOO #-}\n  import A\n  f = 1\n",
      -- A pragma before the @module@ keyword.
      "{-# LANGUAGE CPP #-}\nmodule M where\nf = 1\n",
      "{-# OPTIONS_GHC -Wall #-} module M where\nf = 1\n",
      "{-# FOO #-} module M where\nf = 1\n",
      "  {-# FOO #-}\nmodule M where\n  f = 1\n  g = 2\n",
      -- After @where@, each pragma opens the block.
      "module M where {-# INLINE f #-}; f = 1\n               g = 2\n"
    ]
  mapM_
    (check False)
    [ -- The second line is to the left of the block.
      "  {-# INLINE f #-}; f = 1\ng = 2\n",
      "{-# FOO #-}; f = 1\ng = 2\n",
      "{-# LANGUAGE CPP #-}; f = 1\ng = 2\n",
      "{-# OPTIONS_GHC -Wall #-}; f = 1\ng = 2\n",
      "{-# LANGUAGE CPP #-} {-# INLINE f #-}; f = 1\ng = 2\n",
      -- The block is open, thus no header and no brace can come next.
      "{-# INLINE f #-}\nmodule M where\nf = 1\n",
      "{-# ANN module 1 #-}\nmodule M where\nf = 1\n",
      "{-# LANGUAGE CPP #-}\n{-# INLINE f #-}\nmodule M where\nf = 1\n",
      "{-# INLINE f #-} { f = 1 }\n"
    ]
  where
    check valid = checkLayoutWithGhc valid []

-- | GHC reads @{-#-}@ as a full block comment. The next @#-}@ is not a part
-- of it.
test_pragmaWithoutKeyword :: Assertion
test_pragmaWithoutKeyword = do
  mapM_
    (uncurry checkDeclCountWithGhc)
    [ (2, "d=1{-#-}\ne=2{-#-}"),
      (3, "d=1{-#-}\ne=2\nf=3"),
      (1, "newtype T=M{{-#-}($)::Int}"),
      (1, "{-#-}module M where\nf=1{-#-}"),
      (2, "f=1\n{-#-}g=2\n")
    ]
  -- A comment before a @LANGUAGE@ pragma does not hide the extension.
  mapM_
    (\readSettings -> assertEqual "header" [EnableExtension LambdaCase] (readSettings "{-#-}{-#LANGUAGE LambdaCase#-}"))
    [readModuleHeaderExtensions, flatReadModuleHeaderExtensions]

-- | GHC reads a pragma with an unknown keyword as a block comment. Block
-- comments nest, and @-}@ closes them.
test_unknownPragmaNests :: Assertion
test_unknownPragmaNests = do
  mapM_
    (uncurry checkDeclCountWithGhc)
    [ (1, "x=1{-#{-#-} foo -}"),
      (1, "f=1{-#{-#-}\n0-}"),
      (2, "f=1{-# FOO -}\ng=2{-# FOO #-}\n"),
      (2, "f=1\n{-# FOO {- #-} -}g=2\n")
    ]
  mapM_
    (checkLayoutWithGhc False [])
    ["f=1{-# FOO {- #-}\n", "f=1{-# FOO\n"]

-- | A pragma that is a comment to GHC can come before or after an item of a
-- block, on the same line. The items after it stay in the block.
test_commentPragmaInBlock :: Assertion
test_commentPragmaInBlock =
  mapM_
    (uncurry checkDeclCountWithGhc)
    [ (2, "f=c where\n  c=1{-#-}\n  d=2\ng=1"),
      (2, "f=c where\n  c=1\n  {-#-}d=2\ng=1"),
      (2, "f=c where\n  {-# FOO #-} {-#-} c=1; {-# FOO #-}; d=2\ng=1"),
      (2, "f=c where\n  c=1\n  {-# INLINE d #-}{-#-}\n  d=2{-#-}\ng=1"),
      (1, "f=let {-#-}y=1in y"),
      (1, "f=let y=1{-#-}\n      z=2 in y"),
      (2, "class C a where\n  f::a{-#-}\n  {-#-}g::a\nh=1"),
      (2, "instance C T where\n  f=1{-#-}\n  {-#-}g=2\nh=1")
    ]

-- | A @LINE@ pragma does not change the column. GHC applies the layout rule at
-- the start of a @COLUMN@ pragma, and not at the token after it.
test_positionPragmaKeepsLayout :: Assertion
test_positionPragmaKeepsLayout = do
  mapM_
    (uncurry checkDeclCountWithGhc)
    [ (1, "t={-#LINE 3 \"\"#-}M"),
      (1, "x=(1,{-#LINE 3 \"\"#-}2)"),
      (1, "f=let y=1in{-#LINE 3 \"\"#-}y"),
      (1, "f=let{-#LINE 3 \"\"#-}y=1\n                    z=2 in y"),
      (2, "g=1\n{-#LINE 3 \"\"#-}\nf=d"),
      (2, "g=1\n{-#COLUMN 7#-}f=d"),
      (2, "f::a\n{-#COLUMN 7#-}f=d"),
      (2, "g=1\n{-#COLUMN 7#-}{-c-}f=d"),
      (2, "g=1\n{-#COLUMN 7#-}\n  f=d"),
      (2, "g=1\n{-#COLUMN 7#-}-1=d"),
      (1, "g=1{-#COLUMN 1#-}+d"),
      (1, "  f=let y{-#COLUMN 1#-}=1in y"),
      (1, "  f=if a then do b{-#COLUMN 1#-}else c"),
      (2, "f=do {-# FOO\n#-}a{-#COLUMN 40#-}\n     b\ng=1"),
      (1, "g=do{-#COLUMN 1#-}a\n    b"),
      (2, "module M where\n{-#COLUMN 7#-}f=d\ng=1")
    ]
  mapM_
    (checkLayoutWithGhc False [])
    [ "g=1\n{-#LINE 3 \"\"#-}f=d",
      -- The block of the module opens at the changed column.
      "{-#COLUMN 7#-}f=d\ng=1"
    ]

-- | Make sure that GHC and the two parsers accept the input, and that the
-- module has the given count of declarations. The count does not include
-- pragmas.
checkDeclCountWithGhc :: Int -> Text -> Assertion
checkDeclCountWithGhc count input = do
  checkLayoutWithGhc True [TraditionalRecordSyntax] input
  checkFlatModule [TraditionalRecordSyntax] input
  assertEqual ("declarations of " <> show input) count (length (filter (not . isPragma) (moduleDecls (snd (parseModule defaultConfig {parserExtensions = [TraditionalRecordSyntax]} input)))))
  where
    isPragma decl =
      case decl of
        DeclSourceSpan _ inner -> isPragma inner
        DeclPragma _ -> True
        _ -> False

-- | Make sure that GHC and the two parsers accept the input, or that they all
-- reject it.
checkLayoutWithGhc :: Bool -> [Extension] -> Text -> Assertion
checkLayoutWithGhc valid extensions input = do
  let config = defaultConfig {parserExtensions = extensions}
      ghc = parseWithGhcWithExtensions "test" (mapMaybe toGhcExtension extensions) input
  assertEqual ("GHC accepts " <> show input) valid (either (const False) (const True) ghc)
  -- This function also makes sure that the two parsers agree.
  assertEqual ("the parsers accept " <> show input) valid (null (fst (parseModule config input)))

-- | An or-pattern needs no parentheses in a case alternative. Each case runs
-- GHC, the megaparsec parser, and the flat parser.
test_orPatternsWithoutParens :: Assertion
test_orPatternsWithoutParens = do
  mapM_
    (check True)
    [ "f x = case x of { A; B -> 1 }\n",
      "f x = case x of { ; A; B -> 1; ; C; D -> 2; }\n",
      "f x = case x of\n  A\n  B -> 1\n  C -> 2\n",
      "f x = case x of\n  A; B\n  C -> 1\n  D -> case x of\n    E\n    F -> 1\n  G -> 2\n",
      "f x = case x of\n  A {-# FOO #-}\n  B -> 1\n",
      "f x = case x of { (A; B); C -> 1 }\n",
      "f x = case x of { a : b; [] -> 1 }\n",
      "f x = case x of { -1; 2 -> 1 }\n",
      "f x = case x of { !A; ~B -> 1 }\n",
      "f x = case x of { (+); (:+) -> 1 }\n",
      "f x = case x of { (A :: T); B -> 1 }\n",
      "f = \\case { A; B -> 1 }\n",
      "f = \\case\n  A 1\n  B -> 1\n",
      "f = \\cases { (A; B) C -> 1 }\n",
      "f = proc x -> case x of { A; B -> f -< x }\n",
      "f = (case x of A; B -> 1)\n",
      "f = [p| (A; B) |]\n",
      -- In parentheses, with a virtual @;@.
      "f x = case x of\n  (1\n  2) -> 1\n",
      "f x = case x of\n  (A 1 b\n  B (C 2)\n  C) -> 1\n"
    ]
  mapM_
    (check False)
    [ "f x = case x of { A; ; B -> 1 }\n",
      "f x = case x of { A; -> 1 }\n",
      "f x = case x of { A; B }\n",
      "f x = case x of { A; B :: T -> 1 }\n",
      "f = \\cases { A; B -> 1 }\n",
      "f = \\ A; B -> 1\n",
      "f = [p| A; B |]\n",
      "f [A; B] = 1\n",
      "f (A; B, C) = 1\n"
    ]
  where
    check valid = checkLayoutWithGhc valid (applyImpliedExtensions [Arrows, BangPatterns, KindSignatures, LambdaCase, OrPatterns, ScopedTypeVariables, TemplateHaskell])

-- | After an error in an import or a declaration, the flat parser continues at
-- the next top-level item. Each case has the input, the errors, the count of
-- the imports, and the count of the declarations.
test_flatRecovery :: Assertion
test_flatRecovery =
  mapM_
    check
    [ -- The layout rule ends the item.
      ("x =\ny =\nz = 1", [(1, 3, end), (2, 3, end)], 0, 1),
      ("x =", [(1, 3, end)], 0, 0),
      -- The parser does not continue in the block of the broken item.
      ("f = do\n  a\n  b )\n  c\n  d\ng = 1", [(3, 5, "unexpected ')'")], 0, 2),
      ("f = case x of\n  A => 1\n  B -> 2\n  where\n    y = 1\ng = 1\nh = )", [(2, 5, "unexpected '=>'"), (7, 5, "unexpected ')'")], 0, 1),
      -- A token at the indentation that cannot start an item.
      ("f = [ = 1\n  , 2\n]\ng = 1", [(1, 7, "unexpected '='")], 0, 1),
      -- An item before an unexpected token stays.
      ("f = 1 )\ng = 1", [(1, 7, "unexpected ')'")], 0, 2),
      -- A missing bracket does not hide the next item.
      ("f = (1 +\ng = 1\nh = 2", [(1, 8, end)], 0, 2),
      ("f = [1,\ng ] )\nh = 1", [(1, 7, end), (2, 3, "unexpected ']'")], 0, 1),
      -- The parser goes back from the token of the error.
      ("(a, b) = foo (1 + ]\ng = 1", [(1, 19, "unexpected ']'")], 0, 1),
      -- The parser reads @g@ two times, but it gives each error one time.
      ("f = R { a = 1,\ng } )\nh = 1", [(2, 5, "unexpected ')'")], 0, 2),
      (")\ng = 1", [(1, 1, "unexpected ')'")], 0, 1),
      -- A pragma is the start of an item.
      ("f = )\n{-# INLINE g #-}\ng = 1", [(1, 5, "unexpected ')'")], 0, 2),
      ("import A (\nimport B\nimport 1\nimport C\nf = )\ng = 1", [(1, 10, end), (3, 8, "unexpected '1'"), (5, 5, "unexpected ')'")], 2, 1),
      -- The import is after a declaration.
      ("f = 1\nimport A\ng = 1", [(2, 1, "unexpected 'import'")], 0, 2),
      -- Explicit braces.
      ("{ import qualified; import qualified; x = 1 }", [(1, 19, "unexpected ';'"), (1, 37, "unexpected ';'")], 0, 1),
      ("{ f = do { a; b ) ; c }; g = 1; h = = ; i = 3 }", [(1, 17, "unexpected ')'"), (1, 37, "unexpected '='")], 0, 2),
      ("{ f = ( }", [(1, 9, "unexpected '}'")], 0, 0),
      ("{ f = 1", [(1, 7, end)], 0, 1),
      ("{", [(1, 1, end)], 0, 0),
      ("{ f = 1 } g = 2", [(1, 11, "unexpected 'g'")], 0, 1),
      -- The missing brace is not a second error.
      ("{ f = R { a = ; g = 1 }", [(1, 15, "unexpected ';'")], 0, 0),
      -- An error in the module header stops the parser.
      ("module m where\nf = 1", [(1, 8, "unexpected 'm'")], 0, 0)
    ]
  where
    end = "unexpected end of input"
    check :: (T.Text, [(Int, Int, T.Text)], Int, Int) -> Assertion
    check (input, expectedErrs, importCount, declCount) = do
      let (errs, modu) = flatParseModule defaultConfig input
      assertEqual ("errors of " <> show input) expectedErrs [(line, col, T.takeWhile (/= '\n') message) | (sp, message) <- errs, let (line, col) = spanStart input sp]
      assertEqual ("count of the imports of " <> show input) importCount (length (moduleImports modu))
      assertEqual ("count of the declarations of " <> show input) declCount (length (moduleDecls modu))

-- | The expected syntax and the contexts in the errors of the flat parser.
test_flatExpected :: Assertion
test_flatExpected =
  mapM_
    check
    [ -- The name of the syntax.
      ("x =", [["unexpected end of input", "expecting expression", equation]]),
      ("f 1 let = 2", [["unexpected 'let'", "expecting '=' or '|'"]]),
      ("f (let) = 2", [["unexpected 'let'", "expecting pattern"]]),
      ("f :: Int ->\ng :: )", [["unexpected end of input", "expecting type"], ["unexpected ')'", "expecting type"]]),
      ("import where", [["unexpected 'where'", "expecting module name"]]),
      ("module M (f, 1) where", [["unexpected '1'", "expecting ')'"]]),
      ("data T = A | | B", [["unexpected '|'", "expecting constructor", "context: while parsing data declaration"]]),
      ("infixl x +", [["unexpected 'x'", "expecting operator", "context: while parsing fixity declaration"]]),
      ("f = do", [["unexpected end of input", "expecting statement", equation]]),
      -- An item that does not start or does not end.
      (")\nf = 1", [["unexpected ')'", "expecting declaration"]]),
      ("f = 1 )", [["unexpected ')'", "expecting end of declaration"]]),
      ("{ f = 1", [["unexpected end of input", "expecting '}'"]]),
      ("{ f = 1 } g", [["unexpected 'g'", "expecting end of input"]]),
      -- More than one alternative.
      ("f x | = 2", [["unexpected '='", "expecting expression or pattern"]]),
      ("f = [1, 2", [["unexpected end of input", "expecting '..' or ',' or ']'", equation]]),
      -- The contexts, the innermost context first.
      ("f = case", [["unexpected end of input", "expecting expression", "context: while parsing case expression", equation]]),
      ("f = \\x ->", [["unexpected end of input", "expecting expression", "context: while parsing lambda body", equation]]),
      ("f = do { a <- }", [["unexpected '}'", "expecting expression", "context: while parsing '<-' binding", equation]]),
      ("(a, b) = 1 + ]", [["unexpected ']'", "expecting expression", "context: after infix operator", equation]]),
      ("f = (a + b + (c ]))", [["unexpected ']'", "expecting ',' or ')'", "context: after infix operator", equation]]),
      -- The first token of the statement or the field list selects the syntax.
      ("f = do\n  a\n  if b then ] else c", [["unexpected ']'", "expecting expression", equation]]),
      ("f = do\n  let a = 1\n      b = 2 +\n  c", [["unexpected 'c'", "expecting expression", "context: after infix operator", equation, equation]]),
      ("data T = A {a :: Int, 1}", [["unexpected '1'", "expecting '}'", "context: while parsing data declaration"]]),
      ("{-# LANGUAGE TemplateHaskell #-}\nf = (1 + ]", [["unexpected ']'", "expecting expression", "context: after infix operator", equation]]),
      ( "instance C T where\n  f x = if x then else 3",
        [["unexpected 'else'", "expecting expression", equation, "context: while parsing instance declaration"]]
      )
    ]
  where
    equation = "context: while parsing equation right-hand side"
    check :: (T.Text, [[T.Text]]) -> Assertion
    check (input, expected) =
      assertEqual ("errors of " <> show input) expected (map (T.splitOn "\n" . snd) (fst (flatParseModule defaultConfig input)))

-- | A module of correct and broken items, in a layout block or in explicit
-- braces. The flat parser gives one error for each broken item, and it gives
-- the same declarations as for the correct items only.
prop_flatRecovery :: Property
prop_flatRecovery =
  QC.forAll QC.arbitrary $ \braces ->
    QC.forAll (QC.listOf (QC.elements ([(True, item) | item <- good] <> [(False, item) | item <- bad <> (if braces then openBracket else [])]))) $ \items ->
      let (errs, modu) = parseItems braces (map snd items)
          (goodErrs, goodModu) = parseItems braces [item | (True, item) <- items]
       in QC.conjoin
            [ length errs QC.=== length (filter (not . fst) items),
              length goodErrs QC.=== 0,
              show (map shorthand (moduleDecls modu)) QC.=== show (map shorthand (moduleDecls goodModu))
            ]
  where
    parseItems braces items = flatParseModule defaultConfig ((if braces then bracedBlock else layoutBlock) items)
    layoutBlock items = T.unlines ("module M where" : items)
    bracedBlock items = "module M where {\n" <> T.intercalate ";\n" items <> "\n}\n"
    good =
      [ "f x = x + 1",
        "data T = A | B",
        "g = do { a; b }",
        "h y = case y of { A -> 1; B -> 2 }",
        "class C a where { m :: a }"
      ]
    bad =
      [ "f x =",
        "data T = A | | B",
        "g = do { a; b ) ; c }",
        "h y = case y of { A -> 1; B => 2; C -> 3 }",
        "class C a where { m :: ; n :: a }",
        "= 1"
      ]
    -- In a layout block, the parser reads from an open bracket into the next
    -- item. The two items can then have their error at the same token, and
    -- the parser gives only one error for it.
    openBracket = ["k = (1 + ", "k = [1, 2"]

-- | The scan for directives must find the same directives as the lexer for any
-- text, also for text that is not valid Haskell. It can also refuse a text.
-- The pieces are the texts that start, hide or end a directive, a comment, a
-- string or a quote.
prop_directiveStepsAgree :: Property
prop_directiveStepsAgree =
  QC.forAll (QC.elements [[], [TemplateHaskell], [MultilineStrings, MagicHash, OverloadedLabels]]) $ \extensions ->
    QC.forAll (T.concat <$> QC.resize 12 (QC.listOf (QC.elements pieces))) $ \input ->
      let (env, start) = mkInitialLexerState "<input>" extensions input
          states = scanStates env start
       in counterexample (show input) $
            case directiveSteps env start of
              Nothing -> QC.label "refused" True
              Just steps -> changes steps QC.=== changes (zip (start : states) states)
  where
    -- The positions that do not come from the characters of the step.
    changes steps =
      [ position after
      | (before, after) <- steps,
        let consumed = T.take (T.length (lexerInput before) - T.length (lexerInput after)) (lexerInput before),
        position (advanceChars consumed before) /= position after
      ]
    position st = (lexerByteOffset st, lexerLogicalSourceName st, lexerLine st, lexerCol st)
    pieces :: [Text]
    pieces =
      ["\n", "\n", "\n", " ", "\t", "x", "x'", "T", "1", "\955", "\8594", "\\", "\\\"", "\\\n  \\", "\\^", "\"", "\"", "\"\"\"", "'", "''", "'\"'", "'\\''", "'a'"]
        <> ["--", "-", "|", "#", "#-}", "{-", "-}", "{", "[", "[x|", "|]", "(", "!"]
        <> ["#line 7 \"A.hs\"\n", "\n#line 9\n", "\n# 3 \"B.hs\"", "\n#!/bin/sh", "#line", "\n #line 5\n"]
        <> ["{-# LINE 7 \"C.hs\" #-}", "{-# LINE 8 #-}\n", "{-# LINE x #-}", "{-# COLUMN 9 #-}", "{-# INLINE x #-}", "{-# RULES \"r\" x = x #-}", "{-# RULES ", "{-# FOO ", "{-#"]

-- | The header scanner reads the raw source before CPP. It must give the
-- same extension settings as the header reader for any text, also for text
-- that is not valid Haskell.
prop_flatHeaderExtensionsAgree :: Property
prop_flatHeaderExtensionsAgree =
  QC.forAll (T.concat <$> QC.resize 10 (QC.listOf (QC.elements headerPieces))) $ \input ->
    counterexample (show input) $
      flatReadModuleHeaderExtensions input QC.=== readModuleHeaderExtensions input
  where
    headerPieces :: [Text]
    headerPieces =
      [ " ",
        "\n",
        "\t",
        "\xa0",
        "-- comment\n",
        "--| doc\n",
        "---\n",
        "--> x\n",
        "--",
        "--\x2192\n",
        "{- comment -}",
        "{- {- nested -} -}",
        "{-}",
        "{- open",
        "{-# LANGUAGE CPP #-}",
        "{-# language GADTs, NoImplicitPrelude #-}",
        "{-#LANGUAGE Haskell2010#-}",
        "{-# OPTIONS_GHC -XLambdaCase -Wall #-}",
        "{-# OPTIONS -cpp #-}",
        "{-# WARNING \"w\" #-}",
        "{-# DEPRECATED \"d\" #-}",
        "{-# unknown pragma #-}",
        "{-# INLINE f #-}",
        "{-# RULES \"r\" f = f #-}",
        "{-# LINE 5 \"F.hs\" #-}",
        "{-# COLUMN 3 #-}",
        "{-# LINE x #-}",
        "{-# LANGUAGE MagicHash",
        "#!/usr/bin/env runghc\n",
        "#if FOO\n",
        "# 12 \"F.hs\"\n",
        "#line 3\n",
        "#endif\n",
        "module M where\n",
        "x = 1\n",
        "\x3bb",
        "\xfeff"
      ]

-- | The imports parser of the flat parser stops after the imports. An
-- error in the declarations must not change the result.
test_flatImportsSkipDeclarations :: Assertion
test_flatImportsSkipDeclarations =
  mapM_
    check
    [ ("module M (x) where\nimport A\nimport qualified B as C (d)\n", "x = = 1\n"),
      ("module M\n( x\n) where\n\nimport A\n", "x = = 1\n"),
      ("{-# LANGUAGE CPP #-}\nimport A\nimport {-# SOURCE #-} B\n", "x = = 1\n"),
      ("module M where {\nimport A;\nimport B;\n", "x = = 1 }\n"),
      ("module M where\n", "x = = 1\n"),
      ("module M where\n;;;;  ;;\nimport A\n; ; ;\nimport B\n   ; ;;\n", "x = = 1\n"),
      ("module M where\nimport A\n  hiding\n    (b)\nimport B\n", "x = = 1\n")
    ]
  where
    check (prefix, badDecls) = do
      let valid = prefix <> "x = 1\n" <> if "{\n" `T.isInfixOf` prefix then "}\n" else ""
          (errs, expected) = parseModule defaultConfig valid
      assertEqual ("errors of " <> show valid) [] errs
      case flatParseModuleImports defaultConfig (prefix <> badDecls) of
        ParseErr flatErrs -> assertFailure ("expected a parse of " <> show prefix <> ", got: " <> show flatErrs)
        ParseOk actual ->
          assertEqual ("imports of " <> show prefix) (moduleHead expected, moduleImports expected) actual

test_pragmaItemsHavePragmaSpan :: Assertion
test_pragmaItemsHavePragmaSpan =
  case parseDecl defaultConfig source of
    ParseOk (DeclSourceSpan _ (DeclInstance inst)) ->
      case instanceDeclItems inst of
        [InstanceItemSourceSpan pragmaSpan (InstanceItemPragma _), _] ->
          -- Before the fix, this span was the empty span at 2:3.
          assertSourceSpan source "<input>" 2 3 2 19 21 37 pragmaSpan
        other -> assertFailure ("expected a pragma item and a value item, got: " <> show other)
    ParseOk other -> assertFailure ("expected an instance declaration, got: " <> show other)
    ParseErr errs -> assertFailure ("expected a parse, got: " <> show errs)
  where
    source = "instance C T where\n  {-# INLINE f #-}\n  f = x"

test_parsedBindersCarrySourceSpans :: Assertion
test_parsedBindersCarrySourceSpans =
  let source =
        T.unlines
          [ "data T a = MkT { field :: a } | a :*: a",
            "f x = x",
            "(+) x y = x",
            "foreign import ccall \"foo\" c_foo :: ()"
          ]
      (errs, modu) = parseModule defaultConfig source
   in do
        assertBool ("expected no parse errors, got: " <> show errs) (null errs)
        case moduleDecls modu of
          [ DeclSourceSpan _ (DeclData dataDecl),
            DeclSourceSpan _ (DeclValue (FunctionBind valueName _)),
            DeclSourceSpan _ (DeclValue (FunctionBind operatorName _)),
            DeclSourceSpan _ (DeclForeign foreignDecl)
            ] -> do
              assertUnqualifiedNameSpan "type constructor" source "<input>" 1 6 1 7 5 6 (binderHeadName (dataDeclHead dataDecl))
              case dataDeclConstructors dataDecl of
                [ DataConSourceSpan _ (RecordCon _ _ recordCon [FieldDecl {fieldNames = [fieldName]}]),
                  DataConSourceSpan _ (InfixCon _ _ _ infixCon _)
                  ] -> do
                    assertUnqualifiedNameSpan "record constructor" source "<input>" 1 12 1 15 11 14 recordCon
                    assertUnqualifiedNameSpan "record field" source "<input>" 1 18 1 23 17 22 fieldName
                    assertUnqualifiedNameSpan "infix constructor" source "<input>" 1 35 1 38 34 37 infixCon
                other -> assertFailure ("expected record and infix constructors, got: " <> show other)
              assertUnqualifiedNameSpan "value binder" source "<input>" 2 1 2 2 40 41 valueName
              assertUnqualifiedNameSpan "operator binder" source "<input>" 3 2 3 3 49 50 operatorName
              assertUnqualifiedNameSpan "foreign binder" source "<input>" 4 28 4 33 87 92 (foreignName foreignDecl)
          other -> assertFailure ("expected data, value, operator, and foreign declarations, got: " <> show other)

-- | Every top-level declaration form must be wrapped in 'DeclSourceSpan' with a real
-- source span, so that consumers (e.g. haddock comment attachment) can locate
-- declarations by position. Regression test for 'DeclPatSynSig', 'DeclDefault'
-- and 'DeclSplice', which used to be returned unwrapped.
test_everyTopLevelDeclarationCarriesSourceSpan :: Assertion
test_everyTopLevelDeclarationCarriesSourceSpan =
  let source =
        T.unlines
          [ "{-# LANGUAGE PatternSynonyms, RoleAnnotations, StandaloneDeriving #-}",
            "{-# LANGUAGE StandaloneKindSignatures, TemplateHaskell, TypeData #-}",
            "{-# LANGUAGE TypeFamilies #-}",
            "module M where",
            "import Data.Kind (Type)",
            "type T :: Type -> Type",
            "data T a = MkT a",
            "type role T nominal",
            "type data N = Z",
            "newtype I a = I a",
            "type P a = (a, a)",
            "class C a where { m :: a -> a }",
            "instance C Int where { m = id }",
            "deriving instance Show (T Int)",
            "default (Integer, Double)",
            "infixr 5 `seq`",
            "f, g :: Int -> Int",
            "f = id",
            "g = id",
            "foreign import ccall \"puts\" c_puts :: Int -> IO Int",
            "type family F a",
            "data family DF a",
            "type instance F Int = Bool",
            "data instance DF Int = DFInt",
            "{-# INLINE f #-}",
            "{-# RULES \"f/g\" forall x. f (g x) = x #-}",
            "pattern Q :: Int -> T Int",
            "pattern Q x = MkT x",
            "$(pure [])"
          ]
      -- 'DeclSourceSpan' is the wrapper itself and 'DeclImplicitParam' only occurs in
      -- local binding groups, so neither can appear at the top level.
      nonTopLevelConstrs = Set.fromList ["DeclSourceSpan", "DeclImplicitParam"]
      allConstrs =
        Set.fromList (map showConstr (dataTypeConstrs (dataTypeOf (undefined :: Decl))))
          `Set.difference` nonTopLevelConstrs
      (errs, modu) = parseModule defaultConfig source
   in do
        assertBool ("expected no parse errors, got: " <> show errs) (null errs)
        let lacksSpan decl = case decl of
              DeclSourceSpan _ _ -> False
              _ -> True
            unannotated =
              [showConstr (toConstr decl) | decl <- moduleDecls modu, lacksSpan decl]
        assertEqual "declarations without a DeclSourceSpan source span" [] unannotated
        let covered = Set.fromList (map (showConstr . toConstr . peelDeclSourceSpan) (moduleDecls modu))
        assertEqual
          "declaration forms not exercised by this fixture"
          Set.empty
          (allConstrs `Set.difference` covered)

test_emptyCaseLayoutAtEof :: Assertion
test_emptyCaseLayoutAtEof =
  let source = "x = case () of"
      kinds = map lexTokenKind (lexTokens source)
   in assertEqual
        "token kinds"
        [ TkVarId "x",
          TkReservedEquals,
          TkKeywordCase,
          TkSpecialLParen,
          TkSpecialRParen,
          TkKeywordOf,
          TkSpecialLBrace,
          TkSpecialRBrace,
          TkEOF
        ]
        kinds

test_commentsIgnoredInModuleHeaders :: Assertion
test_commentsIgnoredInModuleHeaders =
  let source =
        T.unlines
          [ "{-# LANGUAGE OverloadedLabels #-}",
            "-- comment between pragma and module header",
            "module Test where",
            "x = #foo"
          ]
      (errs, modu) = parseModule defaultConfig source
   in do
        assertBool ("expected no parse errors, got: " <> show errs) (null errs)
        assertEqual "expected one declaration" 1 (length (moduleDecls modu))

test_commentsIgnoredByLayout :: Assertion
test_commentsIgnoredByLayout =
  let source =
        T.unlines
          [ "module Test where",
            "main = do",
            "  -- comment inside layout block",
            "  pure ()",
            "  pure ()"
          ]
      (errs, modu) = parseModule defaultConfig source
   in do
        assertBool ("expected no parse errors, got: " <> show errs) (null errs)
        assertEqual "expected one declaration" 1 (length (moduleDecls modu))

test_commentsPreserveTriviaForNegativeLiterals :: Assertion
test_commentsPreserveTriviaForNegativeLiterals =
  case lexTokensWithExtensions [NegativeLiterals] "x -- comment\n-1" of
    [ LexToken {lexTokenKind = TkVarId "x"},
      LexToken {lexTokenKind = TkLineComment},
      LexToken {lexTokenKind = TkInteger (-1) TInteger},
      LexToken {lexTokenKind = TkEOF}
      ] -> pure ()
    other -> assertFailure ("expected comment trivia before negative literal, got: " <> show other)

test_indentedHashLineIsOperator :: Assertion
test_indentedHashLineIsOperator =
  -- '# line' on an indented continuation line must lex as operator '#'
  -- plus identifier 'line', not as a CPP #line directive.
  case lexTokens "x\n  # line" of
    [ LexToken {lexTokenKind = TkVarId "x"},
      LexToken {lexTokenKind = TkVarSym "#"},
      LexToken {lexTokenKind = TkVarId "line"},
      LexToken {lexTokenKind = TkEOF}
      ] -> pure ()
    other -> assertFailure ("expected indented '# line' to lex as operator + identifier, got: " <> show other)

-- | Check the offsets of a span, and its position in the source.
assertSourceSpan :: Text -> Text -> Int -> Int -> Int -> Int -> Int -> Int -> SourceSpan -> Assertion
assertSourceSpan source expectedName expectedStartLine expectedStartCol expectedEndLine expectedEndCol expectedStartOffset expectedEndOffset span' = do
  assertEqual "offsets" (SourceSpan expectedStartOffset expectedEndOffset) span'
  assertEqual
    "location"
    (Just (SourceLocation expectedName expectedStartLine expectedStartCol expectedEndLine expectedEndCol))
    (locateSpan (mkSourceMap defaultConfig source) span')

-- | The start line and the start column of a span in a source.
spanStart :: Text -> SourceSpan -> (Int, Int)
spanStart source span' =
  case locateSpan (mkSourceMap defaultConfig source) span' of
    Just location -> (locationStartLine location, locationStartCol location)
    Nothing -> (0, 0)

assertUnqualifiedNameSpan :: String -> Text -> Text -> Int -> Int -> Int -> Int -> Int -> Int -> UnqualifiedName -> Assertion
assertUnqualifiedNameSpan label source expectedName expectedStartLine expectedStartCol expectedEndLine expectedEndCol expectedStartOffset expectedEndOffset name =
  let span' = unqualifiedNameSourceSpan name
   in do
        assertBool ("expected SourceSpan for " <> label <> ", got noSourceSpan") (span' /= noSourceSpan)
        assertSourceSpan source expectedName expectedStartLine expectedStartCol expectedEndLine expectedEndCol expectedStartOffset expectedEndOffset span'

-- | The position of the token @x@ in each source. The source map runs the lexer
-- for a source that can have a directive. Text in a string or a comment is not a
-- directive.
test_sourceMapPositions :: Assertion
test_sourceMapPositions =
  mapM_
    check
    [ -- A tab moves to the next tab stop.
      ("\tx", ("<input>", 1, 9)),
      ("a\tx", ("<input>", 1, 9)),
      ("a\n  \tx", ("<input>", 2, 9)),
      -- A column is a character, not a byte.
      ("\"\955\8594\" x", ("<input>", 1, 6)),
      ("a\r\nx", ("<input>", 2, 1)),
      -- Directives.
      ("{-# line 7 \"A.hs\" #-}\n\n x", ("A.hs", 8, 2)),
      ("{-# LINE 7 #-} x", ("<input>", 7, 16)),
      ("#line 7 \"A.hs\"\n#line 9\nx", ("A.hs", 9, 1)),
      ("{-# LINE 7 #-}\n{-# COLUMN 20 #-}\tx", ("<input>", 7, 25)),
      ("{-# LINE 7 #-}\n-- a\n{- b\n-} x", ("<input>", 9, 4)),
      ("{-# LINE 7 \"A.hs\" #-}\na\n{-# LINE 3 \"B.hs\" #-}\nx", ("B.hs", 3, 1)),
      -- These are not directives.
      ("\"{-# LINE 7 #-}\" x", ("<input>", 1, 18)),
      ("{- {-# LINE 7 #-} -}\nx", ("<input>", 2, 1)),
      ("{-\n#line 7\n-} x", ("<input>", 3, 4)),
      ("{-# INLINE f #-}\nx", ("<input>", 2, 1)),
      -- A long line has known positions at fixed distances. Here, the first
      -- one is at offset 1024: after a tab, in a character, and after a
      -- directive.
      (T.replicate 1023 "a" <> "\tx", ("<input>", 1, 1025)),
      ("\"" <> T.replicate 500 "\120120" <> "\" x", ("<input>", 1, 504)),
      ("a\n" <> T.replicate 2500 " " <> "x", ("<input>", 2, 2501)),
      ("{-# LINE 7 #-}" <> T.replicate 3000 " " <> "x", ("<input>", 7, 3015))
    ]
  where
    check :: (Text, (Text, Int, Int)) -> Assertion
    check (source, (name, line, col)) =
      case [lexTokenSpan token | token <- lexTokens source, lexTokenKind token == TkVarId "x"] of
        [span'] ->
          assertEqual ("location in " <> show source) (Just (SourceLocation name line col line (col + 1))) (locateSpan (mkSourceMap defaultConfig source) span')
        other -> assertFailure ("expected one token x in " <> show source <> ", got: " <> show other)

test_sourceMapEdgeSpans :: Assertion
test_sourceMapEdgeSpans = do
  let locate source = locateSpan (mkSourceMap defaultConfig source)
  assertEqual "no span" Nothing (locate "x" noSourceSpan)
  assertEqual "empty input" (Just (SourceLocation "<input>" 1 1 1 1)) (locate "" (SourceSpan 0 0))
  assertEqual "end of input" (Just (SourceLocation "<input>" 2 1 2 1)) (locate "x\n" (SourceSpan 2 2))
  assertEqual "span of two lines" (Just (SourceLocation "<input>" 1 3 2 2)) (locate "a b\nc" (SourceSpan 2 5))
  -- Each source is a part of a larger text. A read after its end gives no
  -- error, but the result is incorrect.
  let locatePart size = locate (T.take size "a\955\120120b\ncd")
  assertEqual "start before the input" Nothing (locatePart 2 (SourceSpan (-1) 1))
  assertEqual "end after the input" Nothing (locatePart 2 (SourceSpan 0 4))
  assertEqual "span after the input" Nothing (locatePart 2 (SourceSpan 8 9))
  assertEqual "start in a character" Nothing (locatePart 2 (SourceSpan 2 3))
  assertEqual "end in the last character" Nothing (locatePart 3 (SourceSpan 0 4))
  assertEqual "end of the part" (Just (SourceLocation "<input>" 1 2 1 4)) (locatePart 3 (SourceSpan 1 7))
  assertBool "the empty span at the start is not noSourceSpan" (SourceSpan 0 0 /= noSourceSpan)

assertReadRoundTrip :: (Eq a, Read a, Show a) => String -> [a] -> Assertion
assertReadRoundTrip label =
  mapM_ $ \value ->
    assertEqual (label <> ": " <> show value) (Just value) (readMaybe (show value))

-- A `fail` inside the parser raises an error that names no token. Its span
-- is recovered from the error offset: the token the parser stood on.
test_parseErrorOffsetSpan :: Assertion
test_parseErrorOffsetSpan =
  case parseModule defaultConfig source of
    ([(span', message)], _) -> do
      assertEqual "message" "expected 'by' or 'using' after 'group'" message
      assertSourceSpan source "<input>" 2 30 2 31 64 65 span'
    (errs, _) -> assertFailure ("expected exactly one parse error, got: " <> show errs)
  where
    source = "{-# LANGUAGE TransformListComp #-}\nx = [y | y <- ys, then group z]"

test_syntaxUtilityFunctions :: Assertion
test_syntaxUtilityFunctions = do
  assertEqual "known extensions" ([minBound .. maxBound] :: [Extension]) allKnownExtensions
  mapM_
    (\ext -> assertEqual ("extension enum round trip: " <> show ext) ext (toEnum (fromEnum ext)))
    allKnownExtensions
  assertBool "extension ordering is stable" (AllowAmbiguousTypes < XmlSyntax)
  assertReadRoundTrip "extension read/show" allKnownExtensions
  assertReadRoundTrip
    "extension setting read/show"
    [ EnableExtension LambdaCase,
      DisableExtension ImplicitPrelude
    ]
  assertEqual "extension alias Cpp" (Just CPP) (parseExtensionName " Cpp ")
  assertEqual "extension alias DerivingVia" (Just DerivingViaExtension) (parseExtensionName "DerivingVia")
  assertEqual "extension alias GeneralisedNewtypeDeriving" (Just GeneralizedNewtypeDeriving) (parseExtensionName "GeneralisedNewtypeDeriving")
  assertEqual "extension alias Safe" (Just SafeHaskell) (parseExtensionName "Safe")
  assertEqual "extension alias Unsafe" (Just UnsafeHaskell) (parseExtensionName "Unsafe")
  assertEqual "extension setting disable" (Just (DisableExtension ImplicitPrelude)) (parseExtensionSettingName "NoImplicitPrelude")
  assertEqual "extension setting fallback" (Just (EnableExtension NondecreasingIndentation)) (parseExtensionSettingName "NondecreasingIndentation")
  assertEqual "extension setting unknown disable" Nothing (parseExtensionSettingName "NoDefinitelyNotAnExtension")

  assertReadRoundTrip "language edition read/show" ([minBound .. maxBound] :: [LanguageEdition])
  assertEqual "language edition Haskell98" (Just Haskell98Edition) (parseLanguageEdition " Haskell98 ")
  assertEqual "language edition Haskell2010" (Just Haskell2010Edition) (parseLanguageEdition "Haskell2010")
  assertEqual "language edition GHC2021" (Just GHC2021Edition) (parseLanguageEdition "GHC2021")
  assertEqual "language edition GHC2024" (Just GHC2024Edition) (parseLanguageEdition "GHC2024")
  assertEqual "language edition unknown" Nothing (parseLanguageEdition "GHC2099")
  assertEqual
    "last language edition wins"
    (Just GHC2024Edition)
    (editionFromExtensionSettings [EnableExtension Haskell98, DisableExtension LambdaCase, EnableExtension GHC2024])
  assertEqual "no language edition" Nothing (editionFromExtensionSettings [EnableExtension LambdaCase])

  let spanA = SourceSpan 0 2
      spanB = SourceSpan 3 7
      merged = SourceSpan 0 7
  assertEqual "show source span" "SourceSpan 0 7" (show merged)
  assertEqual "merge source spans" merged (mergeSourceSpans spanA spanB)
  assertEqual "merge with no span on the left" spanB (mergeSourceSpans noSourceSpan spanB)
  assertEqual "merge with no span on the right" spanA (mergeSourceSpans spanA noSourceSpan)
  assertBool "source span ordering" (spanA < spanB)
  assertBool "source span nfdata" (rnf merged `seq` True)

  assertReadRoundTrip "pragma unpack kind read/show" [UnpackPragma, NoUnpackPragma]
  assertReadRoundTrip
    "pragma type read/show"
    [ PragmaLanguage [EnableExtension LambdaCase, DisableExtension ImplicitPrelude],
      PragmaInstanceOverlap Overlapping,
      PragmaWarning "warn",
      PragmaDeprecated "old",
      PragmaInline "[1]" "INLINE",
      PragmaUnpack UnpackPragma,
      PragmaSource "SOURCE" "",
      PragmaSCC "loop",
      PragmaUnknown "CUSTOM"
    ]
  assertReadRoundTrip
    "pragma read/show"
    [Pragma (PragmaWarning "warn") "{-# WARNING x \"warn\" #-}"]
  assertReadRoundTrip "numeric type read/show" [TInteger, TIntHash, TWordHash, TInt8Hash, TInt16Hash, TInt32Hash, TInt64Hash, TWord8Hash, TWord16Hash, TWord32Hash, TWord64Hash]
  assertReadRoundTrip "float type read/show" [TFractional, TFloatHash, TDoubleHash]
  assertReadRoundTrip "instance overlap pragma read/show" [Overlapping, Overlappable, Overlaps, Incoherent]
  assertBool "numeric type ordering" (TInteger < TWord64Hash)
  assertBool "pragma nfdata" (rnf (Pragma (PragmaInline "[1]" "INLINE") "") `seq` True)

test_generatedIdentifiersRejectLexerKeywords :: Assertion
test_generatedIdentifiersRejectLexerKeywords =
  assertBool "lexer keywords must not be treated as valid generated identifiers" $
    not (any isValidGeneratedIdent ["case", "module", "rec", "mdo", "pattern", "proc", "by", "using", "_"])

test_transformListCompReservesByAndUsing :: Assertion
test_transformListCompReservesByAndUsing = do
  case lexTokensWithExtensions [TransformListComp] "by using" of
    [ LexToken {lexTokenKind = TkKeywordBy},
      LexToken {lexTokenKind = TkKeywordUsing},
      LexToken {lexTokenKind = TkEOF}
      ] ->
        pure ()
    other -> assertFailure ("expected TransformListComp keyword tokens, got: " <> show other)
  let source = "module M where\nby = (); using = ()\n"
      cfg = defaultConfig {parserExtensions = [TransformListComp]}
      (errs, _modu) = parseModule cfg source
  assertBool "TransformListComp should reject by/using as top-level binders" (not (null errs))

test_generatedIdentifiersRejectStandaloneUnderscore :: Assertion
test_generatedIdentifiersRejectStandaloneUnderscore =
  assertBool "standalone underscore must not be treated as a valid generated identifier" $
    not (isValidGeneratedIdent "_")

test_shrunkIdentifiersRejectStandaloneUnderscore :: Assertion
test_shrunkIdentifiersRejectStandaloneUnderscore =
  assertBool "standalone underscore must not be produced by shrinking" $
    "_" `notElem` shrinkIdent "__"

test_shrunkPatternTypeSignaturesShrinkTypes :: Assertion
test_shrunkPatternTypeSignaturesShrinkTypes =
  assertBool "pattern type signatures should shrink names in their types" $
    any shrinksTypeName (shrinkPattern pat)
  where
    pat = PTypeSig PWildcard (TCon originalName Unpromoted)
    originalName = mkName (Just "\120613\120044\42565") NameConSym ":\118928\8690\10289"
    shrinksTypeName (PTypeSig PWildcard (TCon name Unpromoted)) =
      isNothing (nameQualifier name) || nameText name == ":+"
    shrinksTypeName _ = False

test_shrunkStandaloneKindSignaturesShrinkBinderKinds :: Assertion
test_shrunkStandaloneKindSignaturesShrinkBinderKinds =
  assertBool "standalone kind signatures should shrink names in forall binder kinds" $
    any shrinksBinderKind (shrinkDecl decl)
  where
    decl =
      DeclStandaloneKindSig
        (mkUnqualifiedName NameConSym ":+")
        ( TForall
            ForallTelescope
              { forallTelescopeVisibility = ForallInvisible,
                forallTelescopeBinders =
                  [ TyVarBinder
                      noSourceSpan
                      "a"
                      (Just (TVar (mkUnqualifiedName NameVarId "\985\5115####")))
                      TyVarBSpecified
                      TyVarBVisible
                  ]
              }
            (TKindSig TWildcard TWildcard)
        )
    shrinksBinderKind
      ( DeclStandaloneKindSig
          _
          ( TForall
              ForallTelescope {forallTelescopeBinders = [TyVarBinder {tyVarBinderKind = Just (TVar name)}]}
              (TKindSig TWildcard TWildcard)
            )
        ) = renderUnqualifiedName name == "a"
    shrinksBinderKind _ = False

test_shrunkModuleHeaderWithoutWarningMakesProgress :: Assertion
test_shrunkModuleHeaderWithoutWarningMakesProgress =
  assertBool "module shrinker must not return the original module" $
    modu `notElem` shrink modu
  where
    modu =
      Module
        { moduleSourceSpan = noSourceSpan,
          moduleHead =
            Just
              ModuleHead
                { moduleHeadSourceSpan = noSourceSpan,
                  moduleHeadName = "A",
                  moduleHeadWarningPragma = Nothing,
                  moduleHeadExports = Nothing
                },
          moduleLanguagePragmas = [],
          moduleImports = [],
          moduleDecls = []
        }

test_shrunkClassDefaultPatternBindMakesProgress :: Assertion
test_shrunkClassDefaultPatternBindMakesProgress =
  assertBool "class default pattern bind shrinker must not return the original declaration" $
    decl `notElem` shrinkDecl decl
  where
    decl =
      DeclClass
        ClassDecl
          { classDeclContext = Nothing,
            classDeclHead = PrefixBinderHead (mkUnqualifiedName NameConId "C") [],
            classDeclFundeps = [],
            classDeclItems =
              [ ClassItemDefault
                  ( PatternBind
                      NoMultiplicityTag
                      (PVar (mkUnqualifiedName NameVarId "x"))
                      (UnguardedRhs noSourceSpan (EList []) Nothing)
                  )
              ]
          }

test_shrunkArrowCommandInfixLhsModuleMakesProgress :: Assertion
test_shrunkArrowCommandInfixLhsModuleMakesProgress =
  assertBool "module shrinker must not return the original arrow command module" $
    modu `notElem` shrink modu
  where
    modu =
      Module
        { moduleSourceSpan = noSourceSpan,
          moduleHead = Nothing,
          moduleLanguagePragmas = [],
          moduleImports = [],
          moduleDecls =
            [ DeclValue
                ( PatternBind
                    NoMultiplicityTag
                    (PVar (mkUnqualifiedName NameVarId "a"))
                    (UnguardedRhs noSourceSpan (EProc PWildcard command) Nothing)
                )
            ]
        }
    command =
      CmdArrApp
        (EInfix (EList []) (qualifyName Nothing (mkUnqualifiedName NameVarId "a")) (EList []))
        HsFirstOrderApp
        ( ELetDecls
            [ DeclValue
                ( PatternBind
                    NoMultiplicityTag
                    (PVar (mkUnqualifiedName NameVarId "x"))
                    (UnguardedRhs noSourceSpan (ETuple Unboxed []) Nothing)
                )
            ]
            (EInt 846 TIntHash "846#")
        )

test_shrunkWildcardPatternBindsDoNotCycle :: Assertion
test_shrunkWildcardPatternBindsDoNotCycle =
  assertBool "pattern bind shrinker must not cycle between wildcard and simple variable patterns" $
    all (\shrunk -> decl `notElem` shrinkDecl shrunk) (shrinkDecl decl)
  where
    decl =
      DeclValue
        ( PatternBind
            NoMultiplicityTag
            PWildcard
            (UnguardedRhs noSourceSpan (EList []) Nothing)
        )

test_shrunkInfixExprLeftOperandsDoNotCycle :: Assertion
test_shrunkInfixExprLeftOperandsDoNotCycle =
  assertBool "infix expression shrinker must not cycle between simple variables and empty lists on the lhs" $
    all (\shrunk -> expr `notElem` shrink shrunk) (shrink expr)
  where
    expr =
      EInfix
        (EVar (qualifyName Nothing (mkUnqualifiedName NameVarId "a")))
        (qualifyName Nothing (mkUnqualifiedName NameVarId "a"))
        (EList [])

test_shrunkRightSectionsDoNotKeepPrefixMinus :: Assertion
test_shrunkRightSectionsDoNotKeepPrefixMinus =
  assertBool "right section shrinker must not keep the unqualified minus operator" $
    not (any isUnqualifiedMinusRightSection (shrink expr))
  where
    expr =
      ESectionR
        (qualifyName Nothing (mkUnqualifiedName NameVarSym "-"))
        (EInt 1 TInteger "1")
    isUnqualifiedMinusRightSection (ESectionR name _) =
      isNothing (nameQualifier name)
        && nameType name == NameVarSym
        && nameText name == "-"
    isUnqualifiedMinusRightSection _ = False

test_shrunkLetExpressionsDoNotCycleThroughSimpleLets :: Assertion
test_shrunkLetExpressionsDoNotCycleThroughSimpleLets =
  assertBool "let expression shrinker must not cycle through its simple let target" $
    all (\shrunk -> expr `notElem` shrink shrunk) (shrink expr)
  where
    expr =
      ELetDecls
        [ DeclValue
            ( PatternBind
                NoMultiplicityTag
                (PVar (mkUnqualifiedName NameVarId "a"))
                (UnguardedRhs noSourceSpan (ETuple Boxed []) Nothing)
            )
        ]
        (EList [])

test_shrunkWildcardLetExpressionsDoNotCycleThroughSimpleLets :: Assertion
test_shrunkWildcardLetExpressionsDoNotCycleThroughSimpleLets =
  assertBool "let expression shrinker must not cycle between wildcard and simple variable let targets" $
    all (\shrunk -> expr `notElem` shrink shrunk) (shrink expr)
  where
    expr =
      ELetDecls
        [ DeclValue
            ( PatternBind
                NoMultiplicityTag
                PWildcard
                (UnguardedRhs noSourceSpan (EList []) Nothing)
            )
        ]
        (EList [])

test_generatedIdentifiersAcceptUnicodeVariableCharacters :: Assertion
test_generatedIdentifiersAcceptUnicodeVariableCharacters = do
  assertBool "unicode lowercase letters and unicode numbers should be accepted in generated identifiers" $
    isValidGeneratedIdent "a\x03b1\x00b2"
  assertBool "unicode lowercase letters should be accepted at the start of generated identifiers" $
    isValidGeneratedIdent "\x03bbx"

test_unicodeIdentifierContinuationCharactersLex :: Assertion
test_unicodeIdentifierContinuationCharactersLex =
  mapM_
    assertVarId
    [ "\x03b1\x209b", -- modifier letter: alpha + subscript s
      "a\x0301", -- non-spacing mark: a + combining acute
      "a\x2160" -- letter number: a + roman numeral one
    ]
  where
    assertVarId ident =
      case lexTokens ident of
        [LexToken {lexTokenKind = TkVarId actual}, LexToken {lexTokenKind = TkEOF}]
          | actual == ident -> pure ()
        other -> assertFailure ("expected variable identifier " <> T.unpack ident <> ", got: " <> show other)

test_generatedIdentifiersAcceptMagicHashSuffixes :: Assertion
test_generatedIdentifiersAcceptMagicHashSuffixes = do
  assertBool "MagicHash should allow a single trailing hash on variable identifiers" $
    isValidGeneratedIdent "x#"
  assertBool "MagicHash should allow repeated trailing hashes on variable identifiers" $
    isValidGeneratedIdent "x####"

test_generatedConstructorIdentifiersAcceptUnicodeCharacters :: Assertion
test_generatedConstructorIdentifiersAcceptUnicodeCharacters = do
  assertBool "unicode titlecase letters should be accepted at the start of constructor identifiers" $
    isValidConIdent "\x01c5tail"
  assertBool "unicode uppercase letters and unicode numbers should be accepted in constructor identifiers" $
    isValidConIdent "\x0394\x0660"

test_dataDeclCTypePragmaRoundTrips :: Assertion
test_dataDeclCTypePragmaRoundTrips = do
  let source = T.unlines ["{-# LANGUAGE GHC2021 #-}", "{-# LANGUAGE CApiFFI #-}", "module M where", "data {-# CTYPE \"termbox.h\" \"struct tb_cell\" #-} Tb_cell = Tb_cell"]
  assertParsedModulePrettyContains source "CTYPE \"termbox.h\" \"struct tb_cell\""

test_newtypeCTypePragmaRoundTrips :: Assertion
test_newtypeCTypePragmaRoundTrips = do
  let source = T.unlines ["{-# LANGUAGE GHC2021 #-}", "{-# LANGUAGE CApiFFI #-}", "module M where", "import Foreign.C.Types (CInt (..))", "newtype {-# CTYPE \"signed int\" #-} Fixed = Fixed CInt"]
  assertParsedModulePrettyContains source "CTYPE \"signed int\""

test_generatedConstructorIdentifiersAcceptMagicHashSuffixes :: Assertion
test_generatedConstructorIdentifiersAcceptMagicHashSuffixes = do
  assertBool "MagicHash should allow a single trailing hash on constructor identifiers" $
    isValidConIdent "T#"
  assertBool "MagicHash should allow repeated trailing hashes on constructor identifiers" $
    isValidConIdent "T####"

test_magicHashIdentifierLexes :: Assertion
test_magicHashIdentifierLexes = do
  let varTokens = lexTokensWithExtensions [MagicHash] "x####"
      conTokens = lexTokensWithExtensions [MagicHash] "T####"
  case varTokens of
    [LexToken {lexTokenKind = TkVarId "x####"}, LexToken {lexTokenKind = TkEOF}] -> pure ()
    other -> assertFailure ("expected MagicHash var identifier token, got: " <> show other)
  case conTokens of
    [LexToken {lexTokenKind = TkConId "T####"}, LexToken {lexTokenKind = TkEOF}] -> pure ()
    other -> assertFailure ("expected MagicHash constructor identifier token, got: " <> show other)

test_magicHashExportParses :: Assertion
test_magicHashExportParses =
  let source = T.unlines ["{-# LANGUAGE MagicHash #-}", "module M (f##) where", "", "f## = undefined"]
      (errs, modu) = parseModule defaultConfig source
   in case errs of
        [] ->
          case moduleHead modu of
            Just ModuleHead {moduleHeadExports = Just [ExportSourceSpan _ (ExportVar _ _ name)]}
              | stripSourceSpans name == qualifyName Nothing (mkUnqualifiedName NameVarId "f##") -> pure ()
            other -> assertFailure ("expected export of f##, got: " <> show other)
        _ -> assertFailure ("expected parse success for MagicHash export, got: " <> formatParseErrors "<quickcheck>" (Just source) errs)

test_generatedConstructorSymbolsRejectReservedSpellings :: Assertion
test_generatedConstructorSymbolsRejectReservedSpellings =
  assertBool "reserved constructor symbol spellings must be rejected" $
    not (any isValidGeneratedConSym [":", "::"])

test_generatedVariableSymbolsRejectReservedSpellings :: Assertion
test_generatedVariableSymbolsRejectReservedSpellings =
  assertBool "reserved variable symbol spellings and dash runs must be rejected" $
    not (any isValidGeneratedVarSym ["..", "=", "\\", "|", "|+", "<-", "->", "~", "=>", "--", "---"])

test_generatedOperatorsRejectArrowTailSpellings :: Assertion
test_generatedOperatorsRejectArrowTailSpellings =
  assertBool "arrow-tail operators must not be treated as valid generated operators" $
    not (any isValidGeneratedVarSym ["-<", ">-", "-<<", ">>-"])

test_generatedExpressionsCanIncludeMdo :: Assertion
test_generatedExpressionsCanIncludeMdo =
  let samples = QGen.unGen (QC.vectorOf 4000 (QC.resize 5 (QC.arbitrary :: QC.Gen Expr))) (QRandom.mkQCGen 737) 5
   in assertBool "expected expression generator to include at least one mdo expression" $
        any isMdo samples
  where
    isMdo (EDo _ DoMdo) = True
    isMdo _ = False

test_generatedExpressionsCanIncludeSccPragmas :: Assertion
test_generatedExpressionsCanIncludeSccPragmas =
  let samples = QGen.unGen (QC.vectorOf 4000 (QC.resize 5 (QC.arbitrary :: QC.Gen Expr))) (QRandom.mkQCGen 738) 5
   in assertBool "expected expression generator to include at least one SCC pragma expression" $
        any (Set.member "EPragma" . usedCtors) samples

test_generatedExpressionsCanIncludeExplicitTypeSyntax :: Assertion
test_generatedExpressionsCanIncludeExplicitTypeSyntax =
  let samples = QGen.unGen (QC.vectorOf 4000 (QC.resize 5 (QC.arbitrary :: QC.Gen Expr))) (QRandom.mkQCGen 739) 5
   in assertBool "expected expression generator to include at least one explicit type syntax expression" $
        any (Set.member "ETypeSyntax" . usedCtors) samples

usedCtors :: (Data a) => a -> Set.Set String
usedCtors x =
  let here
        | isAlgType (dataTypeOf x) = Set.singleton (showConstr (toConstr x))
        | otherwise = Set.empty
   in here <> gmapQl (<>) Set.empty usedCtors x

test_alternateCharLiteralSpellingsLexLikeGhc :: Assertion
test_alternateCharLiteralSpellingsLexLikeGhc =
  mapM_ assertCharLiteralLexesLikeGhc finiteAlternateCharLiteralSpellings

test_controlBackslashCharLiteralLexes :: Assertion
test_controlBackslashCharLiteralLexes =
  assertCharLiteralLexesLikeGhc "'\\^\\'"

test_escapedBackslashConsPatternCharLiteralParses :: Assertion
test_escapedBackslashConsPatternCharLiteralParses =
  let source =
        T.unlines
          [ "module X where",
            "",
            "go xs = case xs of",
            "  '^' : '\\\\' : xs -> '\\^\\' : go xs",
            "  ys -> ys"
          ]
      (errs, _) = parseModule defaultConfig source
   in assertBool ("expected no parse errors, got: " <> show errs) (null errs)

prop_validGeneratedCharLiteralSpellingsLexLikeGhc :: QC.Property
prop_validGeneratedCharLiteralSpellingsLexLikeGhc =
  QC.forAll genValidCharLiteral $ \raw ->
    QC.counterexample ("literal: " <> T.unpack raw) $
      case ghcReadCharLiteral raw of
        Nothing -> QC.counterexample "generator produced an invalid literal" False
        Just expected ->
          case lexTokens raw of
            [LexToken {lexTokenKind = TkChar actual}, LexToken {lexTokenKind = TkEOF}] -> actual QC.=== expected
            other -> QC.counterexample ("unexpected tokens: " <> show other) False

prop_generatedOperatorsRejectDashOnlyCommentStarters :: QC.Property
prop_generatedOperatorsRejectDashOnlyCommentStarters =
  QC.forAll genVarSym $ \op ->
    QC.counterexample ("invalid generated operator: " <> show op) (isValidGeneratedVarSym op)

prop_generatedOperatorsCanProduceUnicodeAsterism :: QC.Property
prop_generatedOperatorsCanProduceUnicodeAsterism =
  QC.counterexample "expected ⁂ to be a valid generated operator" $
    isValidGeneratedVarSym "⁂"

prop_generatedConstructorSymbolsAreValid :: QC.Property
prop_generatedConstructorSymbolsAreValid =
  QC.forAll genConSym $ \op ->
    QC.counterexample ("invalid generated constructor symbol: " <> show op) (isValidGeneratedConSym op)

prop_generatedVariableSymbolsAreValid :: QC.Property
prop_generatedVariableSymbolsAreValid =
  QC.forAll genVarSym $ \op ->
    QC.counterexample ("invalid generated variable symbol: " <> show op) (isValidGeneratedVarSym op)

assertCharLiteralLexesLikeGhc :: T.Text -> Assertion
assertCharLiteralLexesLikeGhc raw =
  case ghcReadCharLiteral raw of
    Nothing -> assertFailure ("expected GHC to accept valid char literal: " <> show raw)
    Just expected ->
      case lexTokens raw of
        [LexToken {lexTokenKind = TkChar actual}, LexToken {lexTokenKind = TkEOF}] ->
          assertEqual ("character mismatch for literal " <> T.unpack raw) expected actual
        other ->
          assertFailure ("expected char token for literal " <> T.unpack raw <> ", got: " <> show other)

ghcReadCharLiteral :: T.Text -> Maybe Char
ghcReadCharLiteral raw =
  case reads (T.unpack raw) of
    [(c, "")] -> Just c
    _ -> Nothing

genValidCharLiteral :: QC.Gen T.Text
genValidCharLiteral =
  QC.oneof
    [ T.pack . show <$> (QC.arbitrary :: QC.Gen Char),
      QC.elements finiteAlternateCharLiteralSpellings,
      genNumericCharLiteral,
      genHexCharLiteral,
      genOctalCharLiteral
    ]

genNumericCharLiteral :: QC.Gen T.Text
genNumericCharLiteral = do
  c <- QC.arbitrary :: QC.Gen Char
  leadingZeros <- QC.chooseInt (0, 4)
  pure (mkCharLiteral ("\\" <> T.replicate leadingZeros "0" <> T.pack (show (ord c))))

genHexCharLiteral :: QC.Gen T.Text
genHexCharLiteral = do
  c <- QC.arbitrary :: QC.Gen Char
  leadingZeros <- QC.chooseInt (0, 4)
  uppercase <- QC.arbitrary
  let digits = showHex (ord c) ""
      rendered = if uppercase then map toUpperAscii digits else digits
  pure (mkCharLiteral ("\\x" <> T.replicate leadingZeros "0" <> T.pack rendered))

genOctalCharLiteral :: QC.Gen T.Text
genOctalCharLiteral = do
  c <- QC.arbitrary :: QC.Gen Char
  leadingZeros <- QC.chooseInt (0, 4)
  pure (mkCharLiteral ("\\o" <> T.replicate leadingZeros "0" <> T.pack (showOct (ord c) "")))

mkCharLiteral :: T.Text -> T.Text
mkCharLiteral body = "'" <> body <> "'"

finiteAlternateCharLiteralSpellings :: [T.Text]
finiteAlternateCharLiteralSpellings = map mkCharLiteral (simpleEscapeBodies <> controlEscapeBodies <> namedEscapeBodies)

simpleEscapeBodies :: [T.Text]
simpleEscapeBodies = ["\\a", "\\b", "\\f", "\\n", "\\r", "\\t", "\\v", "\\\\", "\\\"", "\\'"]

controlEscapeBodies :: [T.Text]
controlEscapeBodies = [T.pack ['\\', '^', c] | c <- ['@' .. '_']]

namedEscapeBodies :: [T.Text]
namedEscapeBodies =
  map
    ("\\" <>)
    [ "NUL",
      "SOH",
      "STX",
      "ETX",
      "EOT",
      "ENQ",
      "ACK",
      "BEL",
      "BS",
      "HT",
      "LF",
      "VT",
      "FF",
      "CR",
      "SO",
      "SI",
      "DLE",
      "DC1",
      "DC2",
      "DC3",
      "DC4",
      "NAK",
      "SYN",
      "ETB",
      "CAN",
      "EM",
      "SUB",
      "ESC",
      "FS",
      "GS",
      "RS",
      "US",
      "SP",
      "DEL"
    ]

toUpperAscii :: Char -> Char
toUpperAscii c
  | 'a' <= c && c <= 'f' = toEnum (fromEnum c - 32)
  | otherwise = c

test_doBindRejectsIfExpr :: Assertion
test_doBindRejectsIfExpr =
  let src = "x = do { if True then 1 else 2 <- return 3 }"
      (errs, _) = parseModule defaultConfig src
   in assertBool "expected parse error for if-then-else in bind pattern" (not (null errs))

test_bundledExportWildcardPosition :: Assertion
test_bundledExportWildcardPosition = do
  let source =
        T.unlines
          [ "{-# LANGUAGE PatternSynonyms #-}",
            "{-# LANGUAGE ExplicitNamespaces #-}",
            "module M (T (.., P, data Q)) where",
            "data T = A | B",
            "pattern P :: T",
            "pattern P = A",
            "pattern Q :: T",
            "pattern Q = B"
          ]
      (errs, modu) = parseModule defaultConfig source
      rendered = renderStrict (layoutPretty defaultLayoutOptions (pretty modu))
      (reparseErrs, reparsed) = parseModule defaultConfig rendered
   in do
        assertBool ("expected no parse errors, got: " <> show errs) (null errs)
        assertBool ("expected reparsed pretty output to succeed, got: " <> show reparseErrs) (null reparseErrs)
        case moduleExports (stripSourceSpans modu) of
          Just [ExportWithAll _ Nothing "T" 0 [IEBundledMember Nothing "P", IEBundledMember (Just IEBundledNamespaceData) "Q"]] ->
            case moduleExports (stripSourceSpans reparsed) of
              Just [ExportWithAll _ Nothing "T" 0 [IEBundledMember Nothing "P", IEBundledMember (Just IEBundledNamespaceData) "Q"]] ->
                pure ()
              other ->
                assertFailure ("unexpected reparsed export AST: " <> show other)
          other ->
            assertFailure ("unexpected export AST: " <> show other)

test_quasiQuotesDoNotEnableTHNameQuotes :: Assertion
test_quasiQuotesDoNotEnableTHNameQuotes = do
  let config = defaultConfig {parserExtensions = [QuasiQuotes]}
      source = T.unlines ["module M where", "x = 'id", "y = ''T"]
      (errs, _modu) = parseModule config source
  assertBool "expected TH name quotes to require TemplateHaskellQuotes or TemplateHaskell" (not (null errs))

test_prettyNegatedLayoutEndingListCompBody :: Assertion
test_prettyNegatedLayoutEndingListCompBody = do
  let config = defaultConfig {parserExtensions = [BlockArguments]}
      source =
        """
        [-0.0
          case 0.0 of
            0
              | let {  }
               ->
                ""
         | let {  }]
        """
  assertParsedStrippedExprShapeRoundTrip config source

test_prettyLayoutLetGuardInMultiWayIf :: Assertion
test_prettyLayoutLetGuardInMultiWayIf = do
  let config = defaultConfig {parserExtensions = [BlockArguments, MultiWayIf]}
      source =
        """
        if | let
             x =
               ()
                :: a
            ->
             case '5' of
               (+) ->
                 0
        """
  assertParsedStrippedExprShapeRoundTrip config source

test_prettyTypedLetGuardInCaseAlt :: Assertion
test_prettyTypedLetGuardInCaseAlt = do
  let config = defaultConfig {parserExtensions = [LambdaCase]}
      source =
        """
        \\case
          _ | let _ = []
                    :: _
             -> []
        """
  assertParsedStrippedExprShapeRoundTrip config source

test_prettyMultiWayIfInfixLhs :: Assertion
test_prettyMultiWayIfInfixLhs = do
  let config = defaultConfig {parserExtensions = [MultiWayIf]}
      source =
        """
        (if | True
            ->
             ())
         `a` 'x'
        """
  assertParsedStrippedExprShapeRoundTrip config source

test_prettyMultiWayIfInfixLhsInsideDo :: Assertion
test_prettyMultiWayIfInfixLhsInsideDo = do
  let config = defaultConfig {parserExtensions = [MultiWayIf]}
      source =
        """
        do
          (if | True
              ->
               ())
            `a` 'x'
        """
  assertParsedStrippedExprShapeRoundTrip config source

test_prettyMultiWayIfInfixLhsInsideUnboxedTuple :: Assertion
test_prettyMultiWayIfInfixLhsInsideUnboxedTuple = do
  let config = defaultConfig {parserExtensions = [UnboxedTuples, MultiWayIf, OverloadedLabels]}
      source =
        """
        (# ((if | let {  }
                 ->
                  #foo)
            `a` [880
                 | 48.7]) #)
        """
  assertParsedStrippedExprShapeRoundTrip config source

test_prettyMultiWayIfInfixLhsInsideUnboxedSum :: Assertion
test_prettyMultiWayIfInfixLhsInsideUnboxedSum = do
  let config = defaultConfig {parserExtensions = [UnboxedSums, MultiWayIf]}
      source =
        """
        (# ((if | let {  }
                 ->
                  0)
             `a` ()) | #)
        """
  assertParsedStrippedExprShapeRoundTrip config source

-- Two levels of infix nesting put the continuation line at the column of the
-- @|@ of the multi-way if.  The @|@ must thus move to the right of the
-- continuation line.  See issue #54.
test_prettyMultiWayIfNestedInfixLhs :: Assertion
test_prettyMultiWayIfNestedInfixLhs = do
  let config = defaultConfig {parserExtensions = [MultiWayIf]}
      source =
        """
        ((if | True
             ->
              ())
          `a` ())
         `a` ()
        """
  assertParsedStrippedExprShapeRoundTrip config source

-- The @|@ of a parallel list comprehension can land at the column of the @|@
-- of a multi-way if in the body of that comprehension.  See issue #54.
test_prettyMultiWayIfParallelListCompBody :: Assertion
test_prettyMultiWayIfParallelListCompBody = do
  let config =
        defaultConfig
          { parserExtensions = [MultiWayIf, ImplicitParams, UnboxedSums, ParallelListComp]
          }
      source =
        """
        _ = []
          where
            ?x = (# ([(if | []
                           ->
                            [])
                      | []
                      | let {  }]
                     `a` []) | |  #)
        """
  assertParsedStrippedModuleShapeRoundTrip config source

test_prettyLambdaCaseApplicativeChain :: Assertion
test_prettyLambdaCaseApplicativeChain = do
  let config = defaultConfig {parserExtensions = [LambdaCase]}
      source =
        T.unlines
          [ "f originalParsedOptions =",
            "  (Options <$> __command",
            "   <*> \\case",
            "         f | __withFlake f -> Flake",
            "         _ | otherwise -> Traditional",
            "   <*> __prioritiseLocalPinnedSystem)",
            "    originalParsedOptions"
          ]
  assertParsedStrippedDeclShapeRoundTrip config source

test_prettyInfixRhsOpenEndedInsideSection :: Assertion
test_prettyInfixRhsOpenEndedInsideSection = do
  let config = defaultConfig {parserExtensions = [LambdaCase]}
      source =
        """
        ((\\case {  })
         `a` (\\ 0 -> ' ')
         `a`)
        """
  assertParsedStrippedExprShapeRoundTrip config source

test_prettyNestedInfixRhsInsideSection :: Assertion
test_prettyNestedInfixRhsInsideSection = do
  let source =
        """
        ([]
         + (""
            `a` ())
         +)
        """
  assertParsedStrippedExprShapeRoundTrip defaultConfig source

test_prettyRightSectionInfixOperand :: Assertion
test_prettyRightSectionInfixOperand = do
  let sources =
        [ "(/ 10 ^ (3 :: Int))",
          "(<> msg <> \"\\n\")",
          "(++ \" seconds\" ++ dir f)",
          "(< sizeOf x * 8)",
          "(<= m + 1 / 2)",
          "(.+^ p ^. vel)",
          "(<?> prettyIndentation ref ++ \" (started at line \" ++ prettyLine ref ++ \")\")"
        ]
  mapM_ (assertParsedStrippedExprShapeRoundTrip defaultConfig) sources

test_prettyInfixRhsOpenEndedBeforeFollowingInfix :: Assertion
test_prettyInfixRhsOpenEndedBeforeFollowingInfix = do
  let config = defaultConfig {parserExtensions = [TemplateHaskell, QuasiQuotes]}
      source =
        """
        [t| () |]
         + (if [t| _ |] then [] else [])
         `a` 0
        """
  assertParsedStrippedExprShapeRoundTrip config source

test_lambdaInfixRhsBeforeFollowingInfixParens :: Assertion
test_lambdaInfixRhsBeforeFollowingInfixParens = do
  let config = defaultConfig {parserExtensions = [QuasiQuotes]}
      source =
        """
        (+) =
          []
           `a` (\\ [a||] -> 0)
           `a` ()
        """
  assertParsedStrippedDeclShapeRoundTrip config source

test_ifInfixRhsBeforeFollowingInfixParens :: Assertion
test_ifInfixRhsBeforeFollowingInfixParens = do
  let config = defaultConfig {parserExtensions = [OverloadedLabels, OverloadedRecordDot]}
      source =
        """
        (+) =
          []
           `a` (if () then #a else ())
           `a` (.a)
        """
  assertParsedStrippedDeclShapeRoundTrip config source

test_infixRhsInsideLeftSectionParens :: Assertion
test_infixRhsInsideLeftSectionParens = do
  let config = defaultConfig {parserExtensions = [TemplateHaskell]}
      source =
        """
        a =
          ('' ()
           + (0 `a` 0)
           `a`)
        """
  assertParsedStrippedDeclShapeRoundTrip config source

test_prettyReservedAtRightSection :: Assertion
test_prettyReservedAtRightSection = do
  let expr = ESectionR (qualifyName Nothing (mkUnqualifiedName NameVarSym "@")) (ETuple Boxed [])
      rendered = renderStrict (layoutPretty defaultLayoutOptions (pretty expr))
  assertEqual "pretty-printed expression" "(@ ())" rendered
  assertExprRenderingRoundTrip defaultConfig expr rendered

test_prettyReservedAtOperatorVariable :: Assertion
test_prettyReservedAtOperatorVariable = do
  let expr = EVar (qualifyName Nothing (mkUnqualifiedName NameVarSym "@"))
      rendered = renderPretty expr
  assertEqual "pretty-printed expression" "(@)" rendered
  assertExprRenderingRoundTrip defaultConfig expr rendered

test_reservedAtOperatorVariableApplication :: Assertion
test_reservedAtOperatorVariableApplication =
  assertParsedStrippedDeclShapeRoundTrip defaultConfig "f = (@) 1 2"

test_reservedAtOperatorVariableInPatternSplice :: Assertion
test_reservedAtOperatorVariableInPatternSplice = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
      source =
        """
        _ = [[]
         | let $(@) `a` _ = []]
        """
  assertParsedStrippedDeclShapeRoundTrip config source

test_parenOperatorExprRejectsReservedOperators :: Assertion
test_parenOperatorExprRejectsReservedOperators =
  mapM_ assertRejected ["(->)", "(=>)", "(::)", "(|)", "(<-)", "(=)", "(..)"]
  where
    config = defaultConfig {parserExtensions = requiredExtensions}
    assertRejected source =
      case parseExpr config source of
        ParseErr {} -> pure ()
        ParseOk expr ->
          assertFailure
            ( "expected parse failure for "
                <> T.unpack source
                <> ", got: "
                <> show (shorthand (stripSourceSpans expr))
            )

test_prettyTypeAppAfterLayoutEndingFunction :: Assertion
test_prettyTypeAppAfterLayoutEndingFunction = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
      source =
        """
        (+) =
          0
            \\case
              0.0 ->
                ""#
           @(# _ | * #)
        """
  assertParsedStrippedDeclShapeRoundTrip config source

test_prettyTypeSigAfterLayoutEndingFunction :: Assertion
test_prettyTypeSigAfterLayoutEndingFunction = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
      source =
        """
        (:+) =
          [d|
            |]
            \\case
              _ ->
                '1'
           :: [a||]
        """
  assertParsedStrippedDeclShapeRoundTrip config source

test_prettyOperatorAfterLayoutDoBlock :: Assertion
test_prettyOperatorAfterLayoutDoBlock = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
      source =
        """
        (do
           let f x = \\case
                 -134 | (# #) <- 'n' -> 85.3)
        + (# | | | 0 #)
        """
  assertParsedStrippedExprShapeRoundTrip config source

test_prettySpliceRecordDotBase :: Assertion
test_prettySpliceRecordDotBase = do
  let config = defaultConfig {parserExtensions = [TemplateHaskell, OverloadedRecordDot, MagicHash]}
  assertParsedStrippedExprShapeRoundTrip config "($x#).adpE"

-- | GHC parses @$A.a.a@ as field access on the splice @$A.a@. Thus the
-- pretty printer must not add parentheses. A qualified constructor is
-- different: @$A.B.a@ is the splice of the name @A.B.a@.
test_prettyQualifiedVarSpliceRecordDotBase :: Assertion
test_prettyQualifiedVarSpliceRecordDotBase = do
  let config = defaultConfig {parserExtensions = [TemplateHaskell, OverloadedRecordDot]}
      field = qualifyName Nothing (mkUnqualifiedName NameVarId "a")
      splice name = ETHSplice (EVar name)
      varExpr = EGetField (splice (qualifyName (Just "A") (mkUnqualifiedName NameVarId "a"))) field
      conExpr = EGetField (splice (qualifyName (Just "A") (mkUnqualifiedName NameConId "B"))) field
      typedExpr = EGetField (ETHTypedSplice (EVar (qualifyName (Just "A") (mkUnqualifiedName NameVarId "a")))) field
  assertEqual "qualified variable splice" "$A.a.a" (renderPretty varExpr)
  assertExprRenderingRoundTrip config varExpr (renderPretty varExpr)
  assertEqual "qualified typed variable splice" "$$A.a.a" (renderPretty typedExpr)
  assertExprRenderingRoundTrip config typedExpr (renderPretty typedExpr)
  assertEqual "qualified constructor splice" "($A.B).a" (renderPretty conExpr)
  assertExprRenderingRoundTrip config conExpr (renderPretty conExpr)

test_prettyNegatedOpenEndedSectionLhs :: Assertion
test_prettyNegatedOpenEndedSectionLhs = do
  let config = defaultConfig {parserExtensions = [BlockArguments]}
      source =
        """
        ((-(""
          (if 'N' then () else ())))
         `a`)
        """
  assertParsedStrippedExprShapeRoundTrip config source

test_prettyNegatedOpenEndedTypeSigBody :: Assertion
test_prettyNegatedOpenEndedTypeSigBody = do
  let config = defaultConfig {parserExtensions = [BlockArguments, MagicHash, UnboxedTuples]}
      source =
        """
        -((# #)
          (if ""# then [] else (+)))
         :: C
        """
  assertParsedStrippedExprShapeRoundTrip config source

test_commandLambdaRhsBeforeFollowingInfixParens :: Assertion
test_commandLambdaRhsBeforeFollowingInfixParens = do
  let plusName = qualifyName Nothing (mkUnqualifiedName NameVarSym "+")
      aName = qualifyName Nothing (mkUnqualifiedName NameVarId "a")
      arrApp op = CmdArrApp (EList []) op (EList [])
      command =
        CmdInfix
          ( CmdInfix
              (arrApp HsHigherOrderApp)
              plusName
              (CmdLam [PWildcard] (arrApp HsFirstOrderApp))
          )
          aName
          (arrApp HsFirstOrderApp)
      decl =
        DeclValue
          ( PatternBind
              NoMultiplicityTag
              PWildcard
              (UnguardedRhs noSourceSpan (EProc PWildcard command) Nothing)
          )
      rendered = renderPretty decl
  case validateParser "<test>" GHC2024Edition (map EnableExtension requiredExtensions) rendered of
    Nothing -> pure ()
    Just err ->
      assertFailure ("expected pretty-printed command to validate, got:\n" <> show err <> "\nRendered:\n" <> T.unpack rendered)

test_prettyRecordDotTHSpliceBase :: Assertion
test_prettyRecordDotTHSpliceBase = do
  let config = defaultConfig {parserExtensions = [TemplateHaskell, MagicHash, OverloadedRecordDot]}
  assertParsedStrippedExprShapeRoundTrip config "($q#).j7Msfc"
  assertParsedStrippedExprShapeRoundTrip config "($$q#).j7Msfc"

test_compactExplicitTypeNamespaceTHSplicesReject :: Assertion
test_compactExplicitTypeNamespaceTHSplicesReject = do
  let config = defaultConfig {parserExtensions = [ExplicitNamespaces, TemplateHaskell, UnboxedSums, ViewPatterns]}
  case parseExpr config "$type _" of
    ParseErr {} -> pure ()
    ParseOk expr -> assertFailure ("expected compact type splice expression to fail, got: " <> show (shorthand (stripSourceSpans expr)))
  case parsePattern config "$type _" of
    ParseErr {} -> pure ()
    ParseOk pat -> assertFailure ("expected compact type splice pattern to fail, got: " <> show (shorthand (stripSourceSpans pat)))
  case parsePattern config "(# | $type _ {} -> _ #)" of
    ParseErr {} -> pure ()
    ParseOk pat -> assertFailure ("expected compact type splice view pattern to fail, got: " <> show (shorthand (stripSourceSpans pat)))
  assertParsedStrippedExprShapeRoundTrip config "$(type _)"
  assertParsedStrippedPatternShapeRoundTrip config "(# | $(type _) {} -> _ #)"

test_parenthesesInsertion :: Assertion
test_parenthesesInsertion = do
  let config =
        defaultConfig
          { parserExtensions =
              [ TemplateHaskell,
                MagicHash,
                OverloadedRecordDot,
                Arrows,
                BlockArguments,
                QuasiQuotes,
                ViewPatterns,
                UnboxedSums,
                MultiWayIf,
                QualifiedDo,
                ParallelListComp,
                TransformListComp
              ]
          }
  assertParsedStrippedExprShapeRoundTrip config "- (- 10)"
  assertParsedStrippedExprShapeRoundTrip config "a + (b + c)"
  assertParsedStrippedExprShapeRoundTrip config "(' (+)).a"
  assertParsedStrippedExprShapeRoundTrip config "(A.+).a"
  assertParsedStrippedExprShapeRoundTrip config "[t| (_ :: _) |]"
  assertParsedStrippedExprShapeRoundTrip config "[p| _ |] (proc _ -> () -<< a)"
  assertParsedStrippedPatternShapeRoundTrip config "(# | proc _ -> [] -< [] -> _ #)"
  assertParsedStrippedPatternShapeRoundTrip config "(:+) {a = [let a = () in [] ..] -> _}"
  assertParsedStrippedPatternShapeRoundTrip config "C {a = proc _ -> do ([] -<< []) + case [] of _ -> [] -<< [] -> _}"
  assertParsedStrippedPatternShapeRoundTrip config "(proc _ -> (if [] then [] -<< [] else [] -<< []) + case [] of _ -> [] -< [] -> _)"
  assertParsedStrippedDeclShapeRoundTrip config "a = ((if | [] -> []) :: _,)"
  assertParsedStrippedPatternShapeRoundTrip config "((A.do (if | [] -> []) :: _) -> _)"
  assertParsedStrippedDeclShapeRoundTrip config "_ = ([] + - let _ = [] in []) :: _"
  assertParsedStrippedPatternShapeRoundTrip config "C {a = [[] | then [] by [] | then [] + [] by []] -> _}"
  assertParsedStrippedExprShapeRoundTrip config "let ((:+) :: _) = [] in []"

test_thTypeQuoteBeforeConstraintExprSig :: Assertion
test_thTypeQuoteBeforeConstraintExprSig = do
  let config = defaultConfig {parserExtensions = [TemplateHaskell, QuasiQuotes]}
      source :: Text
      source = "x = [t| C |] :: (:+) => ()"
  case parseDecl config source of
    ParseOk _ -> pure ()
    ParseErr bundle ->
      assertFailure ("expected parse success for " <> T.unpack source <> "\n" <> formatParseErrors "<test>" Nothing bundle)

test_viewExprAppliedTypeSigParens :: Assertion
test_viewExprAppliedTypeSigParens = do
  let config = defaultConfig {parserExtensions = [BlockArguments, DataKinds, ViewPatterns]}
      source =
        """
        (([]
          (if a then a else []
           :: 'C -> C))
         -> C)
        """
  assertParsedStrippedPatternShapeRoundTrip config source

test_declHeadBinderKindParens :: Assertion
test_declHeadBinderKindParens =
  mapM_
    (assertParsedStrippedDeclShapeRoundTrip defaultConfig {parserExtensions = requiredExtensions})
    [ "data T (a :: F (G b)) = C",
      "data (a :: F (G b)) :+: (c :: F (G d)) = C",
      "newtype T (a :: F (G b)) = C a",
      "type T (a :: F (G b)) = a",
      "class C (a :: F (G b))",
      "type family T (a :: F (G b))",
      "data family T (a :: F (G b))",
      "type family T a where { forall (a :: F (G b)). T a = a }",
      "type instance forall (a :: F (G b)). T a = a",
      "data instance forall (a :: F (G b)). T a = C",
      "instance forall (a :: F (G b)). C a",
      "deriving instance forall (a :: F (G b)). C (T a)",
      "data T where { C :: forall (a :: F (G b)). T a }",
      "data T where { C :: forall (a :: F (G b)). { f :: a } -> T a }"
    ]

test_viewExprMultiWayIfTypeSigParens :: Assertion
test_viewExprMultiWayIfTypeSigParens = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
      source =
        """
        (# (if | let {  }
                ->
                 'G'
                  :: *)
              -> 0
             | 
             |  #) =
          [(\\cases {  }) ..]
        """
  assertParsedStrippedDeclShapeRoundTrip config source

test_viewExprInfixLambdaCasesParens :: Assertion
test_viewExprInfixLambdaCasesParens = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
      source =
        """
        _ = \\cases
              (([] `a` []) -> _) ->
                []
        """
  assertParsedStrippedDeclShapeRoundTrip config source
  assertParsedStrippedDeclShapeRoundTrip config "_ = [] where _ `a` (((\\case _ -> []) + []) -> _) = []"
  assertParsedStrippedDeclShapeRoundTrip config "_ = [] where ((do [] `a` []) -> _) = []"
  assertParsedStrippedPatternShapeRoundTrip config "(((if | [] -> []) `a` []) -> _)"

test_prettyLongRecordBreaksAfterCommas :: Assertion
test_prettyLongRecordBreaksAfterCommas =
  assertParsedModulePrettyContains
    "module M where\nr = R {fieldOne = valueOne, fieldTwo = valueTwo, fieldThree = valueThree, fieldFour = valueFour}\n"
    "r = R {fieldOne = valueOne,\n  fieldTwo = valueTwo,\n  fieldThree = valueThree,\n  fieldFour = valueFour}"

test_prettyLongApplicationFillsArguments :: Assertion
test_prettyLongApplicationFillsArguments =
  assertParsedModulePrettyContains
    "module M where\nf = someFunction argumentOne argumentTwo argumentThree argumentFour argumentFive argumentSix\n"
    "f = someFunction argumentOne argumentTwo argumentThree argumentFour argumentFive\n  argumentSix"

test_prettyLongTypeSignatureBreaksArrows :: Assertion
test_prettyLongTypeSignatureBreaksArrows =
  assertParsedModulePrettyContains
    "module M where\nf :: FirstArgumentType -> SecondArgumentType -> ThirdArgumentType -> FourthArgumentType -> ResultType\n"
    "f :: FirstArgumentType\n  -> SecondArgumentType\n  -> ThirdArgumentType\n  -> FourthArgumentType\n  -> ResultType"

test_prettyLongDataDeclBreaksConstructors :: Assertion
test_prettyLongDataDeclBreaksConstructors =
  assertParsedModulePrettyContains
    "module M where\ndata Colour = Red | Green | Blue | Cyan | Magenta | Yellow | Black | White deriving (Eq, Show)\n"
    "data Colour\n  = Red\n  | Green\n  | Blue\n  | Cyan\n  | Magenta\n  | Yellow\n  | Black\n  | White\n  deriving (Eq, Show)"

test_prettyLongImportListFills :: Assertion
test_prettyLongImportListFills =
  assertParsedModulePrettyContains
    "module M where\nimport Data.List (sortBy, groupBy, intercalate, isPrefixOf, isSuffixOf, partition)\n"
    "import Data.List (sortBy, groupBy, intercalate, isPrefixOf, isSuffixOf,\n  partition)"

test_prettyLongInstanceHeadBreaksContext :: Assertion
test_prettyLongInstanceHeadBreaksContext =
  assertParsedModulePrettyContains
    "module M where\ninstance (Show a, Show b, Show c, Show d) => Show (VeryLongTypeName a b c d) where\n  show _ = \"\"\n"
    "instance (Show a, Show b, Show c, Show d)\n  => Show (VeryLongTypeName a b c d) where"

test_viewExprBlockInfixLhsNoParens :: Assertion
test_viewExprBlockInfixLhsNoParens = do
  let source =
        """
        {-# LANGUAGE ViewPatterns #-}
        module M where
        f [case [] of {  }
          + []
           -> _] = []
        """
      expected =
        """
        f [case [] of {  } + [] -> _] = []
        """
  assertParsedModulePrettyContains source expected

test_viewExprBlockArgumentNoParens :: Assertion
test_viewExprBlockArgumentNoParens = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
      source =
        """
        (# []
               if | let {  }
                      ->
                       []
               []
              -> _
             |  #)
        """
  assertParsedStrippedPatternShapeRoundTrip config source

test_viewExprMultiWayIfAppInfixLhsNoParens :: Assertion
test_viewExprMultiWayIfAppInfixLhsNoParens = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
      source =
        """
        (# []
               if | []
                      ->
                       []
             + []
              -> _
             |  #)
        """
  assertParsedStrippedPatternShapeRoundTrip config source

test_viewExprNonfinalLetBlockArgumentParens :: Assertion
test_viewExprNonfinalLetBlockArgumentParens = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
  assertParsedStrippedExprShapeRoundTrip
    config
    """
    do
      ([]
          let _ = []
            in []
          []
         -> _) <- []
      []
    """

test_viewExprNonfinalProcBlockArgumentParens :: Assertion
test_viewExprNonfinalProcBlockArgumentParens = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
      source = "([] (proc _ -> [] -<< []) [] -> _)"
  assertParsedStrippedPatternShapeRoundTrip config source

test_viewExprArrowCommandTypeSigRhsParens :: Assertion
test_viewExprArrowCommandTypeSigRhsParens = do
  let config = defaultConfig {parserExtensions = [Arrows, MagicHash, QuasiQuotes, ViewPatterns]}
      source =
        """
        ((proc a -> () -<< ('7'#
         :: [a||]))
         -> C {})
        """
  assertParsedStrippedPatternShapeRoundTrip config source

test_viewExprNegatedTypeSigParens :: Assertion
test_viewExprNegatedTypeSigParens = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
      source =
        """
        _ = []
            where
              ((- \\ _ -> []
                    :: _
                 -> _)
               -> _) + _ = []
        """
  assertParsedStrippedDeclShapeRoundTrip config source

test_typedViewExprPrettyLayout :: Assertion
test_typedViewExprPrettyLayout = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
  assertParsedStrippedExprShapeRoundTrip
    config
    """
    do
      (([]
        :: _)
       -> _) <- []
      []
    """
  assertParsedStrippedPatternShapeRoundTrip
    config
    """
     ((if | let _ = []
             ->
              []
      :: _)
    -> _)
    """

test_tupleClassicIfViewExprTypeSigParens :: Assertion
test_tupleClassicIfViewExprTypeSigParens = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
  assertParsedStrippedPatternShapeRoundTrip
    config
    """
    (_, ((if [] then [] else []
          :: _)
         -> _))
    """

test_recordFieldViewExprTypeSigParens :: Assertion
test_recordFieldViewExprTypeSigParens = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
      source =
        """
        _ = []
            where
              _ `a` (:+) {a = ((if [] then [] else []
                               :: _)
                              -> _)} = []
        """
  assertParsedStrippedDeclShapeRoundTrip config source
  assertParsedStrippedPatternShapeRoundTrip
    config
    """
    C {a = (,
              if | []
                     ->
                      []
              :: _)
     -> _}
    """

test_signatureTypeParserRejectsBareKindSignature :: Assertion
test_signatureTypeParserRejectsBareKindSignature = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
  case parseSignatureType config "_ :: _" of
    ParseErr {} -> pure ()
    ParseOk ty ->
      assertFailure ("expected parse failure, got: " <> show (shorthand (stripSourceSpans ty)))

test_signatureTypeParserParsesParenthesizedKindSignature :: Assertion
test_signatureTypeParserParsesParenthesizedKindSignature = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
  case parseSignatureType config "(_ :: _)" of
    ParseOk ty ->
      assertEqual "parenthesized kind signature" (TParen (TKindSig TWildcard TWildcard)) (stripSourceSpans ty)
    ParseErr bundle ->
      assertFailure ("expected parse success for parenthesized kind signature\n" <> formatParseErrors "<test>" Nothing bundle)

test_signatureTypeParserParsesDelimitedKindSignature :: Assertion
test_signatureTypeParserParsesDelimitedKindSignature = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
  case parseSignatureType config "[_ :: _]" of
    ParseOk ty ->
      assertEqual "delimited kind signature" (TList Unpromoted [TKindSig TWildcard TWildcard]) (stripSourceSpans ty)
    ParseErr bundle ->
      assertFailure ("expected parse success for delimited kind signature\n" <> formatParseErrors "<test>" Nothing bundle)

test_typeParserRejectsNestedBareDelimitedKindSignature :: Assertion
test_typeParserRejectsNestedBareDelimitedKindSignature = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
  case parseType config "[_ :: _ :: _]" of
    ParseErr {} -> pure ()
    ParseOk ty ->
      assertFailure ("expected parse failure, got: " <> show (shorthand (stripSourceSpans ty)))

test_signatureTypeParserRejectsAppArgBareKindSignature :: Assertion
test_signatureTypeParserRejectsAppArgBareKindSignature = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
  case parseSignatureType config "_ _ :: _" of
    ParseErr {} -> pure ()
    ParseOk ty ->
      assertFailure ("expected parse failure, got: " <> show (shorthand (stripSourceSpans ty)))

test_signatureTypeParserParsesAppArgParenthesizedKindSignature :: Assertion
test_signatureTypeParserParsesAppArgParenthesizedKindSignature = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
  case parseSignatureType config "_ (_ :: _)" of
    ParseOk ty ->
      assertEqual "parenthesized app argument kind signature" (TApp TWildcard (TParen (TKindSig TWildcard TWildcard))) (stripSourceSpans ty)
    ParseErr bundle ->
      assertFailure ("expected parse success for parenthesized app argument kind signature\n" <> formatParseErrors "<test>" Nothing bundle)

test_signatureTypeParserRejectsImplicitParamBareKindSignature :: Assertion
test_signatureTypeParserRejectsImplicitParamBareKindSignature = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
  case parseSignatureType config "?a :: _ :: _" of
    ParseErr {} -> pure ()
    ParseOk ty ->
      assertFailure ("expected parse failure, got: " <> show (shorthand (stripSourceSpans ty)))

test_typeParserRejectsBareImplicitParamContextAppArg :: Assertion
test_typeParserRejectsBareImplicitParamContextAppArg = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
  case parseType config "_ => (_, (:+) ?a :: _) => _" of
    ParseErr {} -> pure ()
    ParseOk ty ->
      assertFailure ("expected parse failure, got: " <> show (shorthand (stripSourceSpans ty)))

test_typeParserRejectsBareContextResultKindSignatureBeforeOuterKindSignature :: Assertion
test_typeParserRejectsBareContextResultKindSignatureBeforeOuterKindSignature = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
  case parseType config "_ => _ :: _ :: _" of
    ParseErr {} -> pure ()
    ParseOk ty ->
      assertFailure ("expected parse failure, got: " <> show (shorthand (stripSourceSpans ty)))
  case parseDecl config "type X = _ => _ :: _ :: _" of
    ParseErr {} -> pure ()
    ParseOk decl ->
      assertFailure ("expected parse failure, got: " <> show (shorthand (stripSourceSpans decl)))

test_typeParserParsesParenthesizedContextResultKindSignatureBeforeOuterKindSignature :: Assertion
test_typeParserParsesParenthesizedContextResultKindSignatureBeforeOuterKindSignature = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
  case parseType config "_ => (_ :: _) :: _" of
    ParseOk {} -> pure ()
    ParseErr bundle ->
      assertFailure ("expected parse success for parenthesized context result kind signature\n" <> formatParseErrors "<test>" Nothing bundle)
  case parseDecl config "type X = _ => (_ :: _) :: _" of
    ParseOk {} -> pure ()
    ParseErr bundle ->
      assertFailure ("expected parse success for parenthesized context result kind signature declaration\n" <> formatParseErrors "<test>" Nothing bundle)

test_declParserRejectsBareKindSignature :: Assertion
test_declParserRejectsBareKindSignature = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
  case parseDecl config "x :: _ :: _" of
    ParseErr {} -> pure ()
    ParseOk decl ->
      assertFailure ("expected parse failure, got: " <> show (shorthand (stripSourceSpans decl)))

test_typeParserParsesBareKindSignature :: Assertion
test_typeParserParsesBareKindSignature = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
  case parseType config "_ :: _" of
    ParseOk ty ->
      assertEqual "type kind signature" (TKindSig TWildcard TWildcard) (stripSourceSpans ty)
    ParseErr bundle ->
      assertFailure ("expected parse success for type kind signature\n" <> formatParseErrors "<test>" Nothing bundle)

test_standaloneKindSignatureForallBodyKindSigParens :: Assertion
test_standaloneKindSignatureForallBodyKindSigParens = do
  let decl =
        DeclStandaloneKindSig
          (mkUnqualifiedName NameConSym ":+")
          ( TForall
              ForallTelescope
                { forallTelescopeVisibility = ForallInvisible,
                  forallTelescopeBinders =
                    [ TyVarBinder
                        noSourceSpan
                        "a"
                        (Just TWildcard)
                        TyVarBSpecified
                        TyVarBVisible
                    ]
                }
              (TKindSig TWildcard TWildcard)
          )
      source = renderStrict (layoutPretty defaultLayoutOptions (pretty (addDeclParens decl)))
  assertEqual "standalone kind signature source" "type (:+) :: forall (a :: _). (_ :: _)" source

test_typeParensNestedContextKindSignatureIsPreserved :: Assertion
test_typeParensNestedContextKindSignatureIsPreserved = do
  let ty = TContext [TWildcard] (TContext [TWildcard] (TKindSig TWildcard TWildcard))
      expected = TContext [TWildcard] (TContext [TWildcard] (TParen (TKindSig TWildcard TWildcard)))
  assertEqual "nested context body" expected (addTypeParens ty)

test_shrunkDoExpressionsKeepFinalExpression :: Assertion
test_shrunkDoExpressionsKeepFinalExpression = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
      source =
        """
        do
          (([] :: _) -> _) <- []
          []
        """
  case parseExpr config source of
    ParseOk expr ->
      let invalidShrinks = [stmts | EDo stmts _ <- shrinkExpr expr, not (testDoStmtsEndInExpr stmts)]
       in assertEqual "invalid do-statement shrinks" [] invalidShrinks
    ParseErr bundle ->
      assertFailure ("expected parse success for " <> T.unpack source <> "\n" <> formatParseErrors "<test>" Nothing bundle)

test_transformListCompGroupByInfixRhsParens :: Assertion
test_transformListCompGroupByInfixRhsParens = do
  let config = defaultConfig {parserExtensions = [TransformListComp]}
  assertParsedStrippedDeclShapeRoundTrip config "_ = [[] | then group by ([] `a` - []) using []]"

test_transformListCompThenByLambdaCaseRhs :: Assertion
test_transformListCompThenByLambdaCaseRhs = do
  let config = defaultConfig {parserExtensions = [LambdaCase, TransformListComp]}
      source =
        """
        _ = [[] | let _ = [],
                  then [] `a` \\case
                    _ -> [] by []]
        """
  assertParsedStrippedDeclShapeRoundTrip config source

testDoStmtsEndInExpr :: [DoStmt Expr] -> Bool
testDoStmtsEndInExpr stmts =
  case reverse stmts of
    stmt : _ -> testIsDoExprStmt stmt
    [] -> False

testIsDoExprStmt :: DoStmt Expr -> Bool
testIsDoExprStmt stmt =
  case peelDoStmtSourceSpan stmt of
    DoExpr {} -> True
    _ -> False

test_arrowCommandLhsLambdaCaseParens :: Assertion
test_arrowCommandLhsLambdaCaseParens = do
  let config = defaultConfig {parserExtensions = [Arrows, BlockArguments, LambdaCase]}
      source =
        """
        0 =
          proc a -> ([]
            \\case
              C ->
                []) -< ()
        """
  assertParsedStrippedDeclShapeRoundTrip config source

test_arrowCommandLhsMdoParens :: Assertion
test_arrowCommandLhsMdoParens = do
  let config = defaultConfig {parserExtensions = requiredExtensions}
      source =
        """
        (:+) =
          proc a -> (()
            + mdo
                "nerEAot"#) -< ()
        """
  assertParsedStrippedDeclShapeRoundTrip config source

test_arrowCommandLhsLambdaCasesParens :: Assertion
test_arrowCommandLhsLambdaCasesParens = do
  let config = defaultConfig {parserExtensions = [Arrows, BlockArguments, LambdaCase]}
      source =
        """
        0 =
          proc a -> ([]
            \\cases
              C ->
                []) -< ()
        """
  assertParsedStrippedDeclShapeRoundTrip config source

test_roundtripDiffIsMinimal :: Assertion
test_roundtripDiffIsMinimal =
  let before =
        T.unlines
          [ "data CtOrigin",
            "  = forall (p :: Pass). (OutputableBndrId p) =>",
            "    ExpectedFunTySyntaxOp !CtOrigin !(HsExpr (GhcPass p)) |",
            "    ExpectedFunTyViewPat !(HsExpr GhcRn) |",
            "    forall (p :: Pass). Outputable (HsExpr (GhcPass p)) =>",
            "    Thing"
          ]
      rendered =
        T.unlines
          [ "data CtOrigin",
            "  = forall p. (OutputableBndrId p) =>",
            "    ExpectedFunTySyntaxOp !CtOrigin !(HsExpr (GhcPass p)) |",
            "    ExpectedFunTyViewPat !(HsExpr GhcRn) |",
            "    forall p. Outputable (HsExpr (GhcPass p)) =>",
            "    Thing"
          ]
      expected =
        Just
          ( T.unlines
              [ "@@ line 2 @@",
                "-   = forall (p :: Pass). (OutputableBndrId p) =>",
                "+   = forall p. (OutputableBndrId p) =>",
                "-     forall (p :: Pass). Outputable (HsExpr (GhcPass p)) =>",
                "+     forall p. Outputable (HsExpr (GhcPass p)) =>"
              ]
          )
   in assertEqual "minimal diff" expected (formatDiff before rendered)

test_associatedDataFamilyOperatorName :: Assertion
test_associatedDataFamilyOperatorName = do
  let source = T.unlines ["{-# LANGUAGE TypeFamilies #-}", "{-# LANGUAGE TypeOperators #-}", "class C a where", "  data (:*:) a"]
      expectedName = mkUnqualifiedName NameConSym ":*:"
  case parseModule defaultConfig source of
    ([], modu) ->
      case map peelDeclSourceSpan (moduleDecls modu) of
        [ DeclClass ClassDecl {classDeclItems = [ClassItemSourceSpan _ (ClassItemDataFamilyDecl dataFamilyDecl)]}
          ]
            | stripSourceSpans (binderHeadName (dataFamilyDeclHead dataFamilyDecl)) == expectedName,
              map tyVarBinderName (binderHeadParams (dataFamilyDeclHead dataFamilyDecl)) == ["a"],
              isNothing (dataFamilyDeclKind dataFamilyDecl) ->
                pure ()
        other ->
          assertFailure ("expected associated data family operator declaration, got: " <> show other)
    (errs, _) ->
      assertFailure ("expected associated data family operator declaration to parse, got: " <> show errs)

test_associatedDataFamilyInfixOperatorName :: Assertion
test_associatedDataFamilyInfixOperatorName = do
  let source = T.unlines ["{-# LANGUAGE TypeFamilies #-}", "{-# LANGUAGE TypeOperators #-}", "class C a where", "  data a :*: b"]
      expectedName = mkUnqualifiedName NameConSym ":*:"
  case parseModule defaultConfig source of
    ([], modu) ->
      case map peelDeclSourceSpan (moduleDecls modu) of
        [ DeclClass ClassDecl {classDeclItems = [ClassItemSourceSpan _ (ClassItemDataFamilyDecl dataFamilyDecl)]}
          ]
            | binderHeadForm (dataFamilyDeclHead dataFamilyDecl) == TypeHeadInfix,
              stripSourceSpans (binderHeadName (dataFamilyDeclHead dataFamilyDecl)) == expectedName,
              map tyVarBinderName (binderHeadParams (dataFamilyDeclHead dataFamilyDecl)) == ["a", "b"],
              isNothing (dataFamilyDeclKind dataFamilyDecl) ->
                pure ()
        other ->
          assertFailure ("expected infix associated data family operator declaration, got: " <> show other)
    (errs, _) ->
      assertFailure ("expected infix associated data family operator declaration to parse, got: " <> show errs)

prop_generatedDataFamilyInstancesCanIncludeInlineResultKinds :: Property
prop_generatedDataFamilyInstancesCanIncludeInlineResultKinds =
  let samples = sampleGen 6000 genDeclDataFamilyInst
      matching =
        [ decl
        | decl@(DeclDataFamilyInst DataFamilyInst {dataFamilyInstKind = Just _}) <- samples
        ]
   in counterexample ("expected at least one generated data family instance with inline result kind; sampled " <> show (length samples)) (not (null matching))

prop_generatedClassDeclsCanIncludeAssociatedDataFamilyOperators :: Property
prop_generatedClassDeclsCanIncludeAssociatedDataFamilyOperators =
  let samples = sampleGen 6000 genDeclClass
      prefixMatches =
        [ decl
        | decl@(DeclClass ClassDecl {classDeclItems}) <- samples,
          ClassItemDataFamilyDecl dataFamilyDecl <- map peelClassDeclItemSourceSpan classDeclItems,
          binderHeadForm (dataFamilyDeclHead dataFamilyDecl) == TypeHeadPrefix,
          let name = binderHeadName (dataFamilyDeclHead dataFamilyDecl),
          unqualifiedNameType name == NameConSym
        ]
      infixMatches =
        [ decl
        | decl@(DeclClass ClassDecl {classDeclItems}) <- samples,
          ClassItemDataFamilyDecl dataFamilyDecl <- map peelClassDeclItemSourceSpan classDeclItems,
          binderHeadForm (dataFamilyDeclHead dataFamilyDecl) == TypeHeadInfix,
          let name = binderHeadName (dataFamilyDeclHead dataFamilyDecl),
          let params = binderHeadParams (dataFamilyDeclHead dataFamilyDecl),
          unqualifiedNameType name == NameConSym
            && length params == 2
        ]
   in counterexample
        ( "expected generated class declarations to include prefix and infix associated data family operators; sampled "
            <> show (length samples)
            <> ", prefix matches="
            <> show (length prefixMatches)
            <> ", infix matches="
            <> show (length infixMatches)
        )
        (not (null prefixMatches) && not (null infixMatches))

prop_generatedAssociatedTypeFamiliesCanUseExplicitFamilyKeyword :: Property
prop_generatedAssociatedTypeFamiliesCanUseExplicitFamilyKeyword =
  let samples = sampleGen 6000 (arbitrary :: Gen Module)
      matching =
        [ tf
        | modu <- samples,
          DeclClass ClassDecl {classDeclItems} <- moduleDecls modu,
          ClassItemTypeFamilyDecl tf <- map peelClassDeclItemSourceSpan classDeclItems,
          typeFamilyDeclExplicitFamilyKeyword tf
        ]
   in counterexample
        ( "expected generated modules to include explicit associated type family syntax; sampled "
            <> show (length samples)
            <> ", matches="
            <> show (length matching)
        )
        (not (null matching))

prop_generatedClassDeclsCoverAllClassItemConstructors :: Property
prop_generatedClassDeclsCoverAllClassItemConstructors =
  let samples = sampleGen 6000 genDeclClass
      seen =
        Set.fromList
          [ showConstr (toConstr item)
          | DeclClass ClassDecl {classDeclItems} <- samples,
            item <- map peelClassDeclItemSourceSpan classDeclItems
          ]
      expected =
        Set.fromList
          [ ctor
          | ctor <- map showConstr (dataTypeConstrs (dataTypeOf (undefined :: ClassDeclItem))),
            ctor /= "ClassItemSourceSpan"
          ]
      missing = Set.toList (expected Set.\\ seen)
   in counterexample
        ( "expected generated class declarations to cover all class item constructors; missing "
            <> show missing
            <> ", sampled "
            <> show (length samples)
            <> " declarations"
        )
        (Set.null (expected Set.\\ seen))

prop_generatedModulesCanIncludeEmptyBundledImports :: Property
prop_generatedModulesCanIncludeEmptyBundledImports =
  let samples = sampleGen 6000 (arbitrary :: Gen Module)
      matching =
        [ modu
        | modu <- samples,
          any hasEmptyBundledImport (moduleImports modu)
        ]
   in counterexample
        ( "expected generated modules to include empty bundled imports; sampled "
            <> show (length samples)
            <> ", matches="
            <> show (length matching)
        )
        (not (null matching))
  where
    hasEmptyBundledImport decl =
      case importDeclSpec decl of
        Just spec -> any isEmptyBundledImportItem (importSpecItems spec)
        Nothing -> False
    isEmptyBundledImportItem item =
      case item of
        ImportSourceSpan _ sub -> isEmptyBundledImportItem sub
        ImportItemWith _ _ [] -> True
        _ -> False

prop_generatedTypeNamesSupportEmptyBundledImports :: Property
prop_generatedTypeNamesSupportEmptyBundledImports =
  let samples = sampleGen 512 genTypeName
      renderImport name = T.unlines ["module M where", "import A (" <> renderUnqualifiedName name <> "())"]
      failures =
        [ (name, err)
        | name <- samples,
          Just err <- [validateParser "GeneratedEmptyBundledImport.hs" Haskell2010Edition [] (renderImport name)]
        ]
   in counterexample
        ( unlines
            [ "expected generated type names to support empty bundled import syntax",
              "sample count: " <> show (length samples),
              "failure count: " <> show (length failures),
              unlines [T.unpack (renderUnqualifiedName name) <> ": " <> show err | (name, err) <- take 10 failures]
            ]
        )
        (null failures)

-- Each suffix must trigger the fallback without an earlier pattern prefix.
test_bindingPatternFallback :: Assertion
test_bindingPatternFallback =
  mapM_ check ["K !x", "K ~x", "K y@(Just z)", "x@(Just y)", "(id -> x)", "x :: Int", "(x, y)", "(-1)", "(:)", "(,)", "[x, y]"]
  where
    config = defaultConfig {parserExtensions = [BangPatterns, ViewPatterns, ScopedTypeVariables]}
    check source = case parsePattern config source of
      ParseErr errs -> assertFailure (formatParseErrors "<test>" (Just source) errs)
      ParseOk expected ->
        mapM_
          (checkContext (stripSourceSpans expected))
          [ "do { " <> source <> " <- xs; pure () }",
            "[() | " <> source <> " <- xs]",
            "case () of { _ | " <> source <> " <- xs -> () }"
          ]
    checkContext expected source = case parseExpr config source of
      ParseErr errs -> assertFailure (formatParseErrors "<test>" (Just source) errs)
      ParseOk expr -> case stripSourceSpans expr of
        EDo [DoBind pat _, DoExpr _] _ -> assertEqual (T.unpack source) expected pat
        EListComp _ [CompGen pat _] -> assertEqual (T.unpack source) expected pat
        ECase _ [CaseAlt _ _ (GuardedRhss _ [GuardedRhs _ [GuardPat pat _] _] Nothing)] ->
          assertEqual (T.unpack source) expected pat
        actual -> assertFailure ("unexpected binding structure: " <> show actual)
