{-# LANGUAGE OverloadedStrings #-}

module Test.Compat.Expr
  ( assertSameGhcAst,
    exprCompatTests,
    prop_exprCompat,
    sameGhcAstProperty,
  )
where

import Aihc.Parser qualified as Aihc
import Aihc.Parser.Compat
import Aihc.Parser.Compat.Internal.Testing (compatGhcExtensions, parseGhcLocatedExpr)
import Aihc.Parser.Parens (addExprParens)
import Aihc.Parser.Pretty ()
import Aihc.Parser.Syntax
import Data.Data (Data)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Types.SrcLoc (unLoc)
import GHC.Utils.Outputable (Outputable)
import Prettyprinter (Pretty (..), defaultLayoutOptions, layoutPretty)
import Prettyprinter.Render.Text (renderStrict)
import Test.Properties.Arb.Expr ()
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck qualified as QC

exprCompatTests :: TestTree
exprCompatTests =
  testGroup
    "expr"
    [ testGroup
        "examples"
        [ example "variable" (EVar "x"),
          example "integer" (EInt 42 TInteger "42"),
          example "decimal float" (EFloat (FloatValue 15 2 FloatBase10) TFractional "1.5e3"),
          example "decimal float with a very large exponent" (EFloat (FloatValue 15 (-100000000000) FloatBase10) TFractional "1.5e-99999999999"),
          example "hexadecimal float" (EFloat (FloatValue 24 (-1) FloatBase2) TFractional "0x1.8p3"),
          example "rational number" (EFloat (FloatRational 2) TFractional "2e0"),
          example "empty list" (EList []),
          example "unit tuple" (ETuple Boxed []),
          example "unboxed unit tuple" (ETuple Unboxed []),
          example "tuple section" (ETuple Boxed [Just (EVar "x"), Nothing]),
          example "unboxed sum" (EUnboxedSum 1 3 (EVar "x")),
          example "infix application" (EInfix (EVar "x") "+" (EVar "y")),
          example "left section" (ESectionL (EVar "x") "+"),
          example "right section" (ESectionR "+" (EVar "x")),
          example "lambda" (ELambdaPats [PVar "x"] (EVar "x")),
          example "lambda with or-pattern" (ELambdaPats [POr [PCon "Nothing" [] [], PCon "Just" [] [PWildcard]]] (EVar "x")),
          example "lambda-case" (ELambdaCase [CaseAlt noSourceSpan (PVar "x") (UnguardedRhs noSourceSpan (EVar "x") Nothing)]),
          example "do" (EDo [DoExpr (EVar "x")] DoPlain),
          example "mdo" (EDo [DoExpr (EVar "x")] DoMdo),
          example "qualified do" (EDo [DoExpr (EVar "x")] (DoQualified "M")),
          example "record construction" (ERecordCon "C" [RecordField "x" (EVar "y") False] False),
          example "record update" (ERecordUpd (EVar "r") [RecordField "x" (EVar "y") False]),
          example "type application" (ETypeApp (EVar "f") (TCon "Int" Unpromoted)),
          example "type signature" (ETypeSig (EVar "x") (TCon "Int" Unpromoted)),
          example "TH expression quote" (ETHExpQuote (EVar "x")),
          example "TH splice" (ETHSplice (EParen (EVar "x"))),
          example "record dot" (EGetField (EVar "r") "x"),
          example "record projection" (EGetFieldProjection ["x", "y"]),
          testCase "repeated infix application matches GHC" repeatedInfixParser
        ],
      QC.testProperty "generated expr converts to normalized GHC parsed AST" prop_exprCompat
    ]

repeatedInfixParser :: Assertion
repeatedInfixParser = do
  let source = "1 + 2 + 3"
  aihcExpr <-
    case Aihc.parseExpr Aihc.defaultConfig source of
      Aihc.ParseErr err -> assertFailure (Aihc.formatParseErrors "<compat-test>" (Just source) err)
      Aihc.ParseOk expr -> pure expr
  ghcExpr <-
    case parseGhcLocatedExpr compatGhcExtensions source of
      Left err -> assertFailure (T.unpack err)
      Right expr -> pure (unLoc expr)
  assertSameGhcAst source ghcExpr (toGhcHsExpr aihcExpr)

prop_exprCompat :: Expr -> QC.Property
prop_exprCompat expr =
  let parenthesized = addExprParens expr
      source = renderExpr parenthesized
   in QC.counterexample (T.unpack source) $
        case parseGhcLocatedExpr compatGhcExtensions source of
          Left err -> QC.counterexample (T.unpack err) False
          Right parsed -> sameGhcAstProperty source (unLoc parsed) (toGhcHsExpr parenthesized)

example :: TestName -> Expr -> TestTree
example label expr =
  testCase label $ do
    let parenthesized = addExprParens expr
        source = renderExpr parenthesized
    case parseGhcLocatedExpr compatGhcExtensions source of
      Left err -> assertFailure (T.unpack err <> "\nsource:\n" <> T.unpack source)
      Right parsed -> assertSameGhcAst source (unLoc parsed) (toGhcHsExpr parenthesized)

renderExpr :: Expr -> Text
renderExpr = renderStrict . layoutPretty defaultLayoutOptions . pretty

-- | Fail with a description of the first difference between the syntax tree of
-- GHC and the converted syntax tree.
assertSameGhcAst :: (Data a, Outputable a) => Text -> a -> a -> Assertion
assertSameGhcAst source expected actual =
  mapM_ (assertFailure . astMismatch source expected actual) (ghcAstDifference expected actual)

-- | The property version of 'assertSameGhcAst'.
sameGhcAstProperty :: (Data a, Outputable a) => Text -> a -> a -> QC.Property
sameGhcAstProperty source expected actual =
  case ghcAstDifference expected actual of
    Nothing -> QC.property True
    Just difference -> QC.counterexample (astMismatch source expected actual difference) False

astMismatch :: (Data a, Outputable a) => Text -> a -> a -> AstDifference -> String
astMismatch source expected actual difference =
  unlines
    [ T.unpack source,
      formatAstDifference "GHC" "aihc-parser" difference,
      show difference,
      "expected pretty: " <> renderGhcAst expected,
      "actual pretty: " <> renderGhcAst actual,
      "expected tree:",
      dumpGhcAst expected,
      "actual tree:",
      dumpGhcAst actual
    ]
