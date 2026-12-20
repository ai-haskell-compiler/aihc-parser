{-# LANGUAGE MultilineStrings #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Aihc.Parser (TraceEntry (..), defaultConfig, parseModuleWithTrace)
import Aihc.Parser.FlatLayout (parseLayoutModule)
import Aihc.Parser.FlatLayout.Syntax
import Aihc.Parser.Token (LexToken (..), LexTokenKind (..), TokenOrigin (..))
import Data.Text (Text)
import Data.Text qualified as T
import Test.QuickCheck
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

main :: IO ()
main =
  defaultMain $
    testGroup
      "flatparse layout prototype"
      [ testGroup "layout decisions" (map explicitCase explicitCases),
        testGroup "same layout as aihc-parser" (map sameLayoutCase (map snd explicitCases <> extraSamples)),
        testGroup "explicit braces round trip" (map roundTripCase (map snd explicitCases <> extraSamples)),
        testGroup "errors" (map errorCase errorCases),
        testProperty "explicit braces round trip for random syntax trees" prop_explicitRoundTrip
      ]

-- | A random syntax tree with explicit braces only, as text, parses to the
-- same syntax tree.
prop_explicitRoundTrip :: Property
prop_explicitRoundTrip =
  forAllShrink genModule shrinkModule $ \m ->
    let src = renderExplicit m
     in counterexample (T.unpack src) (parseLayoutModule src === Right m)

-- | Each source and its text with all layout made explicit.
explicitCases :: [(Text, Text)]
explicitCases =
  [ ( "{ f = let { x = 1 } in x }",
      "f = let x = 1 in x"
    ),
    ( "{ g = ( case x of { A -> 1 } , 2 ) }",
      "g = (case x of A -> 1, 2)"
    ),
    ( "{ main = do { a ; b } }",
      """
      main = do
        a
        b
      """
    ),
    ( "{ main = ( do { a ; b } ) }",
      """
      main = (do a
                 b)
      """
    ),
    ( "{ f x = case x of { A -> 1 ; B -> 2 } where { y = 3 } }",
      """
      f x = case x of
        A -> 1
        B -> 2
        where y = 3
      """
    ),
    ( "{ f = case a of { X -> case b of { Y -> 1 } ; Z -> 2 } }",
      """
      f = case a of
        X -> case b of
          Y -> 1
        Z -> 2
      """
    ),
    ( "{ main = do { if c ; then a ; else b } }",
      """
      main = do
        if c
        then a
        else b
      """
    ),
    ( "{ f = let { } in 1 }",
      "f = let in 1"
    ),
    ( "{ main = do { a } + b }",
      """
      main = do
        a
        + b
      """
    ),
    ( "{ f x | x = 1 | y = 2 where { y = 3 } }",
      """
      f x
        | x = 1
        | y = 2
        where
          y = 3
      """
    ),
    ( "module M where { f = 1 ; g = 2 }",
      """
      module M where
      f = 1
      g = 2
      """
    ),
    ( "{ f = 1 ; g = do { x <- a ; let { y = x } ; b y } }",
      "f = 1; g = do { x <- a; let { y = x }; b y }"
    ),
    ( "{ f = let { a = 1 ; b = 2 } in a + b }",
      """
      f = let a = 1
              b = 2
          in a + b
      """
    ),
    ( "{ f = \\ x -> do { x } ` seq ` y }",
      """
      f = \\x -> do x
        `seq` y
      """
    )
  ]

-- | More sources for the comparison with aihc-parser.
extraSamples :: [Text]
extraSamples =
  [ """
    f = a
      + b
    """,
    """
    f = [case x of A -> 1, 2, 3]
    """,
    """
    f = let x = 1; y = 2 in (x, y)
    """,
    """
    main = do
      x <- getLine
      let y = x
          z = y
      case z of
        Just w -> print w
        Nothing -> pure ()
      pure ()
    """,
    """
    f = do do a
    g = 2
    """
  ]

-- | Each source and the error of the prototype.
errorCases :: [(Text, Text)]
errorCases =
  [ -- A virtual semicolon at 'B' stops the expression after '->'. The parser
    -- has committed to the alternative, thus the error is at 'B'.
    ( """
      f x = case x of
        A ->
        B -> 2
      """,
      "3:3: unexpected 'B', expecting an expression"
    ),
    -- The 'y' closes the do block, and then nothing can continue the
    -- expression.
    ( """
      f = do
        x
       y
      """,
      "3:2: unexpected 'y', expecting a declaration or end of input"
    ),
    ( "f = (1, 2",
      "1:10: unexpected end of input, expecting ')' or ','"
    )
  ]

explicitCase :: (Text, Text) -> TestTree
explicitCase (expected, src) =
  testCase (T.unpack (firstLine src)) $
    case parseLayoutModule src of
      Left err -> assertFailure (T.unpack err)
      Right m -> renderExplicit m @?= expected

sameLayoutCase :: Text -> TestTree
sameLayoutCase src =
  testCase (T.unpack (firstLine src)) $ do
    m <- parseOrFail src
    case parseModuleWithTrace defaultConfig src of
      ([], _, trace) -> normalize (traceTokens trace) @?= normalize (layoutTokens m)
      (errs, _, _) -> assertFailure ("aihc-parser rejects the source: " <> show errs)

roundTripCase :: Text -> TestTree
roundTripCase src =
  testCase (T.unpack (firstLine src)) $ do
    m <- parseOrFail src
    m' <- parseOrFail (renderExplicit m)
    m' @?= eraseLayoutKinds m

errorCase :: (Text, Text) -> TestTree
errorCase (src, expected) =
  testCase (T.unpack expected) $
    case parseLayoutModule src of
      Left err -> err @?= expected
      Right m -> assertFailure ("unexpected parse: " <> T.unpack (renderExplicit m))

parseOrFail :: Text -> IO Module
parseOrFail src =
  case parseLayoutModule src of
    Left err -> assertFailure (T.unpack err)
    Right m -> pure m

firstLine :: Text -> Text
firstLine = T.takeWhile (/= '\n')

traceTokens :: [TraceEntry] -> [LayoutToken]
traceTokens entries =
  [ case lexTokenOrigin tok of
      InsertedLayout -> VirtualToken (lexTokenText tok)
      FromSource -> RealToken (lexTokenText tok)
  | TraceEntry {traceToken = tok} <- entries,
    lexTokenKind tok /= TkEOF
  ]

-- | Remove the semicolons of empty items. The Haskell Report inserts a
-- virtual semicolon before a token such as @where@ at the indentation of a
-- block, and then closes the block. The syntax tree does not keep empty
-- items.
normalize :: [LayoutToken] -> [LayoutToken]
normalize = dropAfterOpen . reverse . dropBeforeClose . reverse
  where
    isSemi t = t == RealToken ";" || t == VirtualToken ";"
    isOpen t = t == RealToken "{" || t == VirtualToken "{"
    isClose t = t == RealToken "}" || t == VirtualToken "}"
    -- The list is reversed: drop a semicolon that comes just before a
    -- close brace or another semicolon.
    dropBeforeClose (t : s : rest)
      | (isClose t || isSemi t) && isSemi s = dropBeforeClose (t : rest)
    dropBeforeClose (t : rest) = t : dropBeforeClose rest
    dropBeforeClose [] = []
    dropAfterOpen (t : s : rest)
      | isOpen t && isSemi s = dropAfterOpen (t : rest)
    dropAfterOpen (t : rest) = t : dropAfterOpen rest
    dropAfterOpen [] = []

-------------------------------------------------------------------------------
-- Generators
--
-- The generators make only syntax trees that 'renderExplicit' can show
-- without extra parentheses: an operand of an operator and an argument of an
-- application are atoms or applications, and a constructor pattern with
-- arguments is in parentheses where an atomic pattern is necessary.

genModule :: Gen Module
genModule = do
  name <- elements [Nothing, Just "M", Just "Data.M"]
  Module name <$> genBlock genDecl

genBlock :: Gen a -> Gen (Block a)
genBlock gen = sized $ \n -> do
  k <- chooseInt (0, min 3 (n `div` 4))
  xs <- vectorOf k (scale (`div` (k + 1)) gen)
  pure (Block Explicit xs (replicate (max 0 (k - 1)) SepExplicit))

genDecl :: Gen Decl
genDecl = do
  name <- genVarName
  pats <- resize 2 (listOf genAPat)
  Decl name pats <$> genRhs <*> genWhere

genWhere :: Gen (Maybe (Block Decl))
genWhere = sized $ \n ->
  if n < 4 then pure Nothing else frequency [(3, pure Nothing), (1, Just <$> scale (`div` 2) (genBlock genDecl))]

genRhs :: Gen Rhs
genRhs =
  oneof
    [ Plain <$> genExp,
      Guarded <$> resize 2 (listOf1 ((,) <$> scale (`div` 2) genExp <*> scale (`div` 2) genExp))
    ]

genExp :: Gen Exp
genExp = sized $ \n ->
  if n <= 1
    then genAtom
    else
      frequency
        [ (3, genOperand),
          (2, Infix <$> genOperand <*> resize 2 (listOf1 ((,) <$> genOp <*> genOperand))),
          (1, Lambda <$> resize 2 (listOf1 genAPat) <*> smaller genExp),
          (1, Let <$> smaller (genBlock genDecl) <*> smaller genExp),
          (1, If <$> smaller genExp <*> genSep <*> smaller genExp <*> genSep <*> smaller genExp),
          (1, Case <$> smaller genExp <*> smaller (genBlock genAlt)),
          (1, Do <$> smaller (genBlock genStmt))
        ]
  where
    genSep = elements [Nothing, Just SepExplicit]

smaller :: Gen a -> Gen a
smaller = scale (`div` 3)

-- | An application or an atom.
genOperand :: Gen Exp
genOperand =
  frequency
    [ (3, genAtom),
      (1, App <$> genAtom <*> resize 2 (listOf1 genAtom))
    ]

genAtom :: Gen Exp
genAtom = sized $ \n ->
  if n <= 1
    then oneof [Var <$> genVarName, Con <$> genConName, Lit <$> genLit]
    else
      frequency
        [ (4, oneof [Var <$> genVarName, Con <$> genConName, Lit <$> genLit]),
          (1, Paren <$> smaller genExp),
          (1, Tuple <$> oneof [pure [], resize 3 ((\a b cs -> a : b : cs) <$> smaller genExp <*> smaller genExp <*> listOf (smaller genExp))]),
          (1, List <$> resize 3 (listOf (smaller genExp)))
        ]

genOp :: Gen Op
genOp = oneof [OpSym <$> elements ["+", "<>", ">>=", ":", ":|"], OpBacktick <$> elements ["div", "seq", "Cons"]]

genAlt :: Gen Alt
genAlt = do
  p <- genPat
  r <- oneof [Plain <$> genExp, Guarded <$> resize 2 (listOf1 ((,) <$> smaller genExp <*> smaller genExp))]
  Alt p r <$> genWhere

genStmt :: Gen Stmt
genStmt =
  oneof
    [ BindStmt <$> genPat <*> genExp,
      LetStmt <$> smaller (genBlock genDecl),
      ExpStmt <$> genExp
    ]

genPat :: Gen Pat
genPat = oneof [genAPat, PCon <$> genConName <*> resize 2 (listOf1 genAPat)]

genAPat :: Gen Pat
genAPat = sized $ \n ->
  if n <= 1
    then simple
    else
      frequency
        [ (4, simple),
          (1, PParen <$> smaller genPat),
          (1, PTuple <$> resize 2 ((\a b cs -> a : b : cs) <$> smaller genPat <*> smaller genPat <*> listOf (smaller genPat)))
        ]
  where
    simple = oneof [PVar <$> genVarName, (`PCon` []) <$> genConName, pure PWildcard, PLit <$> genLit]

genVarName :: Gen Text
genVarName = elements ["x", "y", "f", "go", "as", "M.f"]

genConName :: Gen Text
genConName = elements ["A", "B", "Just", "M.C"]

genLit :: Gen Text
genLit = elements ["1", "42", "'c'", "\"s\"", "1.5"]

-- | Remove blocks, items, and where clauses. Each result is a valid tree for
-- 'renderExplicit'.
shrinkModule :: Module -> [Module]
shrinkModule (Module name (Block kind ds _)) =
  [Module name (Block kind ds' (replicate (max 0 (length ds' - 1)) SepExplicit)) | ds' <- shrinkList shrinkDecl ds]

shrinkDecl :: Decl -> [Decl]
shrinkDecl (Decl name pats rhs wh) =
  [Decl name pats rhs Nothing | Just _ <- [wh]]
    <> [Decl name pats' rhs wh | pats' <- shrinkList (const []) pats]
    <> [Decl name pats (Plain e) wh | Guarded ((_, e) : _) <- [rhs]]
    <> [Decl name pats (Plain (Var "x")) wh | rhs /= Plain (Var "x")]
