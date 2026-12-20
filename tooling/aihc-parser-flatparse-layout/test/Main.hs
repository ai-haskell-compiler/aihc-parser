{-# LANGUAGE MultilineStrings #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Aihc.Parser (TraceEntry (..), defaultConfig, parseModuleWithTrace)
import Aihc.Parser.FlatLayout (parseLayoutModule)
import Aihc.Parser.FlatLayout.Syntax
import Aihc.Parser.Token (LexToken (..), LexTokenKind (..), TokenOrigin (..))
import Data.Text (Text)
import Data.Text qualified as T
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

main :: IO ()
main =
  defaultMain $
    testGroup
      "flatparse layout prototype"
      [ testGroup "layout decisions" (map explicitCase explicitCases),
        testGroup "same layout as aihc-parser" (map sameLayoutCase (map snd explicitCases <> extraSamples)),
        testGroup "explicit braces round trip" (map roundTripCase (map snd explicitCases <> extraSamples)),
        testGroup "errors" (map errorCase errorCases)
      ]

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
