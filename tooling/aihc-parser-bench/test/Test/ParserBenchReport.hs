{-# LANGUAGE OverloadedStrings #-}

module Test.ParserBenchReport
  ( parserBenchReportTests,
  )
where

import Aihc.Parser.Bench.CorpusFile (CorpusEntry (..), decodeCorpus, encodeCorpus)
import Aihc.Parser.Bench.Report (ParserResult (..), parseAihcMeasurement, renderParserRatioRow)
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)
import Test.Tasty.QuickCheck (testProperty, (===))

parserBenchReportTests :: TestTree
parserBenchReportTests =
  testGroup
    "parser benchmark report"
    [ testCase "renders time and memory ratios so that lower is better" $ do
        let ghc = ParserResult "GHC (`ghc-lib-parser`)" 200 400 600 (Just 1200)
            aihc = ParserResult "AIHC" 100 100 300 (Just 1100)
        assertEqual
          "report row"
          "| AIHC | `0.50x` | `0.25x` | `0.50x` | `1,100` |"
          (renderParserRatioRow ghc aihc),
      testCase "renders the baseline as 1.00x in every column" $ do
        let ghc = ParserResult "GHC (`ghc-lib-parser`)" 200 400 600 (Just 12)
        assertEqual
          "report row"
          "| GHC (`ghc-lib-parser`) | `1.00x` | `1.00x` | `1.00x` | `12` |"
          (renderParserRatioRow ghc ghc),
      testCase "keeps significant digits for ratios far below one" $ do
        let ghc = ParserResult "GHC (`ghc-lib-parser`)" 100000 100000 100000 (Just 5)
            aihc = ParserResult "AIHC" 2000 500 40 Nothing
        assertEqual
          "report row"
          "| AIHC | `0.020x` | `0.0050x` | `0.0004x` | n/a |"
          (renderParserRatioRow ghc aihc),
      testCase "reads the time and the file count of the AIHC-compiled program" $ do
        assertEqual "measurement" (Just (1234, 56)) (parseAihcMeasurement "1234 56\n")
        assertEqual "no file count" Nothing (parseAihcMeasurement "1234\n"),
      testCase "reads back the corpus file that it writes" $ do
        let entries =
              [ CorpusEntry "src/A.hs" (Just "GHC2021") ["CPP", "LambdaCase"] "module A where\nx = 1\n",
                CorpusEntry "B.lhs" Nothing [] "> main = putStrLn \"\955 10:20\"\n",
                CorpusEntry "" Nothing [""] ""
              ]
        assertEqual
          "decoded corpus"
          (Right entries)
          (decodeCorpus (LBS.toStrict (encodeCorpus entries))),
      testProperty "round-trips arbitrary corpus entries" $ \fields ->
        let entries =
              [ CorpusEntry path language extensions (T.pack source)
              | (path, language, extensions, source) <- fields
              ]
         in decodeCorpus (LBS.toStrict (encodeCorpus entries)) === Right entries,
      testCase "rejects a file without the corpus header" $
        assertEqual "decoded corpus" (Left "the file is not a benchmark corpus") (decodeCorpus "module A where\n")
    ]
