-- | Tests for the Hackage and Stackage tooling of @aihc-parser@. These tests
-- are not in the @aihc-parser@ test suite, because they need
-- @aihc-hackage@, which is not on Hackage.
module Main (main) where

import Test.HackageTester.Suite (hackageTesterTests)
import Test.StackageProgress.Summary (stackageProgressSummaryTests)
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.QuickCheck qualified as QC

main :: IO ()
main =
  defaultMain
    ( testGroup
        "aihc-parser-tooling-common"
        [ hackageTesterTests,
          stackageProgressSummaryTests,
          QC.testProperty "dummy quickcheck property" prop_dummy
        ]
    )

-- | Dummy QuickCheck property that always passes. It makes the test suite
-- accept the @--quickcheck-*@ options that @just check@ gives to each
-- test suite.
prop_dummy :: Bool
prop_dummy = True
