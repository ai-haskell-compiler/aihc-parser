{-# LANGUAGE OverloadedStrings #-}

-- | Compare the modules of the oracle fixtures with the GHC syntax trees.
module Test.Compat.Module
  ( moduleCompatTests,
  )
where

import Aihc.Parser.Compat (formatAstDifference, ghcAstDifference, parseGhcModule)
import Aihc.Parser.Compat.Module
import Control.Monad (filterM)
import Data.List (sort)
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO.Utf8 qualified as Utf8
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (makeRelative, takeExtension, (</>))
import Test.Tasty
import Test.Tasty.HUnit

fixtureRoot :: FilePath
fixtureRoot = "../test/Test/Fixtures/oracle"

moduleCompatTests :: IO TestTree
moduleCompatTests = do
  files <- filter ((== ".hs") . takeExtension) <$> listFiles fixtureRoot
  sources <- mapM Utf8.readFile files
  pure $
    testGroup "module" $
      comparisonTests
        : conversionTests
        : [ testCase name (checkModule name source)
          | (file, source) <- zip files sources,
            let name = makeRelative fixtureRoot file,
            "{- ORACLE_TEST pass" `T.isPrefixOf` source
          ]

-- | The comparison must find each difference. Some types of GHC have a generic
-- instance that hides the value, and these tests make sure that the comparison
-- does not hide it also.
comparisonTests :: TestTree
comparisonTests =
  testGroup
    "comparison"
    [ different "variable" "x = y" "x = z" "a different name",
      different "qualifier" "x = A.y" "x = B.y" "a different name",
      different "module name" "import A" "import B" "a different module name",
      different "string" "x = \"a\"" "x = \"b\"" "a different string",
      different "integer" "x = 1" "x = 2" "a different Integer",
      different "expression" "x = y" "x = (y)" "left has HsVar, right has HsPar",
      different "list length" "x = [y]" "x = [y, z]" "left has fewer elements",
      testCase "layout and comments" $
        differenceOf "f x = do { y; z }" "f x = do\n  y -- comment\n  z" @?= Nothing
    ]
  where
    different name left right expected =
      testCase name $
        case differenceOf left right of
          Nothing -> assertFailure "The comparison finds no difference."
          Just difference -> assertBool difference (T.pack expected `T.isSuffixOf` T.pack difference)
    differenceOf left right =
      formatAstDifference "left" "right" <$> ghcAstDifference (parsed left) (parsed right)
    parsed source = either (error . show) id (parseGhcModule [] source)

-- | Modules that the oracle fixtures do not contain. The fuzzer found them.
conversionTests :: TestTree
conversionTests =
  testGroup
    "conversion"
    [ same "negative Double#" "{-# LANGUAGE MagicHash #-}\nx = -1.5##",
      same "negative zero Float#" "{-# LANGUAGE MagicHash #-}\nx = -0.0#",
      same "negative float with NegativeLiterals" "{-# LANGUAGE NegativeLiterals #-}\nx = -1.5",
      same "negative float pattern" "{-# LANGUAGE NegativeLiterals #-}\nf -1.5 = x",
      same "wildcard binder of a type synonym" "type F _ = ()",
      same "wildcard binder with a kind" "{-# LANGUAGE KindSignatures, TypeFamilies #-}\ntype family F (_ :: k)",
      same "unknown pragma between equations" "f 0 = 1\n{-# FOO #-}\nf _ = 2",
      same "unknown pragma between local equations" "x = f where\n  f 0 = 1\n  {-# FOO #-}\n  f _ = 2",
      same "unknown pragma between equations of a class" "class C a where\n  f 0 = 1\n  {-# FOO #-}\n  f _ = 2",
      same "unknown pragma between equations of an instance" "instance C a where\n  f 0 = 1\n  {-# FOO #-}\n  f _ = 2",
      same "INLINE pragma between equations" "f 0 = 1\n{-# INLINE f #-}\nf _ = 2"
    ]
  where
    same name source = testCase name (checkModule name source)

-- | The fixtures for which aihc-parser gives an incorrect syntax tree. The
-- pretty-printer hides these defects from the oracle tests. Remove a fixture
-- from this list when its defect is corrected.
knownDifferences :: [FilePath]
knownDifferences = []

checkModule :: FilePath -> Text -> Assertion
checkModule name source =
  case (describeDisagreement comparison, name `elem` knownDifferences) of
    (Nothing, False) -> assertBool "aihc-parser rejects the module." (comparison `notElem` [BothReject, RenamerRejects])
    (Just _, True) -> pure ()
    (Nothing, True) -> assertFailure "The parsers agree. Remove this fixture from knownDifferences."
    (Just description, False) -> assertFailure (unlines (description : maybeToList (explainDisagreement comparison)))
  where
    comparison = compareModule source

listFiles :: FilePath -> IO [FilePath]
listFiles directory = do
  entries <- map (directory </>) . sort <$> listDirectory directory
  directories <- filterM doesDirectoryExist entries
  let files = filter (`notElem` directories) entries
  (files <>) . concat <$> mapM listFiles directories
