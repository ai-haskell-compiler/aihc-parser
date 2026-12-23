{-# LANGUAGE OverloadedStrings #-}

-- | End-to-end checks for the file-level pipeline the coverage command runs:
-- collect a file's CPP includes, then parse it with the extensions its
-- @.cabal@ file declares.
module Test.ParserBenchPipeline
  ( parserBenchPipelineTests,
  )
where

import Aihc.Hackage.Cabal qualified as HC
import Aihc.Hackage.Types (PackageSpec (..))
import Aihc.Hackage.Util qualified as HU
import Aihc.Parser.Bench.Benchmark (enrichEntry)
import Aihc.Parser.Bench.Parsers
  ( ParseResult (..),
    collectCppIncludes,
    extensionsWithAihc,
    extensionsWithFlat,
    extensionsWithGhc,
    extensionsWithHse,
    importsWithAihcExtsWithCpp,
    importsWithFlatExtsWithCpp,
    importsWithGhcExtsWithCpp,
    importsWithHseExtsWithCpp,
    parseWithAihcExts,
    parseWithGhcExts,
  )
import Aihc.Parser.Bench.Tarball (TarballEntry (..), isHaskellEntry, streamTarball, writeTarball)
import Control.Exception (bracket)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Distribution.PackageDescription.Parsec (parseGenericPackageDescription, runParseResult)
import System.Directory
  ( createDirectory,
    createDirectoryIfMissing,
    getTemporaryDirectory,
    removeDirectoryRecursive,
    removeFile,
  )
import System.FilePath (makeRelative, (</>))
import System.IO (hClose, openTempFile)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

parserBenchPipelineTests :: TestTree
parserBenchPipelineTests =
  testGroup
    "parser coverage pipeline"
    [ testCase "parses a literate Haskell module" test_parsesLiterateModule,
      testCase "expands macros from a header behind include-dirs" test_expandsMacrosFromIncludeDirs,
      testCase "the extensions task reads a header before CPP" test_extensionsTaskBeforeCpp,
      testCase "the imports task does not parse the declarations" test_importsTaskSkipsDeclarations,
      testCase "a tarball keeps the settings of the cabal file" test_tarballKeepsCabalSettings,
      testCase "ghc-lib-parser reads non-ASCII source" test_ghcReadsNonAscii
    ]

-- | Regression: the @bench@ command lost the cabal settings of each file,
-- because the paths from the cabal file started with @./@. Thus GHC rejected
-- each file that needs an extension from the cabal file.
test_tarballKeepsCabalSettings :: Assertion
test_tarballKeepsCabalSettings =
  withTempDir "aihc-parser-bench-tarball" $ \root -> do
    let tarball = root </> "corpus.tar.gz"
        package = PackageSpec "tarball-demo" "0.1.0.0"
        entry path contents = TarballEntry package ("tarball-demo-0.1.0.0/" <> path) contents 0 [] [] Nothing []
        paths = ["src/Main/Module.hs", "src/Conditional.hs", "src/Shared.hs", "app/Main.hs", "test/Spec.hs"]
    writeTarball tarball (entry "tarball-demo.cabal" (T.pack tarballCabal) : [entry path "" | path <- paths])
    (entries, packageInfos) <- streamTarball tarball
    let settings e = (entryFilePath e, entryExtensions e, entryCppOptions e, entryLanguage e, entryDependencies e)
        library path = ("tarball-demo-0.1.0.0/" <> path, ["LambdaCase"], ["-DLIB"], Just "GHC2021", ["base"])
    map (settings . enrichEntry packageInfos) (filter isHaskellEntry entries)
      @?= [ library "src/Main/Module.hs",
            library "src/Conditional.hs",
            -- The library and the executable have this file. The library
            -- is the first component.
            library "src/Shared.hs",
            ("tarball-demo-0.1.0.0/app/Main.hs", ["GADTs"], [], Just "Haskell2010", ["base", "text"]),
            -- No library or executable has this file.
            ("tarball-demo-0.1.0.0/test/Spec.hs", [], [], Nothing, [])
          ]

tarballCabal :: String
tarballCabal =
  unlines
    [ "cabal-version: 2.0",
      "name: tarball-demo",
      "version: 0.1.0.0",
      "build-type: Simple",
      "",
      "library",
      "  exposed-modules: Main.Module",
      "  other-modules: Shared",
      "  if impl(ghc)",
      "    exposed-modules: Conditional",
      "  hs-source-dirs: ./src/",
      "  build-depends: base",
      "  default-extensions: LambdaCase",
      "  cpp-options: -DLIB",
      "  default-language: GHC2021",
      "",
      "executable demo",
      "  main-is: Main.hs",
      "  other-modules: Shared",
      "  hs-source-dirs: app, src",
      "  build-depends: base, text",
      "  default-extensions: GADTs",
      "  default-language: Haskell2010"
    ]

-- | The input of ghc-lib-parser is a UTF-8 buffer.
test_ghcReadsNonAscii :: Assertion
test_ghcReadsNonAscii = do
  let parse = parseWithGhcExts Map.empty "M.hs" [] [] (Just "Haskell2010") []
  parse "module M where\nπ' :: String\nπ' = \"λ→\128512\"" @?= ParseSuccess
  parse "" @?= ParseSuccess

-- | The extensions task reads the raw source. The CPP lines and the bad
-- declaration after the header must not cause a failure.
test_extensionsTaskBeforeCpp :: Assertion
test_extensionsTaskBeforeCpp = do
  let source =
        "{-# LANGUAGE CPP #-}\n\
        \{-# LANGUAGE LambdaCase #-}\n\
        \module M where\n\
        \#if MIN_VERSION_base(4,0,0)\n\
        \x = = 1\n\
        \#endif\n"
  extensionsWithAihc "M.hs" source @?= ParseSuccess
  extensionsWithFlat "M.hs" source @?= ParseSuccess
  extensionsWithHse "M.hs" source @?= ParseSuccess
  extensionsWithGhc "M.hs" (Just "Haskell2010") source @?= ParseSuccess

-- | The imports task parses the module header and the imports. A parse
-- error in the declarations must not cause a failure.
test_importsTaskSkipsDeclarations :: Assertion
test_importsTaskSkipsDeclarations = do
  let source =
        "module M (x) where\n\
        \import Data.List (sort)\n\
        \import qualified Data.Map as Map\n\
        \x = = 1\n"
      run f = f False Map.empty "M.hs" [] [] (Just "Haskell2010") [] source
  run importsWithAihcExtsWithCpp @?= ParseSuccess
  run importsWithFlatExtsWithCpp @?= ParseSuccess
  run importsWithHseExtsWithCpp @?= ParseSuccess
  run importsWithGhcExtsWithCpp @?= ParseSuccess

-- | Regression: 22 snapshot packages ship @.lhs@ sources. Handing the
-- literate text to the parser unchanged rejected every one of them.
test_parsesLiterateModule :: Assertion
test_parsesLiterateModule =
  withPackage packageCabal $ \root -> do
    createDirectoryIfMissing True (root </> "src")
    writeFile (root </> "src" </> "Lit.lhs") literateModule
    assertParses root

-- | Regression: @conduit@, @hashmap@, @thyme@ and @ghc-internal@ keep their
-- CPP macros in a header the @include-dirs@ field points at. Without that
-- search path the macro call survived preprocessing and the parser saw a
-- bare @LENS(Foo, bar, Int)@ where a declaration belongs.
test_expandsMacrosFromIncludeDirs :: Assertion
test_expandsMacrosFromIncludeDirs =
  withPackage packageCabal $ \root -> do
    createDirectoryIfMissing True (root </> "src")
    createDirectoryIfMissing True (root </> "include")
    writeFile (root </> "include" </> "macros.h") macroHeader
    writeFile (root </> "src" </> "Lit.lhs") literateMacroModule
    assertParses root

-- | Run the coverage pipeline over every source the cabal file declares.
assertParses :: FilePath -> Assertion
assertParses root = do
  cabalBytes <- BS.readFile (root </> "pipeline-demo.cabal")
  gpd <-
    case snd (runParseResult (parseGenericPackageDescription cabalBytes)) of
      Right parsed -> pure parsed
      Left (_, errs) -> assertFailure ("failed to parse test cabal file: " <> show errs)
  files <- HC.collectComponentFiles gpd root
  case files of
    [] -> assertFailure "expected the cabal file to declare a source file"
    _ -> mapM_ (parseOne root) files

parseOne :: FilePath -> HC.FileInfo -> Assertion
parseOne root info = do
  let absFile = HC.fileInfoPath info
      relPath = makeRelative root absFile
      exts = HC.fileInfoExtensions info
      cppOpts = HC.fileInfoCppOptions info
      lang = HC.fileInfoLanguage info
      deps = HC.fileInfoDependencies info
  source <- HU.readTextFileLenient absFile
  includes <-
    collectCppIncludes root (HC.fileInfoIncludeDirs info) absFile exts cppOpts lang deps source
  let includeMap = includeEntryMap root includes
  case parseWithAihcExts includeMap relPath exts cppOpts lang deps source of
    ParseSuccess -> pure ()
    ParseFailure err -> assertFailure (relPath <> " was rejected:\n" <> err)

includeEntryMap :: FilePath -> [(FilePath, Text)] -> Map.Map FilePath Text
includeEntryMap root includes =
  Map.fromList [(makeRelative root path, contents) | (path, contents) <- includes]

packageCabal :: String
packageCabal =
  unlines
    [ "cabal-version: 2.0",
      "name: pipeline-demo",
      "version: 0.1.0.0",
      "build-type: Simple",
      "",
      "library",
      "  exposed-modules: Lit",
      "  hs-source-dirs: src",
      "  include-dirs: include",
      "  build-depends: base",
      "  default-language: Haskell2010"
    ]

literateModule :: String
literateModule =
  unlines
    [ "Some prose about the module.",
      "",
      "> module Lit (answer) where",
      ">",
      "> answer :: Int",
      "> answer = 42"
    ]

literateMacroModule :: String
literateMacroModule =
  unlines
    [ "A literate module that also needs the preprocessor.",
      "",
      "> {-# LANGUAGE CPP #-}",
      "> module Lit (answer) where",
      ">",
      "> #include \"macros.h\"",
      ">",
      "> LENS(answer, Int, 42)"
    ]

macroHeader :: String
macroHeader =
  unlines
    [ "#define LENS(name, ty, val) name :: ty ; name = val"
    ]

withPackage :: String -> (FilePath -> IO a) -> IO a
withPackage cabalContents act =
  withTempDir "aihc-parser-bench-pipeline" $ \root -> do
    writeFile (root </> "pipeline-demo.cabal") cabalContents
    act root

withTempDir :: String -> (FilePath -> IO a) -> IO a
withTempDir template act = do
  tmp <- getTemporaryDirectory
  bracket (reserveDir tmp) removeDirectoryRecursive act
  where
    reserveDir tmp = do
      (path, handle) <- openTempFile tmp template
      hClose handle
      removeFile path
      createDirectory path
      pure path
