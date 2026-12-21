-- | Parser wrappers for benchmarking.
-- Provides uniform interface for aihc-parser, haskell-src-exts, and ghc-lib-parser.
-- All parsers use the same extension detection and CPP preprocessing:
-- 1. First scan for CPP extension in cabal extensions + LANGUAGE pragmas
-- 2. If CPP is enabled, preprocess the source
-- 3. Re-scan the preprocessed source for LANGUAGE pragmas
-- 4. Parse with the final extension set
module Aihc.Parser.Bench.Parsers
  ( ParseResult (..),

    -- * CPP include collection
    collectCppIncludes,

    -- * Parsing with explicit extensions (from cabal files)
    parseWithAihcExts,
    parseWithAihcExtsWithCpp,
    parseWithFlatExtsWithCpp,
    lexWithFlatExtsWithCpp,
    parseWithHseExts,
    parseWithHseExtsWithCpp,
    parseWithGhcExts,
    parseWithGhcExtsWithCpp,
    lexWithAihcExts,
    lexWithAihcExtsWithCpp,

    -- * Reading the extensions of the module header
    extensionsWithAihc,
    extensionsWithFlat,
    extensionsWithHse,
    extensionsWithGhc,

    -- * Parsing the module header and the imports
    importsWithAihcExtsWithCpp,
    importsWithFlatExtsWithCpp,
    importsWithHseExtsWithCpp,
    importsWithGhcExtsWithCpp,
    prepareSourceAndExtensionsWithCpp,
    runCppWithIncludes,
  )
where

import Aihc.Cpp qualified as Cpp
import Aihc.Hackage.Cpp qualified as HackageCpp
import Aihc.Hackage.Util qualified as HU
import Aihc.Parser qualified as Aihc
import Aihc.Parser.Bench.Prepare
  ( ParseResult (..),
    normalizeSourceForParser,
    parsePrepared,
    prepareSourceAndExtensions,
  )
import Aihc.Parser.Instances.NFData ()
import Aihc.Parser.Internal.Flat (FlatResult (..), Tokens (..), flatModuleTokens, flatParseModule, flatParseModuleImports, flatReadModuleHeaderExtensions)
import Aihc.Parser.Syntax
  ( Extension (CPP),
    LanguageEdition (Haskell98Edition),
    applyExtensionSetting,
    editionFromExtensionSettings,
    extensionName,
    languageEditionExtensions,
    parseExtensionSettingName,
    parseLanguageEdition,
  )
import Aihc.Parser.Syntax qualified as AihcSyntax
import Aihc.Parser.Token (readModuleHeaderExtensions, readModuleHeaderPragmas)
import Aihc.Parser.Token qualified as AihcToken
import Control.DeepSeq (deepseq, rnf)
import Control.Exception (SomeException, displayException, evaluate, try)
import Control.Monad (mplus)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.Data.EnumSet qualified as EnumSet
import GHC.Data.FastString (mkFastString)
import GHC.Data.StringBuffer (stringToStringBuffer)
import GHC.Driver.Session qualified as DynFlags
import GHC.Hs (HsModule (hsmodImports))
import GHC.LanguageExtensions.Type qualified as GHC
import GHC.Parser (parseHeader, parseModule)
import GHC.Parser.Header (getOptions)
import GHC.Parser.Lexer
  ( ParserOpts,
    getPsErrorMessages,
    initParserState,
    mkParserOpts,
    unP,
  )
import GHC.Parser.Lexer qualified as Lexer (P, ParseResult (..))
import GHC.Platform.ArchOS (Arch (ArchX86_64), ArchOS (ArchOS), OS (OSLinux))
import GHC.Types.Error (NoDiagnosticOpts (NoDiagnosticOpts), errorsFound)
import GHC.Types.SrcLoc (mkRealSrcLoc, unLoc)
import GHC.Utils.Error (emptyDiagOpts, pprMessages)
import GHC.Utils.Outputable (showSDocUnsafe)
import Language.Haskell.Exts qualified as HSE
import System.FilePath (normalise, takeDirectory, (</>))
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)

--------------------------------------------------------------------------------
-- Parsing with explicit extensions from cabal files
--------------------------------------------------------------------------------

-- | Parse with aihc-parser using extensions from cabal file.
-- Handles CPP preprocessing if CPP extension is enabled and noCpp is False.
parseWithAihcExts :: Map FilePath Text -> FilePath -> [String] -> [String] -> Maybe String -> [Text] -> Text -> ParseResult
parseWithAihcExts = parseWithAihcExtsWithCpp False

-- | Parse with aihc-parser, with control over CPP preprocessing.
parseWithAihcExtsWithCpp :: Bool -> Map FilePath Text -> FilePath -> [String] -> [String] -> Maybe String -> [Text] -> Text -> ParseResult
parseWithAihcExtsWithCpp noCpp includeMap filePath cabalExts cppOptions langName deps source =
  let (preprocessedSource, extensions) = prepareSourceAndExtensionsWithCpp noCpp includeMap filePath cabalExts cppOptions langName deps source
   in parsePrepared extensions preprocessedSource

-- | Parse with the flatparse parser of aihc-parser, with control over CPP
-- preprocessing. A form that the flatparse parser does not support gives a
-- failure.
--
-- The error check runs all of the parser. Thus this function does not use
-- 'rnf' on the module, and it does the same work as the functions for the
-- other parsers.
parseWithFlatExtsWithCpp :: Bool -> Map FilePath Text -> FilePath -> [String] -> [String] -> Maybe String -> [Text] -> Text -> ParseResult
parseWithFlatExtsWithCpp noCpp includeMap filePath cabalExts cppOptions langName deps source =
  let (preprocessedSource, extensions) = prepareSourceAndExtensionsWithCpp noCpp includeMap filePath cabalExts cppOptions langName deps source
      config = Aihc.defaultConfig {Aihc.parserExtensions = extensions}
   in case flatParseModule config preprocessedSource of
        FlatUnsupported reason -> ParseFailure ("flatparse parser does not support: " ++ T.unpack reason)
        FlatParsed ([], m) -> m `seq` ParseSuccess
        FlatParsed (errs, _) -> ParseFailure (Aihc.formatParseErrors "<bench>" (Just preprocessedSource) errs)

-- | Lex with the lexer of the flatparse parser (lexer-only mode). The
-- tokens are the tokens that the flatparse parser parses, thus there is no
-- layout step.
lexWithFlatExtsWithCpp :: Bool -> Map FilePath Text -> FilePath -> [String] -> [String] -> Maybe String -> [Text] -> Text -> ParseResult
lexWithFlatExtsWithCpp noCpp includeMap filePath cabalExts cppOptions langName deps source =
  let (preprocessedSource, extensions) = prepareSourceAndExtensionsWithCpp noCpp includeMap filePath cabalExts cppOptions langName deps source
      config = Aihc.defaultConfig {Aihc.parserExtensions = extensions}
   in tokensKinds (flatModuleTokens config preprocessedSource) `deepseq` ParseSuccess

-- | Lex with aihc-parser using extensions from cabal file (lexer-only mode).
-- Handles CPP preprocessing if CPP extension is enabled.
lexWithAihcExts :: Map FilePath Text -> FilePath -> [String] -> [String] -> Maybe String -> [Text] -> Text -> ParseResult
lexWithAihcExts = lexWithAihcExtsWithCpp False

-- | Lex with aihc-parser, with control over CPP preprocessing.
lexWithAihcExtsWithCpp :: Bool -> Map FilePath Text -> FilePath -> [String] -> [String] -> Maybe String -> [Text] -> Text -> ParseResult
lexWithAihcExtsWithCpp noCpp includeMap filePath cabalExts cppOptions langName deps source =
  let (preprocessedSource, extensions) = prepareSourceAndExtensionsWithCpp noCpp includeMap filePath cabalExts cppOptions langName deps source
      tokens = AihcToken.lexModuleTokensWithExtensions extensions preprocessedSource
   in tokens `deepseq` ParseSuccess

-- | Parse with haskell-src-exts using extensions from cabal file.
-- Handles CPP preprocessing if CPP extension is enabled.
parseWithHseExts :: Map FilePath Text -> FilePath -> [String] -> [String] -> Maybe String -> [Text] -> Text -> ParseResult
parseWithHseExts = parseWithHseExtsWithCpp False

-- | Parse with haskell-src-exts, with control over CPP preprocessing.
parseWithHseExtsWithCpp :: Bool -> Map FilePath Text -> FilePath -> [String] -> [String] -> Maybe String -> [Text] -> Text -> ParseResult
parseWithHseExtsWithCpp noCpp includeMap filePath cabalExts cppOptions langName deps source =
  let (preprocessedSource, extensions) = prepareSourceAndExtensionsWithCpp noCpp includeMap filePath cabalExts cppOptions langName deps source
   in case HSE.parseModuleWithMode (hseParseMode langName extensions) (T.unpack preprocessedSource) of
        HSE.ParseOk m -> m `seq` ParseSuccess
        HSE.ParseFailed loc msg -> ParseFailure (HSE.prettyPrint loc ++ ": " ++ msg)

-- | Parse with ghc-lib-parser using extensions from cabal file.
-- Handles CPP preprocessing if CPP extension is enabled.
-- Note: GHC can return POk with errors, so we check for errors even on success.
parseWithGhcExts :: Map FilePath Text -> FilePath -> [String] -> [String] -> Maybe String -> [Text] -> Text -> ParseResult
parseWithGhcExts = parseWithGhcExtsWithCpp False

-- | Parse with ghc-lib-parser, with control over CPP preprocessing.
parseWithGhcExtsWithCpp :: Bool -> Map FilePath Text -> FilePath -> [String] -> [String] -> Maybe String -> [Text] -> Text -> ParseResult
parseWithGhcExtsWithCpp noCpp includeMap filePath cabalExts cppOptions langName deps source =
  let (preprocessedSource, extensions) = prepareSourceAndExtensionsWithCpp noCpp includeMap filePath cabalExts cppOptions langName deps source
   in runGhcParser parseModule (`seq` ParseSuccess) (ghcParserOpts langName extensions) preprocessedSource

-- | Run a parser of ghc-lib-parser on a source. GHC can return 'Lexer.POk'
-- with errors, thus this function also examines the errors on success.
runGhcParser :: Lexer.P a -> (a -> ParseResult) -> ParserOpts -> Text -> ParseResult
runGhcParser parser onSuccess opts source =
  let buffer = stringToStringBuffer (T.unpack source)
      start = mkRealSrcLoc (mkFastString "<bench>") 1 1
      failure pState =
        ParseFailure (showSDocUnsafe (pprMessages NoDiagnosticOpts (getPsErrorMessages pState)))
   in case unP parser (initParserState opts buffer start) of
        Lexer.POk pState m
          | errorsFound (getPsErrorMessages pState) -> failure pState
          | otherwise -> onSuccess m
        Lexer.PFailed pState -> failure pState

-- | The ghc-lib-parser options for a Cabal language and a list of aihc
-- extensions.
ghcParserOpts :: Maybe String -> [AihcSyntax.Extension] -> ParserOpts
ghcParserOpts langName extensions =
  let -- Start with language base extensions
      langExts = languageToGhcExtensions langName
      baseExtSet = EnumSet.fromList langExts :: EnumSet.EnumSet GHC.Extension
      -- Convert aihc extensions to GHC extensions and apply
      ghcSettings = map toGhcExtensionSetting extensions
      finalExtSet = List.foldl' applyGhcExtensionSetting baseExtSet ghcSettings
      -- Apply implied extensions
      extSet = applyGhcImpliedExtensions finalExtSet
   in mkParserOpts extSet emptyDiagOpts False False False True

--------------------------------------------------------------------------------
-- Reading the extensions of the module header
--------------------------------------------------------------------------------

-- Each of these functions reads the LANGUAGE pragmas at the top of a raw
-- source file, before CPP. A real tool does this step first, to know if it
-- must run CPP. Thus the step must not fail when the rest of the file is not
-- valid Haskell.

-- | Read the header extensions with aihc-parser.
extensionsWithAihc :: FilePath -> Text -> ParseResult
extensionsWithAihc filePath source =
  readModuleHeaderPragmas (normalizeSourceForParser filePath source) `deepseq` ParseSuccess

-- | Read the header extensions with the header scanner of the flatparse
-- parser.
extensionsWithFlat :: FilePath -> Text -> ParseResult
extensionsWithFlat filePath source =
  flatReadModuleHeaderExtensions (normalizeSourceForParser filePath source) `deepseq` ParseSuccess

-- | Read the header extensions with haskell-src-exts.
extensionsWithHse :: FilePath -> Text -> ParseResult
extensionsWithHse filePath source =
  case HSE.readExtensions (T.unpack (normalizeSourceForParser filePath source)) of
    Nothing -> ParseFailure "haskell-src-exts could not read the extensions"
    Just (lang, exts) -> lang `seq` foldr seq () exts `seq` ParseSuccess

-- | Read the header extensions with ghc-lib-parser. The lexer uses the base
-- extensions of the Cabal language. 'getOptions' throws an exception for an
-- unknown extension name, thus this function catches exceptions.
extensionsWithGhc :: FilePath -> Maybe String -> Text -> ParseResult
extensionsWithGhc filePath langName source =
  let buffer = stringToStringBuffer (T.unpack (normalizeSourceForParser filePath source))
      (msgs, options) = getOptions (ghcParserOpts langName []) ghcSupportedExtensions buffer "<bench>"
      result
        | errorsFound msgs = ParseFailure (showSDocUnsafe (pprMessages NoDiagnosticOpts msgs))
        | otherwise = rnf (map unLoc options) `seq` ParseSuccess
   in unsafePerformIO $ do
        caught <- try (evaluate (rnf result `seq` result))
        pure $ case caught of
          Right r -> r
          Left (err :: SomeException) -> ParseFailure (displayException err)
{-# NOINLINE extensionsWithGhc #-}

-- | The LANGUAGE pragma names that ghc-lib-parser accepts.
ghcSupportedExtensions :: [String]
ghcSupportedExtensions = DynFlags.supportedLanguagesAndExtensions (ArchOS ArchX86_64 OSLinux)
{-# NOINLINE ghcSupportedExtensions #-}

--------------------------------------------------------------------------------
-- Parsing the module header and the imports
--------------------------------------------------------------------------------

-- | Parse the module header and the imports with aihc-parser. The parser is
-- lazy in the declarations, thus this function does not demand them. It does
-- not examine the error list either, because that list demands the
-- declarations.
importsWithAihcExtsWithCpp :: Bool -> Map FilePath Text -> FilePath -> [String] -> [String] -> Maybe String -> [Text] -> Text -> ParseResult
importsWithAihcExtsWithCpp noCpp includeMap filePath cabalExts cppOptions langName deps source =
  let (preprocessedSource, extensions) = prepareSourceAndExtensionsWithCpp noCpp includeMap filePath cabalExts cppOptions langName deps source
      config = Aihc.defaultConfig {Aihc.parserExtensions = extensions}
      (_, m) = Aihc.parseModule config preprocessedSource
   in AihcSyntax.moduleHead m `deepseq` AihcSyntax.moduleImports m `deepseq` ParseSuccess

-- | Parse the module header and the imports with the flatparse parser. This
-- version lexes all of the module.
importsWithFlatExtsWithCpp :: Bool -> Map FilePath Text -> FilePath -> [String] -> [String] -> Maybe String -> [Text] -> Text -> ParseResult
importsWithFlatExtsWithCpp noCpp includeMap filePath cabalExts cppOptions langName deps source =
  let (preprocessedSource, extensions) = prepareSourceAndExtensionsWithCpp noCpp includeMap filePath cabalExts cppOptions langName deps source
      config = Aihc.defaultConfig {Aihc.parserExtensions = extensions}
   in case flatParseModuleImports config preprocessedSource of
        FlatUnsupported reason -> ParseFailure ("flatparse parser does not support: " ++ T.unpack reason)
        FlatParsed (Aihc.ParseOk result) -> result `deepseq` ParseSuccess
        FlatParsed (Aihc.ParseErr errs) -> ParseFailure (Aihc.formatParseErrors "<bench>" (Just preprocessedSource) errs)

-- | Parse the module header and the imports with haskell-src-exts.
importsWithHseExtsWithCpp :: Bool -> Map FilePath Text -> FilePath -> [String] -> [String] -> Maybe String -> [Text] -> Text -> ParseResult
importsWithHseExtsWithCpp noCpp includeMap filePath cabalExts cppOptions langName deps source =
  let (preprocessedSource, extensions) = prepareSourceAndExtensionsWithCpp noCpp includeMap filePath cabalExts cppOptions langName deps source
   in case HSE.parseWithMode (hseParseMode langName extensions) (T.unpack preprocessedSource) of
        HSE.ParseOk (HSE.NonGreedy (HSE.ModuleHeadAndImports (_ :: HSE.SrcSpanInfo) _ _ imports)) ->
          length imports `seq` ParseSuccess
        HSE.ParseFailed loc msg -> ParseFailure (HSE.prettyPrint loc ++ ": " ++ msg)

-- | Parse the module header and the imports with ghc-lib-parser. This is
-- the parser that GHC uses to find the dependencies of a module.
importsWithGhcExtsWithCpp :: Bool -> Map FilePath Text -> FilePath -> [String] -> [String] -> Maybe String -> [Text] -> Text -> ParseResult
importsWithGhcExtsWithCpp noCpp includeMap filePath cabalExts cppOptions langName deps source =
  let (preprocessedSource, extensions) = prepareSourceAndExtensionsWithCpp noCpp includeMap filePath cabalExts cppOptions langName deps source
   in runGhcParser
        parseHeader
        (\m -> length (hsmodImports (unLoc m)) `seq` ParseSuccess)
        (ghcParserOpts langName extensions)
        preprocessedSource

--------------------------------------------------------------------------------
-- Source preparation with CPP preprocessing
--------------------------------------------------------------------------------

-- | Prepare source for parsing, with control over CPP preprocessing.
-- This implements the two-step extension scanning:
-- 1. Check if CPP is enabled (from cabal extensions or initial LANGUAGE pragmas)
-- 2. If CPP is enabled and noCpp is False, preprocess the source
-- 3. Re-scan the (possibly preprocessed) source for final LANGUAGE pragmas
prepareSourceAndExtensionsWithCpp :: Bool -> Map FilePath Text -> FilePath -> [String] -> [String] -> Maybe String -> [Text] -> Text -> (Text, [AihcSyntax.Extension])
prepareSourceAndExtensionsWithCpp noCpp includeMap filePath cabalExts cppOptions langName deps =
  prepareSourceAndExtensions
    (if noCpp then Nothing else Just (runCppWithIncludes includeMap filePath cppOptions deps))
    filePath
    cabalExts
    langName

-- | Run CPP preprocessor on source, resolving includes from the provided map.
-- Include paths not found in the map are treated as missing.
-- Uses the same GHC version macros and MIN_VERSION_* injection as stackage-progress.
runCppWithIncludes :: Map FilePath Text -> FilePath -> [String] -> [Text] -> Text -> Text
runCppWithIncludes includeMap filePath cppOptions deps source =
  let minVersionMacros = HackageCpp.minVersionMacroNamesFromDeps deps
      injected = HackageCpp.injectSyntheticCppMacros cppOptions minVersionMacros source
      cfg =
        Cpp.defaultConfig
          { Cpp.configInputFile = filePath,
            Cpp.configMacros = HackageCpp.cppMacrosFromOptions cppOptions
          }
   in TE.decodeUtf8Lenient (Cpp.resultOutput (go (Cpp.preprocess cfg (TE.encodeUtf8 injected))))
  where
    go (Cpp.Done result) = result
    go (Cpp.NeedInclude req k) =
      let mContents = fmap TE.encodeUtf8 (Map.lookup (includeMapKey req) includeMap)
       in go (k mContents)

-- | The include map is keyed by the path an @#include@ names relative to the
-- file that issued it. Where the header actually lives on disk is resolved
-- once, when the map is built.
includeMapKey :: Cpp.IncludeRequest -> FilePath
includeMapKey req = normalise (takeDirectory (Cpp.includeFrom req) </> Cpp.includePath req)

-- | Collect all CPP include files needed by a Haskell source file.
-- Only runs CPP if the CPP extension is enabled for this file.
-- Uses the same GHC version macros and MIN_VERSION_* injection as stackage-progress.
--
-- Headers are looked up along the package's whole search path, including the
-- @include-dirs@ the @.cabal@ file declares, but the returned pairs are keyed
-- by the naive @directory-of-includer \<\/\> include-path@ that
-- 'runCppWithIncludes' recomputes when parsing. The map therefore acts as a
-- small virtual file system that both halves agree on.
collectCppIncludes :: FilePath -> [FilePath] -> FilePath -> [String] -> [String] -> Maybe String -> [Text] -> Text -> IO [(FilePath, Text)]
collectCppIncludes packageRoot includeDirs absFile cabalExts cppOptions langName deps rawSource = do
  let source = HU.normalizeSourceForParser absFile rawSource
      cabalSettings = mapMaybe (parseExtensionSettingName . T.pack) cabalExts
      initialHeaderSettings = readModuleHeaderExtensions source
      initialSettings = cabalSettings <> initialHeaderSettings
      initialEdition = editionFromExtensionSettings initialSettings `mplus` (langName >>= parseLanguageEdition . T.pack)
      -- Get base extensions for the edition, defaulting to Haskell98 per Cabal spec
      baseExts = languageEditionExtensions (fromMaybe Haskell98Edition initialEdition)
      initialExtensions = foldr applyExtensionSetting baseExts initialSettings
      cppEnabled = CPP `elem` initialExtensions
  if not cppEnabled
    then pure []
    else
      let minVersionMacros = HackageCpp.minVersionMacroNamesFromDeps deps
          injected = HackageCpp.injectSyntheticCppMacros cppOptions minVersionMacros source
          cfg =
            Cpp.defaultConfig
              { Cpp.configInputFile = absFile,
                Cpp.configMacros = HackageCpp.cppMacrosFromOptions cppOptions
              }
       in Map.toList <$> go Map.empty (Cpp.preprocess cfg (TE.encodeUtf8 injected))
  where
    go acc (Cpp.Done _) = pure acc
    go acc (Cpp.NeedInclude req k) = do
      let key = includeMapKey req
      case Map.lookup key acc of
        Just contents -> go acc (k (Just (TE.encodeUtf8 contents)))
        Nothing -> do
          found <- HackageCpp.resolveIncludeBestEffort packageRoot includeDirs absFile req
          case found of
            Nothing -> go acc (k Nothing)
            Just bytes -> do
              let contents = TE.decodeUtf8Lenient bytes
              go (Map.insert key contents acc) (k (Just bytes))

--------------------------------------------------------------------------------
-- HSE extension conversion
--------------------------------------------------------------------------------

-- | The haskell-src-exts parse mode for a Cabal language and a list of aihc
-- extensions.
hseParseMode :: Maybe String -> [AihcSyntax.Extension] -> HSE.ParseMode
hseParseMode langName extensions =
  HSE.defaultParseMode
    { HSE.baseLanguage = languageToHseLanguage langName,
      HSE.extensions = languageToHseExtensions langName <> toHseExtensions extensions
    }

-- | Convert a list of aihc Extensions to HSE extensions.
toHseExtensions :: [AihcSyntax.Extension] -> [HSE.Extension]
toHseExtensions = mapMaybe toHseExtension

toHseExtension :: AihcSyntax.Extension -> Maybe HSE.Extension
toHseExtension ext = HSE.EnableExtension <$> toHseKnownExtension ext

toHseKnownExtension :: AihcSyntax.Extension -> Maybe HSE.KnownExtension
toHseKnownExtension ext =
  case ext of
    AihcSyntax.CPP -> Just HSE.CPP
    AihcSyntax.GeneralizedNewtypeDeriving -> Just HSE.GeneralizedNewtypeDeriving
    _ -> readMaybe (T.unpack (extensionName ext))

-- | Get HSE Language for a language name.
-- HSE has native support for Haskell98 and Haskell2010.
-- For GHC2021/2024, we fall back to Haskell2010 as the base and add extensions separately.
languageToHseLanguage :: Maybe String -> HSE.Language
languageToHseLanguage langName =
  case langName of
    Just "Haskell98" -> HSE.Haskell98
    Just "Haskell2010" -> HSE.Haskell2010
    Just "GHC2021" -> HSE.Haskell2010 -- Base for GHC2021, extensions added separately
    Just "GHC2024" -> HSE.Haskell2010 -- Base for GHC2024, extensions added separately
    _ -> HSE.Haskell2010 -- Default

-- | Get HSE extensions for a language.
-- For Haskell98/Haskell2010, no extra extensions needed (handled by baseLanguage).
-- For GHC2021/2024, we add the extensions that HSE supports.
languageToHseExtensions :: Maybe String -> [HSE.Extension]
languageToHseExtensions langName =
  case langName of
    Just "GHC2024" -> map HSE.EnableExtension hseGhc2024Exts
    Just "GHC2021" -> map HSE.EnableExtension hseGhc2021Exts
    _ -> [] -- Haskell98/Haskell2010 handled by baseLanguage
  where
    -- HSE doesn't have GHC2021/2024, so we approximate with individual extensions
    -- Note: Some GHC2021 extensions are not available in HSE (e.g., GADTSyntax, HexFloatLiterals)
    hseGhc2021Exts =
      [ HSE.BangPatterns,
        HSE.BinaryLiterals,
        HSE.ConstraintKinds,
        HSE.DeriveDataTypeable,
        HSE.DeriveFoldable,
        HSE.DeriveFunctor,
        HSE.DeriveGeneric,
        HSE.DeriveTraversable,
        HSE.DoAndIfThenElse,
        HSE.EmptyCase,
        HSE.EmptyDataDecls,
        HSE.ExistentialQuantification,
        HSE.ExplicitForAll,
        HSE.FlexibleContexts,
        HSE.FlexibleInstances,
        HSE.ForeignFunctionInterface,
        HSE.GeneralizedNewtypeDeriving,
        HSE.InstanceSigs,
        HSE.KindSignatures,
        HSE.MultiParamTypeClasses,
        HSE.NamedFieldPuns,
        HSE.NamedWildCards,
        HSE.PolyKinds,
        HSE.PostfixOperators,
        HSE.RankNTypes,
        HSE.ScopedTypeVariables,
        HSE.StandaloneDeriving,
        HSE.TupleSections,
        HSE.TypeApplications,
        HSE.TypeOperators,
        HSE.TypeSynonymInstances
      ]
    hseGhc2024Exts =
      hseGhc2021Exts
        <> [ HSE.DataKinds,
             HSE.DerivingStrategies,
             HSE.DisambiguateRecordFields,
             HSE.ExplicitNamespaces,
             HSE.GADTs,
             HSE.LambdaCase,
             HSE.RoleAnnotations
           ]

--------------------------------------------------------------------------------
-- GHC extension conversion
--------------------------------------------------------------------------------

-- | Convert an aihc Extension to an ExtensionSetting (always enabled).
toGhcExtensionSetting :: AihcSyntax.Extension -> AihcSyntax.ExtensionSetting
toGhcExtensionSetting = AihcSyntax.EnableExtension

-- | Apply an ExtensionSetting to a GHC extension set.
applyGhcExtensionSetting :: EnumSet.EnumSet GHC.Extension -> AihcSyntax.ExtensionSetting -> EnumSet.EnumSet GHC.Extension
applyGhcExtensionSetting exts setting =
  case setting of
    AihcSyntax.EnableExtension ext ->
      maybe exts (`EnumSet.insert` exts) (toGhcExtension ext)
    AihcSyntax.DisableExtension ext ->
      maybe exts (`EnumSet.delete` exts) (toGhcExtension ext)

-- | Convert an aihc Extension to a GHC Extension.
toGhcExtension :: AihcSyntax.Extension -> Maybe GHC.Extension
toGhcExtension ext =
  case ext of
    AihcSyntax.NondecreasingIndentation ->
      lookupAny ["NondecreasingIndentation", "AlternativeLayoutRule", "AlternativeLayoutRuleTransitional", "RelaxedLayout"]
    _ ->
      lookupAny [toGhcExtensionName ext]
  where
    lookupAny [] = Nothing
    lookupAny (name : names) =
      case lookup name ghcExtensionsByName of
        Just ghcExt -> Just ghcExt
        Nothing -> lookupAny names

    toGhcExtensionName AihcSyntax.CPP = "Cpp"
    toGhcExtensionName AihcSyntax.GeneralizedNewtypeDeriving = "GeneralisedNewtypeDeriving"
    toGhcExtensionName AihcSyntax.SafeHaskell = "Safe"
    toGhcExtensionName AihcSyntax.Trustworthy = "Trustworthy"
    toGhcExtensionName AihcSyntax.UnsafeHaskell = "Unsafe"
    toGhcExtensionName AihcSyntax.Rank2Types = "RankNTypes"
    toGhcExtensionName AihcSyntax.PolymorphicComponents = "RankNTypes"
    toGhcExtensionName other = T.unpack (extensionName other)

-- | Lookup table mapping extension names to GHC extensions.
-- Lifted to top-level to avoid recomputing on every call.
ghcExtensionsByName :: [(String, GHC.Extension)]
ghcExtensionsByName = [(show ghcExt, ghcExt) | ghcExt <- [minBound .. maxBound]]

-- | Get GHC extensions for a language.
languageToGhcExtensions :: Maybe String -> [GHC.Extension]
languageToGhcExtensions langName =
  case langName >>= parseLanguage of
    Just lang -> DynFlags.languageExtensions (Just lang)
    Nothing -> []
  where
    parseLanguage lang =
      case lang of
        "Haskell98" -> Just DynFlags.Haskell98
        "Haskell2010" -> Just DynFlags.Haskell2010
        "GHC2021" -> Just DynFlags.GHC2021
        "GHC2024" -> Just DynFlags.GHC2024
        _ -> Nothing

-- | Apply implied extensions (like GHC does).
applyGhcImpliedExtensions :: EnumSet.EnumSet GHC.Extension -> EnumSet.EnumSet GHC.Extension
applyGhcImpliedExtensions = go
  where
    go exts =
      let next = List.foldl' apply exts DynFlags.impliedXFlags
       in if EnumSet.toList next == EnumSet.toList exts then exts else go next

    apply exts (enabled, implied)
      | EnumSet.member enabled exts =
          case implied of
            DynFlags.On ext -> EnumSet.insert ext exts
            DynFlags.Off ext -> EnumSet.delete ext exts
      | otherwise = exts
