{-# LANGUAGE OverloadedStrings #-}

-- | Source preparation and parsing for the parser benchmarks.
--
-- The GHC-compiled benchmark and the AIHC-compiled benchmark both use this
-- module, thus both measure the same work.
module Aihc.Parser.Bench.Prepare
  ( ParseResult (..),
    normalizeSourceForParser,
    prepareSourceAndExtensions,
    parsePrepared,
    parsePreparedFlat,
    parseWithAihc,
    parseWithFlat,
  )
where

import Aihc.Parser qualified as Aihc
import Aihc.Parser.Internal.Flat (flatParseModule)
import Aihc.Parser.Syntax
  ( Extension (CPP),
    LanguageEdition (Haskell98Edition),
    Module,
    SourceSpan,
    applyExtensionSetting,
    editionFromExtensionSettings,
    languageEditionExtensions,
    parseExtensionSettingName,
    parseLanguageEdition,
  )
import Aihc.Parser.Token (readModuleHeaderExtensions)
import Control.DeepSeq (NFData (..))
import Control.Monad (mplus)
import Data.Char (toLower)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import System.FilePath (takeExtension)

-- | The result of one parse.
data ParseResult
  = ParseSuccess
  | ParseFailure !String
  deriving (Eq, Show)

instance NFData ParseResult where
  rnf ParseSuccess = ()
  rnf (ParseFailure s) = rnf s

-- | Prepare a source file for a Haskell parser: drop a leading byte order
-- mark and, for @.lhs@ files, strip the literate markup the way GHC's
-- unlit step does. This is the same as
-- @Aihc.Hackage.Util.normalizeSourceForParser@. It is here because
-- @aihc-hackage@ depends on @Cabal-syntax@, and the AIHC-compiled
-- benchmark must not.
normalizeSourceForParser :: FilePath -> Text -> Text
normalizeSourceForParser inputFile =
  unliterateIfNeeded inputFile . stripLeadingBom

stripLeadingBom :: Text -> Text
stripLeadingBom txt =
  fromMaybe txt (T.stripPrefix "\xfeff" txt)

unliterateIfNeeded :: FilePath -> Text -> Text
unliterateIfNeeded inputFile source
  | map toLower (takeExtension inputFile) /= ".lhs" = source
  | otherwise =
      let ls = T.lines source
       in if any (\line -> T.strip line == "\\begin{code}") ls
            then T.unlines (unlitLatex False ls)
            else T.unlines (map unlitBirdLine ls)
  where
    -- Replace the leading '>' with a space, to keep the columns.
    unlitBirdLine line =
      case T.stripPrefix ">" line of
        Just rest -> " " <> rest
        Nothing -> ""

    unlitLatex _ [] = []
    unlitLatex inCode (line : rest)
      | T.strip line == "\\begin{code}" = "" : unlitLatex True rest
      | T.strip line == "\\end{code}" = "" : unlitLatex False rest
      | inCode = line : unlitLatex inCode rest
      | otherwise = "" : unlitLatex inCode rest

-- | Normalize a source file, preprocess it if CPP is on, and find its final
-- extensions.
--
-- The first argument is the preprocessor. 'Nothing' means: do not preprocess.
-- The extensions come from the Cabal extension names, the Cabal language
-- name, and the LANGUAGE pragmas of the module header. The header is read
-- again after preprocessing, because CPP can change the pragmas.
prepareSourceAndExtensions :: Maybe (Text -> Text) -> FilePath -> [String] -> Maybe String -> Text -> (Text, [Extension])
prepareSourceAndExtensions preprocessor filePath cabalExts langName rawSource =
  let source = normalizeSourceForParser filePath rawSource
      cabalSettings = mapMaybe (parseExtensionSettingName . T.pack) cabalExts
      cabalEdition = langName >>= parseLanguageEdition . T.pack
      extensionsOf text =
        let settings = cabalSettings <> readModuleHeaderExtensions text
            -- LANGUAGE pragmas override the Cabal language. The Cabal
            -- specification gives Haskell98 as the default.
            edition = editionFromExtensionSettings settings `mplus` cabalEdition
         in foldr applyExtensionSetting (languageEditionExtensions (fromMaybe Haskell98Edition edition)) settings
      -- The first header scan runs also when there is no preprocessor, as
      -- it did before this module existed. Thus the measured work is the
      -- same as in the earlier reports.
      preprocessedSource =
        if CPP `elem` extensionsOf source
          then maybe source ($ source) preprocessor
          else source
   in (preprocessedSource, extensionsOf preprocessedSource)

-- | Parse a source with a known extension list.
parsePrepared :: [Extension] -> Text -> ParseResult
parsePrepared = parsePreparedWith Aihc.parseModule

-- | Parse a source with a known extension list, with the flat parser.
--
-- The error check runs all of the parser. Thus this function does not use
-- 'rnf' on the module, and it does the same work as 'parsePrepared'.
parsePreparedFlat :: [Extension] -> Text -> ParseResult
parsePreparedFlat = parsePreparedWith flatParseModule

parsePreparedWith :: (Aihc.ParserConfig -> Text -> ([(SourceSpan, Text)], Module)) -> [Extension] -> Text -> ParseResult
parsePreparedWith parseModule extensions source =
  let config = Aihc.defaultConfig {Aihc.parserExtensions = extensions}
      (errs, m) = parseModule config source
   in if null errs
        then m `seq` ParseSuccess
        else ParseFailure (Aihc.formatParseErrors "<bench>" (Just source) errs)

-- | Prepare a source without CPP, and parse it.
parseWithAihc :: FilePath -> [String] -> Maybe String -> Text -> ParseResult
parseWithAihc = parseWithoutCpp parsePrepared

-- | Prepare a source without CPP, and parse it with the flat parser.
parseWithFlat :: FilePath -> [String] -> Maybe String -> Text -> ParseResult
parseWithFlat = parseWithoutCpp parsePreparedFlat

parseWithoutCpp :: ([Extension] -> Text -> ParseResult) -> FilePath -> [String] -> Maybe String -> Text -> ParseResult
parseWithoutCpp parse filePath cabalExts langName source =
  let (prepared, extensions) = prepareSourceAndExtensions Nothing filePath cabalExts langName source
   in parse extensions prepared
