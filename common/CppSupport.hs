-- | CPP for the test fixtures of @aihc-parser@.
--
-- This module uses only @aihc-cpp@ and @aihc-parser@, because the test
-- suite of the Hackage package uses it. It runs the preprocessor with the
-- default configuration and without include files. The CPP setup of a real
-- Hackage package (the macros from @cpp-options@, the @MIN_VERSION_*@
-- macros, literate Haskell and include files) is in "HackageSupport".
module CppSupport
  ( preprocessForParserWithoutIncludes,
    preprocessForParserWithoutIncludesIfEnabled,
    moduleHeaderExtensionSettings,
    moduleHeaderPragmas,
    cppEnabledInSource,
    cppEnabledInSourceWithGlobals,
  )
where

import Aihc.Cpp
  ( Config (..),
    Result (..),
    Step (..),
    defaultConfig,
    preprocess,
  )
import Aihc.Parser.Syntax (Extension (CPP), ExtensionSetting (..), ModuleHeaderPragmas (..))
import Aihc.Parser.Token (readModuleHeaderExtensions, readModuleHeaderPragmas)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE

-- | Run the preprocessor on a source file. An @#include@ finds no file.
preprocessForParserWithoutIncludes :: FilePath -> Text -> Result
preprocessForParserWithoutIncludes inputFile source =
  drive (preprocess defaultConfig {configInputFile = inputFile} (TE.encodeUtf8 source))
  where
    drive (Done result) = result
    drive (NeedInclude _ k) = drive (k Nothing)

-- | Like 'preprocessForParserWithoutIncludes', but only when the given
-- extension settings or the module header enable @CPP@. Otherwise the
-- result is the source as it is.
preprocessForParserWithoutIncludesIfEnabled :: [ExtensionSetting] -> FilePath -> Text -> Result
preprocessForParserWithoutIncludesIfEnabled globalExtensions inputFile source
  | cppEnabledInSourceWithGlobals globalExtensions source =
      preprocessForParserWithoutIncludes inputFile source
  | otherwise = Result {resultOutput = TE.encodeUtf8 source, resultDiagnostics = []}

moduleHeaderExtensionSettings :: Text -> [ExtensionSetting]
moduleHeaderExtensionSettings = readModuleHeaderExtensions

moduleHeaderPragmas :: Text -> ModuleHeaderPragmas
moduleHeaderPragmas = readModuleHeaderPragmas

cppEnabledInSource :: Text -> Bool
cppEnabledInSource = cppEnabledInSettings . moduleHeaderExtensionSettings

-- | True when the given extension settings or the module header enable
-- @CPP@.
cppEnabledInSourceWithGlobals :: [ExtensionSetting] -> Text -> Bool
cppEnabledInSourceWithGlobals globalExtensionNames source =
  cppEnabledInSettings globalExtensionNames
    || cppEnabledInSettings (moduleHeaderExtensionSettings source)

cppEnabledInSettings :: [ExtensionSetting] -> Bool
cppEnabledInSettings = foldl apply False
  where
    apply enabled setting =
      case setting of
        EnableExtension CPP -> True
        DisableExtension CPP -> False
        _ -> enabled
