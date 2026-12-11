-- | Include resolution for CPP in Hackage packages.
--
-- The macros that GHC and Cabal define are in "Aihc.Cpp.Haskell" of
-- @aihc-cpp@.
module Aihc.Hackage.Cpp
  ( -- * Include resolution
    includeCandidates,
    resolveIncludeBestEffort,
  )
where

import Aihc.Cpp (IncludeKind (..), IncludeRequest (..))
import Data.ByteString qualified as BS
import Data.List (nub)
import System.Directory (doesFileExist)
import System.FilePath (isAbsolute, makeRelative, normalise, splitDirectories, takeDirectory, (</>))

--------------------------------------------------------------------------------
-- Include resolution
--------------------------------------------------------------------------------

-- | Read the first existing candidate for a @#include@ request, or
-- 'Nothing' when the header is not shipped with the package.
resolveIncludeBestEffort :: FilePath -> [FilePath] -> FilePath -> IncludeRequest -> IO (Maybe BS.ByteString)
resolveIncludeBestEffort packageRoot includeDirs currentFile req = do
  firstExisting <- firstExistingPath (includeCandidates packageRoot includeDirs currentFile req)
  case firstExisting of
    Nothing -> pure Nothing
    Just includeFile -> Just <$> BS.readFile includeFile

-- | Where a @#include@ could resolve to, most specific first. @includeDirs@
-- comes from the component's @include-dirs@ field; without it headers kept
-- outside the source tree, such as @conduit@\'s @fusion-macros.h@, are never
-- found and the macro calls survive into the parser.
includeCandidates :: FilePath -> [FilePath] -> FilePath -> IncludeRequest -> [FilePath]
includeCandidates packageRoot includeDirs currentFile req =
  map normalise $ nub [dir </> includePath req | dir <- searchDirs]
  where
    includeDir = takeDirectory (includeFrom req)
    sourceRelDir = takeDirectory (makeRelative packageRoot currentFile)
    packageAncestors = ancestorDirs sourceRelDir
    localRoots =
      [ takeDirectory currentFile,
        packageRoot </> sourceRelDir,
        packageRoot </> includeDir
      ]
    systemRoots =
      includeDirs
        <> [ packageRoot </> "include",
             packageRoot </> "includes",
             packageRoot </> "cbits",
             packageRoot
           ]
    searchDirs =
      case includeKind req of
        IncludeLocal -> localRoots <> map (packageRoot </>) packageAncestors <> systemRoots
        IncludeSystem -> systemRoots <> localRoots <> map (packageRoot </>) packageAncestors

ancestorDirs :: FilePath -> [FilePath]
ancestorDirs path =
  case filter (not . null) (splitDirectories path) of
    [] -> []
    parts ->
      [ foldl (</>) "." (take n parts)
      | n <- [length parts, length parts - 1 .. 1]
      ]

firstExistingPath :: [FilePath] -> IO (Maybe FilePath)
firstExistingPath [] = pure Nothing
firstExistingPath (candidate : rest) = do
  let path = if isAbsolute candidate then candidate else normalise candidate
  exists <- doesFileExist path
  if exists
    then pure (Just path)
    else firstExistingPath rest
