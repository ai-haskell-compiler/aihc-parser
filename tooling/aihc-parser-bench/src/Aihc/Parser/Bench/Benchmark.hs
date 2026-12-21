-- | Benchmark runner for parser performance testing.
module Aihc.Parser.Bench.Benchmark
  ( -- * Types
    BenchmarkResult (..),
    IterationResult (..),
    GCStatsSnapshot (..),

    -- * Running benchmarks
    runBenchmark,
    runSingleIteration,
  )
where

import Aihc.Parser.Bench.CLI (BenchOptions (..), BenchTask (..), ParserChoice (..), benchTaskName)
import Aihc.Parser.Bench.Parsers
  ( ParseResult (..),
    extensionsWithAihc,
    extensionsWithFlat,
    extensionsWithGhc,
    extensionsWithHse,
    importsWithAihcExtsWithCpp,
    importsWithFlatExtsWithCpp,
    importsWithGhcExtsWithCpp,
    importsWithHseExtsWithCpp,
    lexWithAihcExtsWithCpp,
    lexWithFlatExtsWithCpp,
    parseWithAihcExtsWithCpp,
    parseWithFlatExtsWithCpp,
    parseWithGhcExtsWithCpp,
    parseWithHseExtsWithCpp,
    prepareSourceAndExtensionsWithCpp,
  )
import Aihc.Parser.Bench.Tarball (PackageInfo (..), PackageSpec (..), TarballEntry (..), isHaskellEntry, isIncludeEntry, streamTarball)
import Control.DeepSeq (deepseq, rnf)
import Control.Exception (evaluate)
import Control.Monad (replicateM)
import Data.ByteString qualified as BS
import Data.List (isPrefixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, listToMaybe)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats qualified as Stats
import System.Exit (exitFailure)
import System.IO (hFlush, hPutStr, hPutStrLn, stderr)

-- | Result of a single benchmark iteration.
data IterationResult = IterationResult
  { iterWallTimeNs :: !Integer,
    iterBytesRead :: !Integer,
    iterFilesRead :: !Int,
    iterParseSuccess :: !Int,
    iterParseFailed :: !Int
  }
  deriving (Eq, Show)

-- | GC statistics snapshot.
data GCStatsSnapshot = GCStatsSnapshot
  { gcBytesAllocated :: !Integer,
    gcBytesCopied :: !Integer,
    gcMaxLiveBytes :: !Integer,
    gcGcCpuNs :: !Integer,
    gcGcElapsedNs :: !Integer,
    gcNumGcs :: !Int
  }
  deriving (Eq, Show)

-- | Result of a full benchmark run.
data BenchmarkResult = BenchmarkResult
  { benchWarmupResults :: ![IterationResult],
    benchMainResults :: ![IterationResult],
    benchGcBefore :: !(Maybe GCStatsSnapshot),
    benchGcAfter :: !(Maybe GCStatsSnapshot)
  }
  deriving (Eq, Show)

-- | Run the full benchmark.
runBenchmark :: BenchOptions -> IO BenchmarkResult
runBenchmark opts = do
  checkTaskSupported opts
  hPutStrLn stderr $ "Loading tarball: " ++ benchTarball opts
  (rawEntries, packageInfos) <- streamTarball (benchTarball opts)

  -- Build include map from non-Haskell, non-cabal entries
  let includeEntries = filter isIncludeEntry rawEntries
      includeMap = Map.fromList [(entryFilePath e, entryContents e) | e <- includeEntries]

  -- Filter to only Haskell files and enrich with extension info
  let hsEntries = filter isHaskellEntry rawEntries
      enrichedEntries = map (enrichEntry packageInfos) hsEntries

  hPutStrLn stderr $ "Loaded " ++ show (length enrichedEntries) ++ " Haskell files"

  -- Force entries into memory by evaluating the list spine and each entry
  hPutStr stderr "Loading files into memory..."
  hFlush stderr
  let !forcedEntries = forceEntries enrichedEntries
  hPutStrLn stderr " done"

  -- The extensions task reads the source before CPP, thus it does not use
  -- the preprocessed source.
  let preprocessOnce = benchPreprocessOnce opts && benchTask opts /= TaskExtensions
  benchmarkEntries <-
    if preprocessOnce
      then do
        hPutStr stderr "Preprocessing files once..."
        hFlush stderr
        let entries = preprocessEntries includeMap forcedEntries
        _ <- evaluate (forceEntryContents entries)
        hPutStrLn stderr " done"
        pure entries
      else pure forcedEntries

  let parser =
        selectParser
          includeMap
          opts
            { benchNoCpp = benchNoCpp opts || preprocessOnce
            }
      numWarmup = benchWarmup opts
      numMain = benchIterations opts

  -- Warmup iterations
  hPutStrLn stderr $ "Running " ++ show numWarmup ++ " warmup iteration(s)..."
  warmupResults <- replicateM numWarmup $ do
    result <- runSingleIteration parser benchmarkEntries
    hPutStrLn stderr $
      "  Warmup: "
        ++ show (iterFilesRead result)
        ++ " files, "
        ++ show (iterWallTimeNs result `div` 1000000)
        ++ "ms"
    pure result

  -- Capture GC stats before main iterations if requested
  gcBefore <-
    if benchGcStats opts
      then do
        enabled <- Stats.getRTSStatsEnabled
        if enabled
          then Just <$> captureGCStats
          else do
            hPutStrLn stderr "Warning: GC stats requested but RTS stats not enabled. Run with +RTS -T"
            pure Nothing
      else pure Nothing

  -- Main iterations
  hPutStrLn stderr $ "Running " ++ show numMain ++ " benchmark iteration(s)..."
  mainResults <- replicateM numMain $ do
    result <- runSingleIteration parser benchmarkEntries
    hPutStrLn stderr $
      "  Iteration: "
        ++ show (iterFilesRead result)
        ++ " files, "
        ++ show (iterWallTimeNs result `div` 1000000)
        ++ "ms"
    pure result

  -- Capture GC stats after main iterations
  gcAfter <-
    if benchGcStats opts
      then do
        enabled <- Stats.getRTSStatsEnabled
        if enabled
          then Just <$> captureGCStats
          else pure Nothing
      else pure Nothing

  pure
    BenchmarkResult
      { benchWarmupResults = warmupResults,
        benchMainResults = mainResults,
        benchGcBefore = gcBefore,
        benchGcAfter = gcAfter
      }

-- | Enrich a tarball entry with extension info from parsed .cabal files.
enrichEntry :: Map.Map String PackageInfo -> TarballEntry -> TarballEntry
enrichEntry packageInfos entry =
  let pkgKey = pkgName (entryPackage entry) ++ "-" ++ pkgVersion (entryPackage entry)
      pkgPrefix = pkgKey ++ "/"
   in case Map.lookup pkgKey packageInfos of
        Nothing -> entry -- No package info found, use entry as-is
        Just info ->
          -- Try to find the file in the package info
          let relPath = dropPrefix pkgPrefix (entryFilePath entry)
           in case Map.lookup relPath (packageInfoFiles info) of
                Nothing ->
                  -- Try without leading directory
                  let pathsToTry =
                        [ relPath,
                          -- Try stripping subdirectory
                          dropFirstDir relPath,
                          -- Try with different source dirs
                          "src/" ++ relPath,
                          "lib/" ++ relPath
                        ]
                      lookupResult = firstJust (map (`Map.lookup` packageInfoFiles info) pathsToTry)
                   in case lookupResult of
                        Just (exts, cppOpts, lang, deps) ->
                          entry {entryExtensions = exts, entryCppOptions = cppOpts, entryLanguage = lang, entryDependencies = deps}
                        Nothing -> entry
                Just (exts, cppOpts, lang, deps) ->
                  entry {entryExtensions = exts, entryCppOptions = cppOpts, entryLanguage = lang, entryDependencies = deps}
  where
    dropPrefix prefix s =
      if prefix `isPrefixOf` s
        then drop (length prefix) s
        else s

    dropFirstDir path =
      case break (== '/') path of
        (_, '/' : rest) -> rest
        _ -> path

    firstJust = listToMaybe . catMaybes

-- | Stop with an error if the parser cannot do the task of the options.
checkTaskSupported :: BenchOptions -> IO ()
checkTaskSupported opts =
  case (benchTask opts, benchParser opts, benchLexerOnly opts) of
    (TaskModule, _, _) -> pure ()
    (task, _, True) -> unsupported ("--lexer-only cannot be used with --task " ++ benchTaskName task)
    _ -> pure ()
  where
    unsupported msg = do
      hPutStrLn stderr ("Error: " ++ msg)
      exitFailure

-- | Select the parser function based on options.
-- Now uses the entry's extensions, language, and include map for CPP resolution.
selectParser :: Map.Map FilePath Text -> BenchOptions -> (TarballEntry -> ParseResult)
selectParser includeMap opts =
  let noCpp = benchNoCpp opts
   in case (benchTask opts, benchParser opts, benchLexerOnly opts) of
        (TaskExtensions, ParserHse, _) -> \e -> extensionsWithHse (entryFilePath e) (entryContents e)
        (TaskExtensions, ParserGhc, _) -> \e -> extensionsWithGhc (entryFilePath e) (entryLanguage e) (entryContents e)
        (TaskExtensions, ParserFlat, _) -> \e -> extensionsWithFlat (entryFilePath e) (entryContents e)
        (TaskExtensions, ParserAihc, _) -> \e -> extensionsWithAihc (entryFilePath e) (entryContents e)
        (TaskImports, ParserHse, _) -> \e -> importsWithHseExtsWithCpp noCpp includeMap (entryFilePath e) (entryExtensions e) (entryCppOptions e) (entryLanguage e) (entryDependencies e) (entryContents e)
        (TaskImports, ParserGhc, _) -> \e -> importsWithGhcExtsWithCpp noCpp includeMap (entryFilePath e) (entryExtensions e) (entryCppOptions e) (entryLanguage e) (entryDependencies e) (entryContents e)
        (TaskImports, ParserFlat, _) -> \e -> importsWithFlatExtsWithCpp noCpp includeMap (entryFilePath e) (entryExtensions e) (entryCppOptions e) (entryLanguage e) (entryDependencies e) (entryContents e)
        (TaskImports, ParserAihc, _) -> \e -> importsWithAihcExtsWithCpp noCpp includeMap (entryFilePath e) (entryExtensions e) (entryCppOptions e) (entryLanguage e) (entryDependencies e) (entryContents e)
        (TaskModule, ParserAihc, True) -> \e -> lexWithAihcExtsWithCpp noCpp includeMap (entryFilePath e) (entryExtensions e) (entryCppOptions e) (entryLanguage e) (entryDependencies e) (entryContents e)
        (TaskModule, ParserAihc, False) -> \e -> parseWithAihcExtsWithCpp noCpp includeMap (entryFilePath e) (entryExtensions e) (entryCppOptions e) (entryLanguage e) (entryDependencies e) (entryContents e)
        (TaskModule, ParserFlat, True) -> \e -> lexWithFlatExtsWithCpp noCpp includeMap (entryFilePath e) (entryExtensions e) (entryCppOptions e) (entryLanguage e) (entryDependencies e) (entryContents e)
        (TaskModule, ParserFlat, False) -> \e -> parseWithFlatExtsWithCpp noCpp includeMap (entryFilePath e) (entryExtensions e) (entryCppOptions e) (entryLanguage e) (entryDependencies e) (entryContents e)
        (TaskModule, ParserHse, _) -> \e -> parseWithHseExtsWithCpp noCpp includeMap (entryFilePath e) (entryExtensions e) (entryCppOptions e) (entryLanguage e) (entryDependencies e) (entryContents e)
        (TaskModule, ParserGhc, _) -> \e -> parseWithGhcExtsWithCpp noCpp includeMap (entryFilePath e) (entryExtensions e) (entryCppOptions e) (entryLanguage e) (entryDependencies e) (entryContents e)

-- | Run a single benchmark iteration.
runSingleIteration :: (TarballEntry -> ParseResult) -> [TarballEntry] -> IO IterationResult
runSingleIteration parser entries = do
  startTime <- getMonotonicTimeNSec

  let results = map parser entries

  -- Force full evaluation of all results using rnf
  _ <- evaluate (rnf results)

  endTime <- getMonotonicTimeNSec

  let successCount = length [() | ParseSuccess <- results]
      totalBytes = sum (map (fromIntegral . entryByteSize) entries)

  pure
    IterationResult
      { iterWallTimeNs = fromIntegral (endTime - startTime),
        iterBytesRead = totalBytes,
        iterFilesRead = length entries,
        iterParseSuccess = successCount,
        iterParseFailed = length results - successCount
      }

-- | Capture current GC statistics.
captureGCStats :: IO GCStatsSnapshot
captureGCStats = do
  stats <- Stats.getRTSStats
  pure
    GCStatsSnapshot
      { gcBytesAllocated = fromIntegral (Stats.allocated_bytes stats),
        gcBytesCopied = fromIntegral (Stats.copied_bytes stats),
        gcMaxLiveBytes = fromIntegral (Stats.max_live_bytes stats),
        gcGcCpuNs = fromIntegral (Stats.gc_cpu_ns stats),
        gcGcElapsedNs = fromIntegral (Stats.gc_elapsed_ns stats),
        gcNumGcs = fromIntegral (Stats.gcs stats)
      }

-- | Force all entries into memory.
-- Uses strict fold to ensure all entries are fully evaluated.
forceEntries :: [TarballEntry] -> [TarballEntry]
forceEntries = foldr forceAndCons []
  where
    forceAndCons e !acc =
      let !_ = entryContents e `seq` entryByteSize e `seq` entryExtensions e `seq` entryCppOptions e `seq` entryLanguage e `seq` entryDependencies e
       in e : acc

preprocessEntries :: Map.Map FilePath Text -> [TarballEntry] -> [TarballEntry]
preprocessEntries includeMap = map preprocessEntry
  where
    preprocessEntry entry =
      let (source, _) =
            prepareSourceAndExtensionsWithCpp
              False
              includeMap
              (entryFilePath entry)
              (entryExtensions entry)
              (entryCppOptions entry)
              (entryLanguage entry)
              (entryDependencies entry)
              (entryContents entry)
          preprocessed =
            entry
              { entryContents = source,
                entryByteSize = BS.length (TE.encodeUtf8 source),
                entryCppOptions = []
              }
       in source `deepseq` preprocessed

forceEntryContents :: [TarballEntry] -> ()
forceEntryContents = foldr forceContents ()
  where
    forceContents entry rest = entryContents entry `deepseq` rest
