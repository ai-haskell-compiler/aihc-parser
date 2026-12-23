{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Markdown report generation for relative Stackage parser benchmarks.
module Aihc.Parser.Bench.Report
  ( ParserResult (..),
    parseAihcMeasurement,
    renderParserRatioRow,
    runParserMeasurement,
    runReport,
  )
where

import Aihc.Parser.Bench.CLI
  ( AihcCompiled (..),
    FilterOptions (..),
    GenerateOptions (..),
    MeasureOptions (..),
    ParserChoice (..),
    ReportOptions (..),
  )
import Aihc.Parser.Bench.CorpusFile (CorpusEntry (..), encodeCorpus)
import Aihc.Parser.Bench.Parsers
  ( ParseResult (..),
    parseWithAihcExtsWithCpp,
    parseWithFlatExtsWithCpp,
    parseWithGhcExtsWithCpp,
    prepareSourceAndExtensionsWithCpp,
  )
import Aihc.Parser.Bench.Tarball
  ( TarballEntry (..),
    generateTarballEntries,
    isHaskellEntry,
    isIncludeEntry,
  )
import Aihc.Parser.Syntax qualified as Syntax
import Control.DeepSeq (deepseq)
import Control.Exception (SomeException, bracket, evaluate, try)
import Control.Monad (unless, void)
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats qualified as Stats
import System.Directory (getTemporaryDirectory, removeFile)
import System.Environment (getEnvironment, getExecutablePath)
import System.Exit (ExitCode (..))
import System.IO (hClose, hPutStrLn, openBinaryTempFile, stderr)
import System.Mem (performMajorGC)
import System.Process (proc, readCreateProcessWithExitCode, readProcessWithExitCode)
import System.Process qualified as Process
import Text.Printf (printf)
import Text.Read (readMaybe)

data Corpus = Corpus
  { corpusHaskellEntries :: ![TarballEntry],
    corpusIncludeMap :: !(Map.Map FilePath Text),
    corpusPackageCount :: !Int,
    corpusFileCount :: !Int,
    corpusCppFileCount :: !Int,
    corpusByteCount :: !Integer
  }

data Timed a = Timed
  { timedResult :: !a,
    timedNanos :: !Integer
  }

data ParserResult = ParserResult
  { parserName :: !String,
    parserNanos :: !Integer,
    parserAllocatedBytes :: !Integer,
    parserPeakHeapBytes :: !Integer,
    -- | The count of files that the parser parsed without an error, if it
    -- is known.
    parserParsedFiles :: !(Maybe Int)
  }
  deriving (Read, Show)

runReport :: ReportOptions -> IO ()
runReport opts@ReportOptions {reportOutput, reportAihcCompiled} = do
  corpus <- loadCorpus opts
  unless (corpusFileCount corpus > 0) $
    fail "benchmark corpus is empty"

  hPutStrLn stderr "Benchmarking parsers..."
  ghcParser <- benchmarkParserSubprocess opts ParserGhc
  aihcParser <- benchmarkParserSubprocess opts ParserAihc
  flatParser <- benchmarkParserSubprocess opts ParserFlat
  aihcCompiledParsers <- traverse (benchmarkAihcCompiled corpus) reportAihcCompiled

  commit <- currentCommit
  let markdown =
        renderReport
          opts
          corpus
          commit
          ([ghcParser, aihcParser, flatParser] ++ fromMaybe [] aihcCompiledParsers)
  TIO.writeFile reportOutput markdown
  hPutStrLn stderr ("Wrote " ++ reportOutput)

loadCorpus :: ReportOptions -> IO Corpus
loadCorpus ReportOptions {reportSnapshot, reportOffline} = do
  let genOpts =
        GenerateOptions
          { genSnapshot = reportSnapshot,
            genOutput = Nothing,
            genFilters =
              FilterOptions
                { filterAihc = False,
                  filterHse = False,
                  filterGhc = False
                },
            genCacheDir = Nothing,
            genOffline = reportOffline,
            genVerbose = False,
            genDryRun = True,
            genPreprocess = False
          }
  result <- generateTarballEntries genOpts
  case result of
    Left err -> fail err
    Right (entries, _summary) -> do
      let hsEntries = filter isHaskellEntry entries
          includeMap = Map.fromList [(entryFilePath e, entryContents e) | e <- filter isIncludeEntry entries]
          packages = nub [entryPackage e | e <- hsEntries]
      pure
        Corpus
          { corpusHaskellEntries = hsEntries,
            corpusIncludeMap = includeMap,
            corpusPackageCount = length packages,
            corpusFileCount = length hsEntries,
            corpusCppFileCount = length (filter sourceUsesCpp hsEntries),
            corpusByteCount = sum (map (fromIntegral . entryByteSize) hsEntries)
          }

sourceUsesCpp :: TarballEntry -> Bool
sourceUsesCpp entry =
  Syntax.CPP `elem` extensions
  where
    (_, extensions) =
      prepareSourceAndExtensionsWithCpp
        True
        Map.empty
        (entryFilePath entry)
        (entryExtensions entry)
        (entryCppOptions entry)
        (entryLanguage entry)
        (entryDependencies entry)
        (entryContents entry)

preprocessCorpus :: Corpus -> IO [TarballEntry]
preprocessCorpus Corpus {corpusHaskellEntries, corpusIncludeMap} =
  mapM preprocessEntry corpusHaskellEntries
  where
    preprocessEntry entry = do
      let (source, _) =
            prepareSourceAndExtensionsWithCpp
              False
              corpusIncludeMap
              (entryFilePath entry)
              (entryExtensions entry)
              (entryCppOptions entry)
              (entryLanguage entry)
              (entryDependencies entry)
              (entryContents entry)
      evaluate (source `deepseq` entry {entryContents = source, entryByteSize = BS.length (TE.encodeUtf8 source), entryCppOptions = []})

benchmarkParser :: String -> (TarballEntry -> ParseResult) -> [TarballEntry] -> IO ParserResult
benchmarkParser name parser entries = do
  enabled <- Stats.getRTSStatsEnabled
  unless enabled $
    fail "RTS statistics are not enabled for parser measurement"
  performMajorGC
  before <- Stats.getRTSStats
  let results = map parser entries
  timed <- timeAction $ evaluateResults results
  performMajorGC
  after <- Stats.getRTSStats
  pure
    ParserResult
      { parserName = name,
        parserNanos = timedNanos timed,
        parserAllocatedBytes = fromIntegral (Stats.allocated_bytes after - Stats.allocated_bytes before),
        parserPeakHeapBytes = fromIntegral (Stats.max_live_bytes after),
        parserParsedFiles = Just (length [() | ParseSuccess <- results])
      }

benchmarkParserSubprocess :: ReportOptions -> ParserChoice -> IO ParserResult
benchmarkParserSubprocess ReportOptions {reportSnapshot, reportOffline} parser = do
  executable <- getExecutablePath
  let args =
        [ "report-measure",
          "--snapshot",
          reportSnapshot,
          "--parser",
          parserArgument parser
        ]
          ++ ["--offline" | reportOffline]
          ++ ["+RTS", "-T", "-RTS"]
  (exitCode, out, err) <- readProcessWithExitCode executable args ""
  unless (null err) (hPutStrLn stderr err)
  case (exitCode, readMaybe out) of
    (ExitSuccess, Just result) -> pure result
    (ExitSuccess, Nothing) -> fail ("invalid parser measurement output: " ++ out)
    (ExitFailure code, _) -> fail ("parser measurement failed with exit code " ++ show code)

-- | Measure the main parser and the flat parser compiled by AIHC.
--
-- The executable cannot use the corpus code of this package, thus this
-- function preprocesses the corpus and writes it to a file. Then it runs the
-- executable three times with @AIHC_RTS_STATS@ set: once to only read the
-- corpus, and once for each parser to read and parse it. The allocations of
-- a parse are the difference from the first run. The peak heap is the peak
-- of the parse run.
benchmarkAihcCompiled :: Corpus -> AihcCompiled -> IO [ParserResult]
benchmarkAihcCompiled corpus AihcCompiled {aihcCompiledExe, aihcCompiledVersion} = do
  hPutStrLn stderr ("Preprocessing parser corpus with aihc-cpp for the AIHC " ++ aihcCompiledVersion ++ " build...")
  entries <- preprocessCorpus corpus
  withTempFile "aihc-bench-corpus" $ \corpusPath -> do
    LBS.writeFile corpusPath (encodeCorpus (map toCorpusEntry entries))
    (_, loadStats) <- runAihcCompiled "load" corpusPath
    let measure name mode = do
          ((nanos, parsedFiles), parseStats) <- runAihcCompiled mode corpusPath
          pure
            ParserResult
              { parserName = name ++ " (compiled by AIHC " ++ aihcCompiledVersion ++ ")",
                parserNanos = nanos,
                parserAllocatedBytes = max 0 (statsAllocatedBytes parseStats - statsAllocatedBytes loadStats),
                parserPeakHeapBytes = statsPeakHeapBytes parseStats,
                parserParsedFiles = Just parsedFiles
              }
    mainParser <- measure "AIHC" "parse"
    flatParser <- measure "AIHC flat parser" "parse-flat"
    pure [mainParser, flatParser]
  where
    toCorpusEntry entry =
      CorpusEntry
        { corpusEntryPath = entryFilePath entry,
          corpusEntryLanguage = entryLanguage entry,
          corpusEntryExtensions = entryExtensions entry,
          corpusEntrySource = entryContents entry
        }
    runAihcCompiled :: String -> FilePath -> IO ((Integer, Int), AihcStats)
    runAihcCompiled mode corpusPath =
      withTempFile "aihc-rts-stats" $ \statsPath -> do
        environment <- getEnvironment
        let process =
              (proc aihcCompiledExe [mode, corpusPath])
                { Process.env = Just (("AIHC_RTS_STATS", statsPath) : filter ((/= "AIHC_RTS_STATS") . fst) environment)
                }
        (exitCode, out, err) <- readCreateProcessWithExitCode process ""
        unless (null err) (hPutStrLn stderr err)
        case exitCode of
          ExitFailure code -> fail (aihcCompiledExe ++ " " ++ mode ++ " failed with exit code " ++ show code)
          ExitSuccess -> pure ()
        measurement <- maybe (fail ("invalid output from " ++ aihcCompiledExe ++ ": " ++ out)) pure (parseAihcMeasurement out)
        statsBytes <- BS.readFile statsPath
        stats <- either (fail . (("invalid AIHC runtime statistics: " ++) . show)) pure (decodeAihcStats statsBytes)
        pure (measurement, stats)

-- | Read the output of the AIHC-compiled measurement program: the parse time
-- in nanoseconds and the count of files that parsed without an error.
parseAihcMeasurement :: String -> Maybe (Integer, Int)
parseAihcMeasurement out =
  case words out of
    [nanos, parsedFiles] -> (,) <$> readMaybe nanos <*> readMaybe parsedFiles
    _ -> Nothing

-- | The runtime statistics that an AIHC-compiled program writes on exit.
data AihcStats = AihcStats
  { statsAllocatedBytes :: !Integer,
    statsPeakHeapBytes :: !Integer
  }

decodeAihcStats :: BS.ByteString -> Either String AihcStats
decodeAihcStats bytes = do
  value <- Aeson.eitherDecodeStrict bytes
  Aeson.parseEither
    ( Aeson.withObject "AIHC runtime statistics" $ \o ->
        AihcStats <$> o Aeson..: "allocated_bytes" <*> o Aeson..: "peak_heap_bytes"
    )
    value

-- | Run an action with the path of a new, empty temporary file. Remove the
-- file at the end.
withTempFile :: String -> (FilePath -> IO a) -> IO a
withTempFile template action = do
  directory <- getTemporaryDirectory
  bracket
    ( do
        (path, handle) <- openBinaryTempFile directory template
        hClose handle
        pure path
    )
    (\path -> void (try (removeFile path) :: IO (Either SomeException ())))
    action

parserArgument :: ParserChoice -> String
parserArgument ParserAihc = "aihc"
parserArgument ParserFlat = "flat"
parserArgument ParserHse = "hse"
parserArgument ParserGhc = "ghc"

-- | Run one parser measurement. This is called in an isolated subprocess so
-- each parser gets an independent RTS heap high-water mark.
runParserMeasurement :: MeasureOptions -> IO ()
runParserMeasurement MeasureOptions {measureSnapshot, measureOffline, measureParser} = do
  let opts =
        ReportOptions
          { reportSnapshot = measureSnapshot,
            reportOutput = "",
            reportOffline = measureOffline,
            reportAihcCompiled = Nothing
          }
  corpus <- loadCorpus opts
  unless (corpusFileCount corpus > 0) $
    fail "benchmark corpus is empty"
  hPutStrLn stderr "Preprocessing parser corpus with aihc-cpp..."
  entries <- preprocessCorpus corpus
  result <- case measureParser of
    ParserGhc -> benchmarkParser "GHC (`ghc-lib-parser`)" parseGhc entries
    ParserAihc -> benchmarkParser "AIHC (compiled by GHC)" parseAihc entries
    ParserFlat -> benchmarkParser "AIHC flat parser (compiled by GHC)" parseFlat entries
    ParserHse -> fail "haskell-src-exts is not part of the generated parser report"
  print result

evaluateResults :: [ParseResult] -> IO ()
evaluateResults results =
  evaluate (results `deepseq` ())

parseAihc :: TarballEntry -> ParseResult
parseAihc entry =
  parseWithAihcExtsWithCpp
    True
    Map.empty
    (entryFilePath entry)
    (entryExtensions entry)
    []
    (entryLanguage entry)
    (entryDependencies entry)
    (entryContents entry)

parseFlat :: TarballEntry -> ParseResult
parseFlat entry =
  parseWithFlatExtsWithCpp
    True
    Map.empty
    (entryFilePath entry)
    (entryExtensions entry)
    []
    (entryLanguage entry)
    (entryDependencies entry)
    (entryContents entry)

parseGhc :: TarballEntry -> ParseResult
parseGhc entry =
  parseWithGhcExtsWithCpp
    True
    Map.empty
    (entryFilePath entry)
    (entryExtensions entry)
    []
    (entryLanguage entry)
    (entryDependencies entry)
    (entryContents entry)

timeAction :: IO a -> IO (Timed a)
timeAction action = do
  start <- getMonotonicTimeNSec
  result <- action
  end <- getMonotonicTimeNSec
  pure Timed {timedResult = result, timedNanos = fromIntegral (end - start)}

currentCommit :: IO String
currentCommit = do
  result <- try (readProcessWithExitCode "git" ["rev-parse", "HEAD"] "") :: IO (Either SomeException (ExitCode, String, String))
  pure $ case result of
    Right (ExitSuccess, out, _) -> trim out
    _ -> "unknown"

renderReport :: ReportOptions -> Corpus -> String -> [ParserResult] -> Text
renderReport ReportOptions {reportSnapshot, reportAihcCompiled} Corpus {corpusPackageCount, corpusFileCount, corpusCppFileCount, corpusByteCount} commit parserResults =
  T.pack $
    unlines $
      [ "# AIHC Benchmarks",
        "",
        "Generated by `nix run .#generate-benchmarks`.",
        "",
        "## Metadata",
        "",
        "| Field | Value |",
        "| --- | --- |",
        "| Stackage snapshot | `" ++ reportSnapshot ++ "` |",
        "| Commit | `" ++ commit ++ "` |",
        "| Packages | `" ++ formatInt corpusPackageCount ++ "` |",
        "| Haskell files | `" ++ formatInt corpusFileCount ++ "` |",
        "| CPP-enabled Haskell files | `" ++ formatInt corpusCppFileCount ++ "` |",
        "| Corpus size | `" ++ formatBytes corpusByteCount ++ "` |",
        "",
        "## Parser Performance",
        "",
        "Parser input is preprocessed with `aihc-cpp` before measurement. GHC is the baseline. Every value is a fraction of GHC's total, so lower is better throughout; peak heap is the RTS maximum live heap.",
        "",
        "GHC compiles `ghc-lib-parser` and `aihc-parser` with `-O2`, so the time column compares parsers rather than optimisation levels. Each parser gets its input from the same `Text`. The time of `ghc-lib-parser` includes the conversion of this `Text` to a UTF-8 buffer. All GHC-compiled rows use the same runtime options, with one capability (`-N1`).",
        ""
      ]
        ++ concatMap aihcCompiledNote reportAihcCompiled
        ++ [ "The flat parser is a second parser for the `aihc-parser` grammar. It has its own lexer, and it makes the same AST. The column \"Parsed Files\" gives the count of files that each parser parsed without an error.",
             "",
             "| Parser | Relative Time | Relative Allocations | Relative Peak Heap | Parsed Files |",
             "| --- | ---: | ---: | ---: | ---: |"
           ]
        ++ map (renderParserRatioRow (parserBaseline "GHC (`ghc-lib-parser`)" parserResults)) parserResults

-- | The note about the rows for aihc-parser compiled by AIHC.
aihcCompiledNote :: AihcCompiled -> [String]
aihcCompiledNote AihcCompiled {aihcCompiledVersion} =
  [ "The rows \"compiled by AIHC\" run the same `aihc-parser` code, compiled by `aihc build -O2` with AIHC "
      ++ aihcCompiledVersion
      ++ ". Each row reads the corpus after `aihc-cpp` in a separate process. The allocations and the peak heap come from the AIHC runtime statistics (`AIHC_RTS_STATS`), not from the GHC RTS. The allocations do not include the corpus load. The peak heap is the largest occupied heap, which includes garbage that the AIHC collector has not yet collected. The GHC rows give the largest live heap after a major collection. Thus the peak heap column is not a direct comparison for these rows.",
    ""
  ]

renderParserRatioRow :: ParserResult -> ParserResult -> String
renderParserRatioRow baselineResult result =
  "| "
    ++ parserName result
    ++ " | `"
    ++ formatRelative (parserNanos baselineResult) (parserNanos result)
    ++ "` | `"
    ++ formatRelative (parserAllocatedBytes baselineResult) (parserAllocatedBytes result)
    ++ "` | `"
    ++ formatRelative (parserPeakHeapBytes baselineResult) (parserPeakHeapBytes result)
    ++ "` | "
    ++ maybe "n/a" (\n -> "`" ++ formatInt n ++ "`") (parserParsedFiles result)
    ++ " |"

parserBaseline :: String -> [ParserResult] -> ParserResult
parserBaseline name results =
  case [result | result <- results, parserName result == name] of
    result : _ -> result
    [] -> error ("missing benchmark baseline: " ++ name)

-- | Render a measurement as a fraction of the baseline's, so that smaller is
-- better for every column of the report.  Ratios far below one get extra
-- decimals; two would round the smallest ones down to a single digit.
formatRelative :: Integer -> Integer -> String
formatRelative 0 _ = "0.00x"
formatRelative baselineValue candidateValue
  | ratio < 0.01 = printf "%.4fx" ratio
  | ratio < 0.1 = printf "%.3fx" ratio
  | otherwise = printf "%.2fx" ratio
  where
    ratio = fromIntegral candidateValue / fromIntegral baselineValue :: Double

formatInt :: Int -> String
formatInt n
  | n < 1000 = show n
  | otherwise = formatInt (n `div` 1000) ++ "," ++ printf "%03d" (n `mod` 1000)

formatBytes :: Integer -> String
formatBytes bytes =
  let units = ["B", "KB", "MB", "GB", "TB"] :: [String]
      go value (unit : nextUnits)
        | value < 1024 || null nextUnits = printf "%.1f %s" value unit
        | otherwise = go (value / 1024) nextUnits
      go value [] = printf "%.1f B" value
   in if bytes < 1024
        then show bytes ++ " B"
        else go (fromIntegral bytes / 1024 :: Double) (drop 1 units)

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace
  where
    isSpace c = c == ' ' || c == '\t' || c == '\n' || c == '\r'
    dropWhileEnd p = reverse . dropWhile p . reverse
