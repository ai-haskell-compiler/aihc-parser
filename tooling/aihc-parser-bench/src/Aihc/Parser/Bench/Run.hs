-- | Runner for @aihc-parser-bench@.
module Aihc.Parser.Bench.Run
  ( run,
  )
where

import Aihc.Parser.Bench.AihcBase (runAihcBaseBenchmark)
import Aihc.Parser.Bench.Benchmark (runBenchmark)
import Aihc.Parser.Bench.CLI
  ( AihcBaseOptions (..),
    BenchOptions (..),
    Command (..),
    CoverageOptions (..),
    GenerateOptions (..),
    Options (..),
    OutputFormat (..),
  )
import Aihc.Parser.Bench.Coverage (formatCoverageSummary, measureCoverage)
import Aihc.Parser.Bench.Metrics
  ( computeMetrics,
    computeMetricsOf,
    formatBytes,
    formatCsv,
    formatCsvHeader,
    formatCsvLabelled,
    formatHuman,
    formatHumanLabelled,
    formatJson,
    formatJsonLabelled,
  )
import Aihc.Parser.Bench.Report (runParserMeasurement, runReport)
import Aihc.Parser.Bench.Tarball (FilterReason (..), GenerateResult (..), PackageSpec (..), formatPackage, generateTarball)
import Control.Monad (when)
import Data.ByteString.Lazy.Char8 qualified as LBS8
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

run :: Options -> IO ()
run opts =
  case optCommand opts of
    CmdGenerate genOpts -> runGenerate genOpts
    CmdBench benchOpts -> runBench benchOpts
    CmdReport reportOpts -> runReport reportOpts
    CmdMeasure measureOpts -> runParserMeasurement measureOpts
    CmdCoverage coverageOpts -> runCoverage coverageOpts
    CmdAihcBase aihcBaseOpts -> runAihcBase aihcBaseOpts

-- | Run the coverage command.
runCoverage :: CoverageOptions -> IO ()
runCoverage opts = do
  result <- measureCoverage opts
  case result of
    Left err -> do
      hPutStrLn stderr $ "Error: " ++ err
      exitFailure
    Right summary -> do
      putStrLn ""
      mapM_ putStrLn (formatCoverageSummary (coverageSnapshot opts) summary)
      exitSuccess

-- | Run the generate command.
runGenerate :: GenerateOptions -> IO ()
runGenerate opts = do
  result <- generateTarball opts
  case result of
    Left err -> do
      hPutStrLn stderr $ "Error: " ++ err
      exitFailure
    Right summary -> do
      printGenerateSummary opts summary
      if resultIncludedPackages summary > 0
        then exitSuccess
        else exitFailure

-- | Print summary of tarball generation.
printGenerateSummary :: GenerateOptions -> GenerateResult -> IO ()
printGenerateSummary opts summary = do
  putStrLn ""
  putStrLn "Generation Summary"
  putStrLn "=================="
  putStrLn $ "Snapshot:           " ++ genSnapshot opts
  putStrLn $ "Total packages:     " ++ show (resultTotalPackages summary)
  putStrLn $ "Included packages:  " ++ show (resultIncludedPackages summary)
  putStrLn $ "Total files:        " ++ show (resultTotalFiles summary)
  putStrLn $ "Total bytes:        " ++ formatBytes (resultTotalBytes summary)

  let filtered = resultFilteredOut summary
  if null filtered
    then putStrLn "Filtered out:       0"
    else do
      putStrLn $ "Filtered out:       " ++ show (length filtered)
      when (genVerbose opts) $ do
        putStrLn "\nFiltered packages:"
        mapM_ (printFilteredPackage opts) (take 20 filtered)
        when (length filtered > 20) $
          putStrLn $
            "  ... and " ++ show (length filtered - 20) ++ " more"

-- | Print why a package was filtered.
printFilteredPackage :: GenerateOptions -> (PackageSpec, FilterReason) -> IO ()
printFilteredPackage _ (pkg, reason) =
  putStrLn $ "  " ++ formatPackage pkg ++ ": " ++ reasonToString reason

reasonToString :: FilterReason -> String
reasonToString (FilterAihcFailed path _) = "aihc-parser failed: " ++ path
reasonToString (FilterHseFailed path _) = "haskell-src-exts failed: " ++ path
reasonToString (FilterGhcFailed path _) = "ghc-lib-parser failed: " ++ path
reasonToString FilterNoHaskellFiles = "no Haskell files"
reasonToString (FilterDownloadFailed err) = "download failed: " ++ err
reasonToString (FilterCabalParseFailed err) = "cabal file parse failed: " ++ err

-- | Run the aihc-base command.
runAihcBase :: AihcBaseOptions -> IO ()
runAihcBase opts = do
  (result, failures) <- runAihcBaseBenchmark opts
  let metrics = computeMetricsOf result

  case aihcBaseOutput opts of
    FormatHuman -> putStrLn (formatHumanLabelled "aihc, aihc-base corpus, deepseq" metrics)
    FormatJson -> LBS8.putStrLn (formatJsonLabelled "aihc" False "module" metrics)
    FormatCsv -> do
      putStrLn formatCsvHeader
      putStrLn (formatCsvLabelled "aihc" False "module" metrics)

  if null failures
    then exitSuccess
    else do
      hPutStrLn stderr $ show (length failures) ++ " file(s) failed to parse:"
      mapM_ (\(path, err) -> hPutStrLn stderr ("  " ++ path ++ ": " ++ err)) failures
      exitFailure

-- | Run the bench command.
runBench :: BenchOptions -> IO ()
runBench opts = do
  result <- runBenchmark opts
  let metrics = computeMetrics opts result

  case benchOutput opts of
    FormatHuman -> putStrLn (formatHuman opts metrics)
    FormatJson -> LBS8.putStrLn (formatJson opts metrics)
    FormatCsv -> do
      putStrLn formatCsvHeader
      putStrLn (formatCsv opts metrics)

  exitSuccess
