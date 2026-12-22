-- | The parser measurement that AIHC compiles.
--
-- Usage: @aihc-parser-bench-aihc (load|parse|parse-flat) CORPUS@
--
-- Each mode reads and forces the corpus. The @parse@ mode then parses each
-- entry with the main parser, and the @parse-flat@ mode parses each entry
-- with the flat parser. These two modes print the parse time in nanoseconds
-- and the number of files that parsed without an error. The @load@ mode
-- prints two zeros. The caller runs the modes with @AIHC_RTS_STATS@ set, and
-- subtracts the allocations of @load@ from the allocations of the other
-- modes.
module Main (main) where

import Aihc.Parser.Bench.CorpusFile (CorpusEntry (..), decodeCorpus)
import Aihc.Parser.Bench.Prepare (ParseResult (..), parseWithAihc, parseWithFlat)
import Control.DeepSeq (deepseq)
import Control.Exception (evaluate)
import Data.ByteString qualified as BS
import Data.Text (Text)
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["load", path] -> do
      _ <- loadCorpus path
      printMeasurement 0 0
    ["parse", path] -> measure parseWithAihc path
    ["parse-flat", path] -> measure parseWithFlat path
    _ -> do
      hPutStrLn stderr "usage: aihc-parser-bench-aihc (load|parse|parse-flat) CORPUS"
      exitFailure

-- | Parse each entry of the corpus, and print the measurement.
measure :: (FilePath -> [String] -> Maybe String -> Text -> ParseResult) -> FilePath -> IO ()
measure parse path = do
  entries <- loadCorpus path
  start <- getMonotonicTimeNSec
  results <- evaluate (map parseEntry entries)
  _ <- evaluate (results `deepseq` ())
  end <- getMonotonicTimeNSec
  printMeasurement (toInteger end - toInteger start) (length (filter (== ParseSuccess) results))
  where
    parseEntry entry =
      parse
        (corpusEntryPath entry)
        (corpusEntryExtensions entry)
        (corpusEntryLanguage entry)
        (corpusEntrySource entry)

printMeasurement :: Integer -> Int -> IO ()
printMeasurement nanos parsedFiles =
  putStrLn (show nanos ++ " " ++ show parsedFiles)

loadCorpus :: FilePath -> IO [CorpusEntry]
loadCorpus path = do
  bytes <- BS.readFile path
  case decodeCorpus bytes of
    Left err -> do
      hPutStrLn stderr (path ++ ": " ++ err)
      exitFailure
    Right entries -> evaluate (entries `deepseq` entries)
