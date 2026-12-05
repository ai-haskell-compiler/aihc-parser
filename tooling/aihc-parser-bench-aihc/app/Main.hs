-- | The parser measurement that AIHC compiles.
--
-- Usage: @aihc-parser-bench-aihc (load|parse) CORPUS@
--
-- Both modes read and force the corpus. The @parse@ mode then parses each
-- entry and prints the parse time in nanoseconds. The @load@ mode prints
-- zero. The caller runs both modes with @AIHC_RTS_STATS@ set, and subtracts
-- the allocations of @load@ from the allocations of @parse@. The @parse@
-- mode also writes the number of files that did not parse to the standard
-- error stream.
module Main (main) where

import Aihc.Parser.Bench.CorpusFile (CorpusEntry (..), decodeCorpus)
import Aihc.Parser.Bench.Prepare (ParseResult (..), parseWithAihc)
import Control.DeepSeq (deepseq)
import Control.Exception (evaluate)
import Data.ByteString qualified as BS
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
      print (0 :: Integer)
    ["parse", path] -> do
      entries <- loadCorpus path
      start <- getMonotonicTimeNSec
      results <- evaluate (map parseEntry entries)
      _ <- evaluate (results `deepseq` ())
      end <- getMonotonicTimeNSec
      let failures = length (filter (/= ParseSuccess) results)
      hPutStrLn stderr (show failures ++ " of " ++ show (length entries) ++ " files did not parse")
      print (toInteger end - toInteger start)
    _ -> do
      hPutStrLn stderr "usage: aihc-parser-bench-aihc (load|parse) CORPUS"
      exitFailure
  where
    parseEntry entry =
      parseWithAihc
        (corpusEntryPath entry)
        (corpusEntryExtensions entry)
        (corpusEntryLanguage entry)
        (corpusEntrySource entry)

loadCorpus :: FilePath -> IO [CorpusEntry]
loadCorpus path = do
  bytes <- BS.readFile path
  case decodeCorpus bytes of
    Left err -> do
      hPutStrLn stderr (path ++ ": " ++ err)
      exitFailure
    Right entries -> evaluate (entries `deepseq` entries)
