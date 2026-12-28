-- | A target for @aihc fuzz@.
--
-- The program reads one module from its standard input, and parses it with
-- aihc-parser and with ghc-lib-parser. It fails when only one parser gives an
-- error, or when the syntax trees are different.
--
-- The fuzzer keeps one input for each different error message, and it does
-- not compare the numbers in the messages. Thus a message must not contain
-- the input. The option @--explain@ adds the details, and they can contain the
-- input. Use it only to examine a failure.
module Main (main) where

import Aihc.Parser.Compat.Module (compareModule, describeDisagreement, explainDisagreement)
import Control.Monad (when)
import Data.ByteString qualified as BS
import Data.Foldable (for_)
import Data.Text.Encoding (decodeUtf8Lenient)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, hSetEncoding, stderr, utf8)

main :: IO ()
main = do
  arguments <- getArgs
  hSetEncoding stderr utf8
  comparison <- compareModule . decodeUtf8Lenient <$> BS.getContents
  for_ (describeDisagreement comparison) $ \description -> do
    hPutStrLn stderr description
    when (arguments == ["--explain"]) $
      for_ (explainDisagreement comparison) (hPutStrLn stderr)
    exitFailure
