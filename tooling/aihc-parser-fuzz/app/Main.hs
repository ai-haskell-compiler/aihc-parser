-- | A target for @aihc fuzz@.
--
-- The program reads one module from its standard input. It fails when a
-- parser raises an exception, or when the megaparsec parser and the flat
-- parser disagree. The rules of agreement are the rules of @BothParsers@ in
-- the test suite.
--
-- The fuzzer keeps one input for each different error message, and it does
-- not compare the numbers in the messages. Thus a message must not contain
-- the input. It has only the check that failed and the constructors at the
-- first difference.
module Main (main) where

import Aihc.Parser (ParseResult (..), ParserConfig (..), defaultConfig, formatParseErrors, parseModuleWithWarnings)
import Aihc.Parser.Internal.Flat (flatParseModuleImports, flatParseModuleWithWarnings, flatReadModuleHeaderExtensions, lexFlatImportTokens, lexFlatTokens, tokensToList)
import Aihc.Parser.Internal.Testing (LexToken (..), LexTokenKind (..), readModuleHeaderExtensions, scanRawTokens)
import Aihc.Parser.Syntax (LanguageEdition (Haskell2010Edition), Module (..), applyExtensionSettings, languageEditionExtensions)
import Control.Exception (evaluate)
import Control.Monad (unless, when)
import Data.ByteString qualified as BS
import Data.Char (isAlpha, isAlphaNum)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8Lenient)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  source <- decodeUtf8Lenient <$> BS.getContents
  let config = defaultConfig {parserExtensions = languageEditionExtensions Haskell2010Edition}
      name = parserSourceName config
      header = readModuleHeaderExtensions source
      extensions = applyExtensionSettings (parserExtensions config) header

  same "header extensions" header (flatReadModuleHeaderExtensions source)

  let flatTokens = tokensToList (lexFlatTokens name extensions source)
      importTokens = tokensToList (lexFlatImportTokens name extensions source)
  sameTokens "tokens" (filter (not . isComment) (scanRawTokens name extensions source)) flatTokens
  case reverse importTokens of
    end : rest | lexTokenKind end == TkEOF -> sameTokens "import tokens" (take (length rest) flatTokens) (reverse rest)
    _ -> failure "import tokens: no TkEOF at the end"

  let (errors, warnings, modu) = parseModuleWithWarnings config source
      (flatErrors, flatWarnings, flatModu) = flatParseModuleWithWarnings config source
  -- The text of the errors must not raise an exception.
  _ <- evaluate (T.length (T.pack (formatParseErrors name (Just source) errors <> formatParseErrors name (Just source) flatErrors)))
  _ <- evaluate (length (show warnings))
  case (null errors, null flatErrors) of
    (True, True) -> do
      same "module" modu flatModu
      same "warnings" warnings flatWarnings
      case flatParseModuleImports config source of
        ParseOk imports -> same "imports" (moduleHead modu, moduleImports modu) imports
        ParseErr _ -> failure "imports: only flatParseModuleImports gives an error"
    (True, False) -> failure "module: only the flat parser gives an error"
    (False, True) -> failure "module: only the megaparsec parser gives an error"
    (False, False) -> pure ()

isComment :: LexToken -> Bool
isComment token = lexTokenKind token `elem` [TkLineComment, TkBlockComment]

sameTokens :: String -> [LexToken] -> [LexToken] -> IO ()
sameTokens check expected actual =
  when (expected /= actual) $
    case dropWhile (uncurry (==)) (zip expected actual) of
      (old, new) : _
        | lexTokenKind old == lexTokenKind new -> failure (check <> ": " <> constructor old <> " has a different span, text, or flag")
        | otherwise -> failure (check <> ": megaparsec " <> constructor old <> ", flat " <> constructor new)
      [] -> failure (check <> ": one list is longer")
  where
    constructor = takeWhile isAlphaNum . show . lexTokenKind

same :: (Eq a, Show a) => String -> a -> a -> IO ()
same check expected actual =
  unless (expected == actual) $
    failure (check <> ": " <> firstDifference "the start" (words (show expected)) (words (show actual)))

-- | The first two words that are different, and the last constructor or field
-- before them. The fuzzer ignores the numbers. Thus only the constructor
-- tells which span is different.
firstDifference :: String -> [String] -> [String] -> String
firstDifference place expected actual =
  case (expected, actual) of
    (old : olds, new : news)
      | old == new -> firstDifference (if isName old then old else place) olds news
    _ -> "after " <> place <> ": megaparsec " <> describe expected <> ", flat " <> describe actual
  where
    isName word = all isAlphaNum name && any isAlpha name && name /= "SourceSpan"
      where
        name = dropWhile (`elem` "([{") word
    -- A word with quotes comes from the input, so the result does not show it.
    describe rest =
      case rest of
        [] -> "nothing"
        word : _
          | any (`elem` "\"'") word -> "a name or a literal"
          | otherwise -> word

failure :: String -> IO a
failure message = do
  hPutStrLn stderr message
  exitFailure
