-- | Internal parser entry points used by generative tests.
--
-- This module is exposed so the test-only @fuzz@ component can exercise the
-- token parsers compiled into the main library. It is not a stable public API.
module Aihc.Parser.Internal.Testing
  ( LexToken (..),
    LexTokenKind (..),
    TokenOrigin (..),
    checkPatternWith,
    lexModuleTokens,
    lexTokens,
    parseDeclFromTokens,
    parseExprFromTokens,
    parseImportDeclFromTokens,
    parseModuleFromTokens,
    parseModuleHeaderFromTokens,
    parsePatternFromTokens,
    parseTypeFromTokens,
    readModuleHeaderExtensions,
    scanRawTokens,

    -- * Parts of the header reader for the flat header scanner
    parsePragmaType,
    isCommentPragma,
    commentPragmaType,
    parseControlPragma,

    -- * Parts of the layout algorithm for the flat parser
    opensModuleBlock,

    -- * Parts of the lexer for the flat lexer
    LexerEnv (..),
    LexerState (..),
    mkLexerEnv,
    scanOneToken,
    isIdentStart,
    isIdentTail,
    isConIdStart,
    isVarIdentifierStartChar,
    isSymbolicOpChar,
    keywordTokenKind,
    reservedOpTokenKind,
    arrowOpTokenKind,
    unicodeOpTokenKind,
    prevTokenAllowsTightPrefix,
    prevTokenAllowsRecordDot,
    tokenEndsWithHash,

    -- * The warning rules for the flat parser
    tokenWarning,

    -- * The scan for a view arrow for the flat parser
    commaCanFollow,
  )
where

import Aihc.Parser.Internal.CheckPattern (checkPatternWith)
import Aihc.Parser.Internal.FromTokens
import Aihc.Parser.Lex
import Aihc.Parser.Lex.Pragmas (commentPragmaType, isCommentPragma, opensModuleBlock, parseControlPragma, parsePragmaType)
import Aihc.Parser.Syntax (Extension)
import Aihc.Parser.Types (commaCanFollow, tokenWarning)
import Data.Text (Text)

-- | The tokens of the lexer before the layout algorithm runs. The list has
-- the comments and the pragmas, and it ends with 'TkEOF'. The source name
-- goes into the spans of the tokens.
scanRawTokens :: FilePath -> [Extension] -> Text -> [LexToken]
scanRawTokens sourceName exts input =
  scanAllTokens lexerEnv lexerState
  where
    (lexerEnv, lexerState) = mkInitialLexerState sourceName exts input
