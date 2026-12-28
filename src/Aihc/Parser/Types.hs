{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeFamilies #-}

module Aihc.Parser.Types
  ( TokStream (..),
    arrowInDelimiters,
    commaCanFollow,
    streamTokenAhead,
    TraceEntry (..),
    Trace (..),
    mkTokStream,
    mkTokStreamModule,
    mkTokStreamFromTokens,
    setTokStreamLayout,
    takeTokStreamPragma,
    enableTokStreamTrace,
    discardLastTraceEntry,
    discardTraceEntriesFrom,
    discardTraceRange,
    runTokStreamParser,
    ParserErrorComponent (..),
    FoundToken (..),
    mkFoundToken,
    ParseErrorBundle,
    ParseResult (..),
    rebuildStream,
    startOfInputSpan,
    ParserConfig (..),
    ParserWarning (..),
    TokenWarnings (..),
    tokenWarning,
  )
where

import Aihc.Parser.Lex
  ( LayoutState (..),
    LexToken (..),
    LexTokenKind (..),
    TokenOrigin (..),
    layoutTransition,
    mkInitialLayoutState,
    mkInitialLexerState,
    readModuleHeaderExtensions,
    scanAllTokens,
  )
import Aihc.Parser.Syntax.Core (Extension (..), ExtensionSet, Pragma (..), SourceSpan, applyExtensionSettings, applyImpliedExtensions, memberExtension, mkExtensionSet, sourceSpanEndOffset, sourceSpanStartOffset, pattern SourceSpan)
import Control.Applicative ((<|>))
import Data.Char (isAlphaNum)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Text.Megaparsec qualified as MP
import Text.Megaparsec.Error qualified as MPE
import Text.Megaparsec.Stream (Stream (..))

-- | Raw Megaparsec parse error bundle for low-level parser entry points.
type ParseErrorBundle = MPE.ParseErrorBundle TokStream ParserErrorComponent

data FoundToken = FoundToken
  { foundTokenText :: !Text,
    foundTokenKind :: !(Maybe LexTokenKind),
    foundTokenSpan :: !SourceSpan,
    foundTokenOrigin :: !TokenOrigin
  }
  deriving (Eq, Ord, Show)

data ParserErrorComponent
  = UnexpectedTokenExpecting
  { unexpectedFound :: Maybe FoundToken,
    unexpectedExpecting :: Text,
    unexpectedContext :: [Text]
  }
  deriving (Eq, Ord, Show)

instance MPE.ShowErrorComponent ParserErrorComponent where
  showErrorComponent (UnexpectedTokenExpecting _ expecting _) = "expecting " <> T.unpack expecting

mkFoundToken :: LexToken -> FoundToken
mkFoundToken tok =
  FoundToken
    { foundTokenText = lexTokenText tok,
      foundTokenKind = Just (lexTokenKind tok),
      foundTokenSpan = lexTokenSpan tok,
      foundTokenOrigin = lexTokenOrigin tok
    }

-- | Token stream backed by a shared lazy raw token list and a layout overlay.
--
-- The raw token list (@tokStreamRawTokens@) is produced lazily by scanning the
-- input once. Backtracking never causes characters to be re-scanned — it only
-- restores a pointer into this shared list. The layout overlay
-- (@tokStreamLayoutState@) runs 'layoutTransition' on each raw token to produce
-- virtual @{@, @;@, @}@ tokens. This allows the parser to influence layout
-- decisions (e.g., by closing implicit layout contexts via
-- 'closeImplicitLayoutContext').
data TokStream = TokStream
  { -- | Shared lazy list of raw tokens (never re-scanned on backtrack).
    tokStreamRawTokens :: [LexToken],
    -- | Layout engine state (context stack and pending layout).
    tokStreamLayoutState :: LayoutState,
    -- | Tokens ready for the parser, including virtual layout tokens.
    tokStreamBuffer :: [LexToken],
    -- | Hidden pragmas that appeared before the next source token.
    -- Parsers may inspect these explicitly, but they never participate in the
    -- ordinary token stream.
    tokStreamPendingPragmas :: [(SourceSpan, Pragma)],
    tokStreamPrevToken :: Maybe LexToken,
    tokStreamExtensionSet :: ExtensionSet,
    -- | Whether this stream has already emitted TkEOF.
    -- After EOF is emitted, 'take1_' returns Nothing.
    tokStreamEOFEmitted :: !Bool,
    -- | The tokens that the parser took from this stream, newest first. The
    -- trace is 'Nothing' unless a caller enables it with
    -- 'enableTokStreamTrace', because a trace keeps every token alive.
    tokStreamTrace :: !(Maybe Trace),
    -- | The warnings for the tokens that the parser took from this stream.
    tokStreamWarnings :: !TokenWarnings,
    -- | Memoized result of stepping this stream by one token. Lookahead and
    -- backtracking step the same position many times; sharing the successor
    -- means the layout transition for each raw token runs once.
    --
    -- Never update the other fields with record syntax: build streams with
    -- 'buildTokStream' so this field stays consistent.
    tokStreamNext :: Maybe (LexToken, TokStream),
    -- | Memoized scan of the delimiters, if the previous token opened them. The
    -- scan of the outer delimiters uses the scans of the nested ones. Thus the
    -- scan of nested delimiters takes linear time. Other positions have no
    -- memoized scan, because most positions never need it.
    tokStreamDelimiterScan :: !(Maybe DelimiterScan)
  }

-- | The result of a scan from a position to the end of the open delimiters.
data DelimiterScan = DelimiterScan
  { -- | Whether the first element can have a @->@ outside of nested
    -- delimiters. The value can be 'True' for a @->@ that is not a view arrow,
    -- for example in a case alternative.
    delimiterHasArrow :: !Bool,
    -- | The stream after the closing delimiter, or 'Nothing' if the delimiters
    -- do not close.
    delimiterRest :: !(Maybe TokStream)
  }

-- | Whether the element that starts at this position of the open delimiters
-- can have a @->@ outside of nested delimiters.
arrowInDelimiters :: TokStream -> Bool
arrowInDelimiters stream =
  delimiterHasArrow $
    fromMaybe (scanDelimiters False stream) (tokStreamDelimiterScan stream)

-- | Find a token outside of nested delimiters. The function gets the kind of
-- each token that is not in delimiters that open after this position. It gives
-- 'Just' to stop the scan with a result. The scan gives 'False' at a virtual
-- token, at a delimiter that closes outer delimiters, and at the end of the
-- input.
--
-- The scan jumps over nested delimiters with their memoized scans. Thus a scan
-- at each level of nested delimiters takes linear time.
streamTokenAhead :: (LexTokenKind -> Maybe Bool) -> TokStream -> Bool
streamTokenAhead test = go
  where
    go stream =
      case tokStreamNext stream of
        Nothing -> False
        Just (tok, next)
          | lexTokenOrigin tok == InsertedLayout -> False
          | otherwise ->
              case lexTokenKind tok of
                TkEOF -> False
                kind
                  | Just result <- test kind -> result
                  | opensDelimiters kind -> maybe False go (tokStreamDelimiterScan next >>= delimiterRest)
                  | closesDelimiters kind -> False
                  | otherwise -> go next
{-# INLINE streamTokenAhead #-}

-- | Scan from a position in delimiters. The scan examines only the kinds of
-- the tokens. If @toEnd@ is 'False', the scan stops when it knows
-- 'delimiterHasArrow', and 'delimiterRest' is not correct. Thus the parser does
-- not scan to the end of a long list from each element.
--
-- The scan does not know where the parser closes a layout block, for example at
-- @in@. Thus the layout of the stream can be wrong after a block in the
-- delimiters. A virtual token can end the element, but it must not end the
-- search for the closing delimiter.
scanDelimiters :: Bool -> TokStream -> DelimiterScan
scanDelimiters toEnd = go 0 FirstElement False
  where
    -- @blocks@ is the number of open layout blocks.
    go :: Int -> ScanElement -> Bool -> TokStream -> DelimiterScan
    go !blocks !element !hasArrow stream =
      case tokStreamNext stream of
        Nothing -> unclosed
        Just (tok, next)
          | lexTokenOrigin tok == InsertedLayout ->
              case lexTokenKind tok of
                TkSpecialLBrace -> go (blocks + 1) element hasArrow next
                TkSpecialRBrace | blocks > 0 -> go (blocks - 1) element hasArrow next
                _
                  | blocks > 0 -> continue
                  | otherwise -> endElement next
          | otherwise ->
              case lexTokenKind tok of
                TkEOF -> unclosed
                TkReservedRightArrow
                  | element == LaterElement -> continue
                  | toEnd -> go blocks element True next
                  | otherwise -> DelimiterScan True Nothing
                TkSpecialComma | element == FirstElement -> endElement next
                kind
                  | opensDelimiters kind -> maybe unclosed (go blocks element hasArrow) (tokStreamDelimiterScan next >>= delimiterRest)
                  | closesDelimiters kind -> DelimiterScan hasArrow (Just next)
                  | element == FirstElement, commaCanFollow kind -> go blocks FirstElementWithCommas hasArrow next
                  | otherwise -> continue
          where
            continue = go blocks element hasArrow next
      where
        unclosed = DelimiterScan hasArrow Nothing
        endElement next
          | toEnd = go blocks LaterElement hasArrow next
          | otherwise = unclosed

-- | The part of the delimiters that a scan is in.
data ScanElement
  = -- | The first element. A comma ends it.
    FirstElement
  | -- | The first element after a token for which 'commaCanFollow' is 'True'.
    -- It is not known which comma ends the element.
    FirstElementWithCommas
  | LaterElement
  deriving (Eq)

-- | Whether an expression that starts with this token can have a comma outside
-- of delimiters, as in @if | a, b -> c@ and @let a, b :: Int in a@.
commaCanFollow :: LexTokenKind -> Bool
commaCanFollow kind =
  case kind of
    TkKeywordCase -> True
    TkKeywordDo -> True
    TkKeywordIf -> True
    TkKeywordLet -> True
    TkKeywordMdo -> True
    TkKeywordOf -> True
    TkKeywordRec -> True
    TkKeywordWhere -> True
    TkReservedBackslash -> True
    _ -> False

opensDelimiters :: LexTokenKind -> Bool
opensDelimiters kind =
  case kind of
    TkSpecialLParen -> True
    TkSpecialUnboxedLParen -> True
    TkSpecialLBracket -> True
    TkSpecialLBrace -> True
    TkBananaOpen -> True
    TkTHExpQuoteOpen -> True
    TkTHTypedQuoteOpen -> True
    TkTHDeclQuoteOpen -> True
    TkTHTypeQuoteOpen -> True
    TkTHPatQuoteOpen -> True
    _ -> False

closesDelimiters :: LexTokenKind -> Bool
closesDelimiters kind =
  case kind of
    TkSpecialRParen -> True
    TkSpecialUnboxedRParen -> True
    TkSpecialRBracket -> True
    TkSpecialRBrace -> True
    TkBananaClose -> True
    TkTHExpQuoteClose -> True
    TkTHTypedQuoteClose -> True
    _ -> False

-- | One token that the parser took from the stream. The token can be real or
-- virtual. A discarded token is a token that the parser took but did not keep
-- in the AST, for example a trailing comma or an extra semicolon.
data TraceEntry = TraceEntry
  { traceToken :: !LexToken,
    traceDiscarded :: !Bool
  }
  deriving (Eq, Show)

-- | The entries of a token trace, newest first, with their count.
data Trace = Trace
  { traceLength :: !Int,
    traceEntries :: [TraceEntry]
  }
  deriving (Eq, Show)

-- -- Manual Eq instance — we skip tokStreamRawTokens since list position is not
-- -- efficiently comparable and Megaparsec tracks offset separately.
-- instance Eq TokStream where
--   a == b =
--     tokStreamLayoutState a == tokStreamLayoutState b
--       && tokStreamPendingPragmas a == tokStreamPendingPragmas b
--       && tokStreamPrevToken a == tokStreamPrevToken b
--       && tokStreamExtensions a == tokStreamExtensions b
--       && tokStreamEOFEmitted a == tokStreamEOFEmitted b

-- -- Manual Ord instance
-- instance Ord TokStream where
--   compare a b =
--     compare (tokStreamEOFEmitted a) (tokStreamEOFEmitted b)

-- Manual Show instance
instance Show TokStream where
  show ts =
    "TokStream { eofEmitted = "
      <> show (tokStreamEOFEmitted ts)
      <> ", pendingPragmas = "
      <> show (length (tokStreamPendingPragmas ts))
      <> ", prevToken = "
      <> show (tokStreamPrevToken ts)
      <> ", extensionSet = "
      <> show (tokStreamExtensionSet ts)
      <> " }"

-- | Create a TokStream for parsing expressions/declarations (no module layout).
mkTokStream :: FilePath -> [Extension] -> Text -> TokStream
mkTokStream sourceName exts input =
  let (env, lexSt) = mkInitialLexerState sourceName exts input
   in normalizeTokStreamParts
        (scanAllTokens env lexSt)
        (mkInitialLayoutState False exts)
        []
        []
        Nothing
        (mkExtensionSet exts)
        False
        Nothing
        noTokenWarnings

-- | Create a TokStream for parsing full modules (with module-body layout).
-- Also bootstraps LANGUAGE pragma extensions from the module header.
mkTokStreamModule :: FilePath -> [Extension] -> Text -> TokStream
mkTokStreamModule sourceName baseExts input =
  let (env, lexSt) = mkInitialLexerState sourceName effectiveExts input
   in normalizeTokStreamParts
        (scanAllTokens env lexSt)
        (mkInitialLayoutState True effectiveExts)
        []
        []
        Nothing
        (mkExtensionSet effectiveExts)
        False
        Nothing
        noTokenWarnings
  where
    headerSettings = readModuleHeaderExtensions input
    effectiveExts = applyExtensionSettings (applyImpliedExtensions baseExts) headerSettings

-- | Create a TokStream from pre-lexed tokens (for testing/compatibility).
-- Layout tokens must already be inserted in the token list.
mkTokStreamFromTokens :: [LexToken] -> TokStream
mkTokStreamFromTokens toks =
  let (env, lexSt) = mkInitialLexerState "<tokens>" [] ""
   in normalizeTokStreamParts
        (scanAllTokens env lexSt)
        (mkInitialLayoutState False [])
        toks
        []
        Nothing
        (mkExtensionSet [])
        False
        Nothing
        noTokenWarnings

-- | Replace the layout state and buffer of a stream. The result is a fresh
-- stream with a consistent memoized successor.
setTokStreamLayout :: LayoutState -> [LexToken] -> TokStream -> TokStream
setTokStreamLayout layoutState buffer ts =
  buildTokStream
    (tokStreamRawTokens ts)
    layoutState
    buffer
    (tokStreamPendingPragmas ts)
    (tokStreamPrevToken ts)
    (tokStreamExtensionSet ts)
    (tokStreamEOFEmitted ts)
    (tokStreamTrace ts)
    (tokStreamWarnings ts)

-- | Set the pending hidden pragmas of a stream after the parser took a
-- pragma with the given span. The pragma is then the previous token of the
-- stream, unless the parser already took a later token. Thus a block that the
-- parse-error rule closes after the pragma ends at the pragma.
takeTokStreamPragma :: SourceSpan -> Pragma -> [(SourceSpan, Pragma)] -> TokStream -> TokStream
takeTokStreamPragma pragmaSpan pragma pendingPragmas ts =
  buildTokStream
    (tokStreamRawTokens ts)
    (tokStreamLayoutState ts)
    (tokStreamBuffer ts)
    pendingPragmas
    prevToken
    (tokStreamExtensionSet ts)
    (tokStreamEOFEmitted ts)
    (tokStreamTrace ts)
    (tokStreamWarnings ts)
  where
    prevToken =
      case tokStreamPrevToken ts of
        Just prev
          | sourceSpanEndOffset (lexTokenSpan prev) >= sourceSpanEndOffset pragmaSpan -> Just prev
        _ ->
          Just
            LexToken
              { lexTokenKind = TkPragma pragma,
                lexTokenText = pragmaRawText pragma,
                lexTokenSpan = pragmaSpan,
                lexTokenStartCol = 0,
                lexTokenOrigin = FromSource,
                lexTokenAtLineStart = False
              }

-- | Start the trace of a stream. The trace then records each token that the
-- parser takes. Use 'discardLastTraceEntry' to mark a token that the AST does
-- not keep.
enableTokStreamTrace :: TokStream -> TokStream
enableTokStreamTrace ts =
  buildTokStream
    (tokStreamRawTokens ts)
    (tokStreamLayoutState ts)
    (tokStreamBuffer ts)
    (tokStreamPendingPragmas ts)
    (tokStreamPrevToken ts)
    (tokStreamExtensionSet ts)
    (tokStreamEOFEmitted ts)
    (Just (Trace 0 []))
    (tokStreamWarnings ts)

-- | Mark the newest trace entry as discarded. This has no effect when the
-- trace is not enabled.
discardLastTraceEntry :: TokStream -> TokStream
discardLastTraceEntry ts =
  case tokStreamTrace ts of
    Just (Trace len _) -> discardTraceEntriesFrom (len - 1) ts
    Nothing -> ts

-- | Mark each trace entry from the given position as discarded. Position 0 is
-- the oldest entry. Use the 'traceLength' from before a parser to mark each
-- token that the parser took. This has no effect when the trace is not
-- enabled.
discardTraceEntriesFrom :: Int -> TokStream -> TokStream
discardTraceEntriesFrom start ts =
  case tokStreamTrace ts of
    Just (Trace len _) -> discardTraceRange start len ts
    Nothing -> ts

-- | Mark the trace entries at positions @start@ to @end - 1@ as discarded.
-- Position 0 is the oldest entry. This has no effect when the trace is not
-- enabled.
discardTraceRange :: Int -> Int -> TokStream -> TokStream
discardTraceRange start end ts =
  case tokStreamTrace ts of
    Just (Trace len entries)
      | start < end && start < len ->
          buildTokStream
            (tokStreamRawTokens ts)
            (tokStreamLayoutState ts)
            (tokStreamBuffer ts)
            (tokStreamPendingPragmas ts)
            (tokStreamPrevToken ts)
            (tokStreamExtensionSet ts)
            (tokStreamEOFEmitted ts)
            (Just (Trace len (markRange entries)))
            (tokStreamWarnings ts)
      where
        -- The entries are newest first, so position p is at index len - 1 - p.
        newest = len - min end len
        count = min end len - start
        markRange entries' =
          let (newer, rest) = splitAt newest entries'
              (marked, older) = splitAt count rest
           in newer <> map (\entry -> entry {traceDiscarded = True}) marked <> older
    _ -> ts

-- | Build a stream whose memoized successor is computed from its fields.
buildTokStream :: [LexToken] -> LayoutState -> [LexToken] -> [(SourceSpan, Pragma)] -> Maybe LexToken -> ExtensionSet -> Bool -> Maybe Trace -> TokenWarnings -> TokStream
buildTokStream rawTokens layoutState buffer pendingPragmas prevToken extensionSet eofEmitted trace warnings =
  let ts =
        TokStream
          { tokStreamRawTokens = rawTokens,
            tokStreamLayoutState = layoutState,
            tokStreamBuffer = buffer,
            tokStreamPendingPragmas = pendingPragmas,
            tokStreamPrevToken = prevToken,
            tokStreamExtensionSet = extensionSet,
            tokStreamEOFEmitted = eofEmitted,
            tokStreamTrace = trace,
            tokStreamWarnings = warnings,
            tokStreamNext = stepOne ts,
            tokStreamDelimiterScan =
              case prevToken of
                Just tok
                  | lexTokenOrigin tok == FromSource,
                    opensDelimiters (lexTokenKind tok) ->
                      Just (scanDelimiters True ts)
                _ -> Nothing
          }
   in ts

-- | Advance through layout and hidden tokens until the stream is ready for
-- 'stepOne'. Keeping the stream fields separate lets a token step normalize
-- its successor without first allocating an intermediate 'TokStream'.
normalizeTokStreamParts :: [LexToken] -> LayoutState -> [LexToken] -> [(SourceSpan, Pragma)] -> Maybe LexToken -> ExtensionSet -> Bool -> Maybe Trace -> TokenWarnings -> TokStream
normalizeTokStreamParts rawTokens layoutState buffer pendingPragmas prevToken extensionSet eofEmitted trace warnings
  | eofEmitted = finish rawTokens layoutState buffer pendingPragmas
  | otherwise = go rawTokens layoutState buffer pendingPragmas
  where
    finish rawTokens' layoutState' buffer' pendingPragmas' =
      buildTokStream rawTokens' layoutState' buffer' pendingPragmas' prevToken extensionSet eofEmitted trace warnings

    go rawTokens' layoutState' buffer' pendingPragmas' =
      case buffer' of
        tok : rest ->
          case lexTokenKind tok of
            TkPragma pragma' ->
              go rawTokens' layoutState' rest (pendingPragmas' <> [(lexTokenSpan tok, pragma')])
            TkLineComment -> go rawTokens' layoutState' rest pendingPragmas'
            TkBlockComment -> go rawTokens' layoutState' rest pendingPragmas'
            _ -> finish rawTokens' layoutState' buffer' pendingPragmas'
        [] ->
          case rawTokens' of
            [] -> finish [] layoutState' [] pendingPragmas'
            rawTok : rawRest ->
              case layoutTransition layoutState' rawTok of
                (allToks, laySt') -> go rawRest laySt' allToks pendingPragmas'

-- | A warning of the parser. A warning does not change the parse result.
--
-- The record has no type for the kind of the warning. Thus a new warning
-- adds a flag name and does not change this API.
data ParserWarning = ParserWarning
  { parserWarningSpan :: !SourceSpan,
    -- | The name of the GHC warning flag for the warning, without @-W@,
    -- for example @operator-whitespace-ext-conflict@.
    parserWarningFlag :: !Text,
    parserWarningMessage :: !Text
  }
  deriving (Eq, Show)

-- | An operator that an extension reads in a different way when the operator
-- is in a prefix position.
data OperatorWhitespaceSymbol
  = -- | @%x@ is a multiplicity annotation with @LinearTypes@.
    PrefixPercent
  | -- | @$x@ is an untyped splice with @TemplateHaskell@.
    PrefixDollar
  | -- | @$$x@ is a typed splice with @TemplateHaskell@.
    PrefixDollarDollar

-- | The warning for an operator that has no space after it, when an
-- extension that is off gives a different meaning to the operator in that
-- position. GHC reports this as @-Woperator-whitespace-ext-conflict@.
operatorWhitespaceExtConflict :: SourceSpan -> OperatorWhitespaceSymbol -> ParserWarning
operatorWhitespaceExtConflict warningSpan symbol =
  ParserWarning
    { parserWarningSpan = warningSpan,
      parserWarningFlag = "operator-whitespace-ext-conflict",
      parserWarningMessage =
        "The prefix operator `"
          <> operator
          <> "` starts "
          <> meaning
          <> " when the "
          <> extension
          <> " extension is on. Put a space after the operator."
    }
  where
    (operator, meaning, extension) =
      case symbol of
        PrefixPercent -> ("%", "a multiplicity annotation", "LinearTypes")
        PrefixDollar -> ("$", "an untyped splice", "TemplateHaskell")
        PrefixDollarDollar -> ("$$", "a typed splice", "TemplateHaskell")

-- | The warnings for the tokens that the parser took from a stream.
data TokenWarnings = TokenWarnings
  { -- | If the last token of the stream is a virtual layout token, the source
    -- token before the virtual tokens. A virtual token is not in the source,
    -- thus it must not hide the source token from the warning rules.
    tokenWarningsSourceToken :: !(Maybe LexToken),
    -- | The warnings, newest first.
    tokenWarningsRecorded :: ![ParserWarning]
  }

noTokenWarnings :: TokenWarnings
noTokenWarnings = TokenWarnings Nothing []

-- | Add the warning for a token that the parser takes, if the token has one.
-- The second list is the tokens of the buffer that follow the token.
recordTokenWarning :: TokStream -> LexToken -> [LexToken] -> TokenWarnings
recordTokenWarning ts tok rest =
  case lexTokenOrigin tok of
    InsertedLayout -> TokenWarnings previous recorded
    FromSource
      | Just warningAt <- tokenWarning (tokStreamExtensionSet ts) (lexTokenKind tok),
        Just warning <- warningAt previous tok next ->
          TokenWarnings Nothing (warning : recorded)
      | isJust hidden -> TokenWarnings Nothing recorded
      | otherwise -> warnings
  where
    warnings@(TokenWarnings hidden recorded) = tokStreamWarnings ts
    previous = hidden <|> tokStreamPrevToken ts
    next = listToMaybe (filter ((== FromSource) . lexTokenOrigin) rest <> tokStreamRawTokens ts)

-- | The warning rule for a token, if a token of this kind can have a warning.
-- The arguments of the rule are the token before the token, the token, and the
-- token after it.
--
-- The two parsers use this function, thus they give the same warnings. Most
-- tokens have no rule, thus a caller can examine the kind before it makes the
-- three tokens.
tokenWarning :: ExtensionSet -> LexTokenKind -> Maybe (Maybe LexToken -> LexToken -> Maybe LexToken -> Maybe ParserWarning)
tokenWarning extensions kind = do
  symbol <- operatorWhitespaceSymbol extensions kind
  pure $ \previous tok next ->
    if not (precededByClosingToken tok previous) && followedByOpeningToken tok next
      then Just (operatorWhitespaceExtConflict (lexTokenSpan tok) symbol)
      else Nothing

-- | The operators that an extension reads in a different way in a prefix
-- position, when that extension is off.
operatorWhitespaceSymbol :: ExtensionSet -> LexTokenKind -> Maybe OperatorWhitespaceSymbol
operatorWhitespaceSymbol extensions kind =
  case kind of
    TkPrefixPercent | linearTypesOff -> Just PrefixPercent
    TkVarSym "%" | linearTypesOff -> Just PrefixPercent
    TkVarSym "$" | templateHaskellOff -> Just PrefixDollar
    TkVarSym "$$" | templateHaskellOff -> Just PrefixDollarDollar
    _ -> Nothing
  where
    linearTypesOff = not (memberExtension LinearTypes extensions)
    templateHaskellOff = not (memberExtension TemplateHaskell extensions || memberExtension TemplateHaskellQuotes extensions)

-- | Whether the token before an operator touches the operator and ends an
-- expression. The rule is the rule of GHC for a closing token. A comment is
-- not a token here, so it shows as a gap between the tokens. A pragma does not
-- end an expression.
precededByClosingToken :: LexToken -> Maybe LexToken -> Bool
precededByClosingToken tok previous =
  case previous of
    Just prev
      | not (isPragma (lexTokenKind prev)),
        sourceSpanEndOffset (lexTokenSpan prev) == sourceSpanStartOffset (lexTokenSpan tok),
        Just (_, c) <- T.unsnoc (lexTokenText prev) ->
          c == ')' || c == ']' || c == '"' || c == '\'' || c == '_' || c == '}' || c == '⟧' || c == '⦈' || isAlphaNum c
    _ -> False
  where
    isPragma kind =
      case kind of
        TkPragma _ -> True
        _ -> False

-- | Whether the token after an operator touches the operator and starts an
-- expression. The rule is the rule of GHC for an opening token.
followedByOpeningToken :: LexToken -> Maybe LexToken -> Bool
followedByOpeningToken tok following =
  case following of
    Just next
      | sourceSpanStartOffset (lexTokenSpan next) == sourceSpanEndOffset (lexTokenSpan tok),
        Just (c, _) <- T.uncons (lexTokenText next) ->
          c == '(' || c == '[' || c == '"' || c == '\'' || c == '_' || c == '⟦' || c == '⦇' || isAlphaNum c || (c == '{' && not ("{-" `T.isPrefixOf` lexTokenText next))
    _ -> False

-- | Step one token from the stream. This is the core primitive used by all
-- Stream methods; its result is memoized in 'tokStreamNext'.
--
-- Tokens are produced in two phases:
--
-- 1. Drain any buffered tokens from the layout state (virtual braces/semicolons
--    from 'layoutTransition' or 'closeImplicitLayoutContext').
-- 2. Fetch the next raw token from the shared lazy list and run
--    'layoutTransition' to produce virtual layout tokens and the raw token
--    itself. The first token is returned; the rest are buffered.
--
-- Because the raw token list is a shared lazy list, backtracking to an earlier
-- stream position is O(1) and never re-scans characters.
stepOne :: TokStream -> Maybe (LexToken, TokStream)
stepOne ts
  | tokStreamEOFEmitted ts = Nothing
  | otherwise =
      case tokStreamBuffer ts of
        -- Drain buffered tokens first (virtual braces/semicolons)
        tok : rest ->
          let kind = lexTokenKind tok
              isEOF = case kind of
                TkEOF -> True
                _ -> False
              pendingPragmas =
                case lexTokenOrigin tok of
                  InsertedLayout -> tokStreamPendingPragmas ts
                  FromSource
                    | TkSpecialSemicolon <- kind -> tokStreamPendingPragmas ts
                    | otherwise -> []
              -- The successor is demanded as soon as the parser asks for the
              -- token after this one, which is what almost always happens, so
              -- building it here avoids a thunk per token.
              !next =
                normalizeTokStreamParts
                  (tokStreamRawTokens ts)
                  (tokStreamLayoutState ts)
                  rest
                  pendingPragmas
                  (Just tok)
                  (tokStreamExtensionSet ts)
                  isEOF
                  (fmap (\(Trace len entries) -> Trace (len + 1) (TraceEntry tok False : entries)) (tokStreamTrace ts))
                  (recordTokenWarning ts tok rest)
           in Just (tok, next)
        [] ->
          Nothing

-- | Build a stream a second time, for locating errors after a parse.
--
-- Error rendering walks a stream from offset 0. Reusing the stream that was
-- parsed would keep its memoized successor chain alive for the whole parse,
-- which 'runTokStreamParser' is careful to avoid. This function is not
-- inlined so that GHC cannot share the rebuilt stream with the parsed one by
-- common-subexpression elimination.
rebuildStream :: (a -> TokStream) -> a -> TokStream
rebuildStream build = build
{-# NOINLINE rebuildStream #-}

-- | The empty span at the start of the input. Used when a stream has no
-- token to locate something at.
startOfInputSpan :: SourceSpan
startOfInputSpan = SourceSpan 0 0

-- | Run a token parser from the start of a stream.
--
-- The position state that Megaparsec keeps for error rendering is detached
-- from the stream, so the memoized successor chain can be collected as the
-- parser advances.
runTokStreamParser :: MP.Parsec ParserErrorComponent TokStream a -> FilePath -> TokStream -> Either ParseErrorBundle a
runTokStreamParser parser sourceName ts =
  snd (MP.runParser' parser initialState)
  where
    initialState =
      MP.State
        { MP.stateInput = ts,
          MP.stateOffset = 0,
          MP.statePosState =
            MP.PosState
              { MP.pstateInput = detachedStream,
                MP.pstateOffset = 0,
                MP.pstateSourcePos = MP.initialPos sourceName,
                MP.pstateTabWidth = MP.defaultTabWidth,
                MP.pstateLinePrefix = ""
              },
          MP.stateParseErrors = []
        }
    detachedStream = buildTokStream [] (tokStreamLayoutState ts) [] [] Nothing (tokStreamExtensionSet ts) True Nothing noTokenWarnings

instance Stream TokStream where
  type Token TokStream = LexToken
  type Tokens TokStream = [LexToken]

  tokenToChunk _ tok = [tok]
  tokensToChunk _ = id
  chunkToTokens _ = id
  chunkLength _ = length
  chunkEmpty _ = null

  take1_ = tokStreamNext

  takeN_ n ts
    | n <= 0 = Just ([], ts)
    | otherwise = go n [] ts
    where
      go 0 acc s = Just (reverse acc, s)
      go k acc s =
        case tokStreamNext s of
          Nothing
            | null acc -> Nothing
            | otherwise -> Just (reverse acc, s)
          Just (tok, s') -> go (k - 1) (tok : acc) s'

  takeWhile_ f =
    go []
    where
      go acc s =
        case tokStreamNext s of
          Nothing -> (reverse acc, s)
          Just (tok, s')
            | f tok -> go (tok : acc) s'
            | otherwise ->
                -- Put the non-matching token back by using the pre-step state
                (reverse acc, s)

data ParserConfig = ParserConfig
  { parserSourceName :: FilePath,
    parserExtensions :: [Extension]
  }
  deriving (Eq, Show)

data ParseResult a
  = ParseOk a
  | ParseErr [(SourceSpan, Text)]
