-- |
-- Module      : Aihc.Parser.Internal.Module
-- Description : Internal module parser
-- License     : Unlicense
--
-- Internal module containing the core module parser.
-- This is used by both 'Aihc.Parser' and 'Aihc.Parser.Internal.FromTokens'.
module Aihc.Parser.Internal.Module
  ( moduleParser,
    moduleParserWithWarnings,
  )
where

import Aihc.Parser.Internal.Common
  ( TokParser,
    closeAndExpectRBrace,
    consumedSpan,
    eofTok,
    expectedTok,
    lazy,
    optionalTok,
    peekTokenMaybe,
    skipSemicolons,
    spanStartAt,
  )
import Aihc.Parser.Internal.Decl (declParser)
import Aihc.Parser.Internal.Import (importDeclParser, languagePragmaParser, moduleHeaderParser)
import Aihc.Parser.Lex (LexTokenKind (..), lexTokenKind)
import Aihc.Parser.Syntax.Core (Decl, ImportDecl, Module (..))
import Aihc.Parser.Types (ParserWarning, TokStream (..), TokenWarnings (..))
import Control.Monad (void, when)
import Data.Maybe (isJust)
import Text.Megaparsec qualified as MP

data RecoverParseStep a
  = RecoverDone
  | RecoverParsed !a
  | RecoverFailed

-- | Parse the header and imports now, leaving declarations, their errors, and
-- the whole-module span suspended until the corresponding result is demanded.
moduleParser :: TokParser Module
moduleParser = fst <$> moduleParserWithWarnings

-- | Parse a module and give the warnings of the parser, in source order.
-- The warning list is lazy. It forces the declarations when it is demanded,
-- because the last token of the declarations can have a warning.
moduleParserWithWarnings :: TokParser (Module, [ParserWarning])
moduleParserWithWarnings = do
  startState <- MP.getParserState
  let !startInput = MP.stateInput startState
      !start = spanStartAt startState
  languagePragmas <- MP.many (languagePragmaParser <* skipSemicolons)
  mHeader <- MP.optional (moduleHeaderParser <* skipSemicolons)
  expectedTok TkSpecialLBrace
  imports <- importDeclsWithRecovery
  (decls, finalState, declsEnd) <-
    lazy
      ( declsWithRecovery
          <* skipSemicolons
          <* closeAndExpectRBrace
          <* MP.lookAhead eofTok
      )
  MP.updateParserState (\state -> state {MP.stateParseErrors = MP.stateParseErrors finalState})
  -- The declarations were parsed in a separate run. With a token trace, take
  -- the stream from the end of that run, so the trace has their tokens. This
  -- forces the declarations, so only a traced parse does it.
  when (isJust (tokStreamTrace startInput)) $
    MP.updateParserState (\state -> state {MP.stateInput = MP.stateInput finalState})
  -- The span is lazy in the end of the declarations, so it does not force
  -- their parse. It holds only 'start' and 'declsEnd', and not a parser
  -- state or a token stream.
  let moduleSpan = consumedSpan start declsEnd
  pure
    ( Module
        { moduleSourceSpan = moduleSpan,
          moduleHead = mHeader,
          moduleLanguagePragmas = concat languagePragmas,
          moduleImports = imports,
          moduleDecls = decls
        },
      reverse (tokenWarningsRecorded (tokStreamWarnings (MP.stateInput finalState)))
    )

importDeclsWithRecovery :: TokParser [ImportDecl]
importDeclsWithRecovery = recoverDeclLike (importDeclParser <* importEnd)
  where
    -- An import and the next item must have a separator between them. The
    -- layout algorithm gives a virtual separator for a new line. If there is a
    -- different token after the import, the import stays, and the parser
    -- continues at the next item.
    importEnd = MP.withRecovery (\err -> MP.registerParseError err *> skipUntilDeclBoundary) $ do
      next <- fmap lexTokenKind <$> peekTokenMaybe
      case next of
        Just TkSpecialSemicolon -> pure ()
        Just TkSpecialRBrace -> pure ()
        _ -> eofTok

declsWithRecovery :: TokParser [Decl]
declsWithRecovery = recoverDeclLike declParser

recoverDeclLike :: TokParser a -> TokParser [a]
recoverDeclLike parser = go []
  where
    go acc = do
      skipSemicolons
      step <- MP.withRecovery recoverParseError parseStep
      case step of
        RecoverDone -> pure (reverse acc)
        RecoverParsed parsed -> do
          skipSemicolons
          go (parsed : acc)
        RecoverFailed -> do
          skipSemicolons
          go acc

    parseStep = do
      mParsed <- MP.optional parser
      pure $ maybe RecoverDone RecoverParsed mParsed

    recoverParseError err = do
      MP.registerParseError err
      skipUntilDeclBoundary
      pure RecoverFailed

skipUntilDeclBoundary :: TokParser ()
skipUntilDeclBoundary = do
  _ <-
    MP.takeWhileP
      Nothing
      ( \tok ->
          let kind = lexTokenKind tok
           in kind /= TkSpecialSemicolon && kind /= TkSpecialRBrace
      )
  void (optionalTok TkSpecialSemicolon)
  -- The layout rule also applies in brackets. Thus a line with only a closing
  -- bracket can start with a virtual @;@. No declaration starts there.
  next <- fmap lexTokenKind <$> peekTokenMaybe
  when (maybe False continuesItem next) $ MP.anySingle *> skipUntilDeclBoundary
  where
    continuesItem kind =
      case kind of
        TkSpecialComma -> True
        TkSpecialRParen -> True
        TkSpecialUnboxedRParen -> True
        TkSpecialRBracket -> True
        TkTHExpQuoteClose -> True
        TkTHTypedQuoteClose -> True
        _ -> False
