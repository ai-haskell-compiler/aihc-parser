-- |
-- Module      : Aihc.Parser.Internal.Flat.Monad
-- Description : The parser monad of the flatparse parser
--
-- The flatparse parser reads a token array. The input of flatparse is a
-- byte string with one byte for each token, thus a flatparse position is a
-- token index. The environment holds the tokens, and the parser reads the
-- token at an index from the array.
--
-- = Commitment
--
-- The grammar is a port of the megaparsec grammar, and the two parsers must
-- accept the same inputs. Thus this module gives the megaparsec rule for
-- alternatives:
--
-- * Each failure is an error ('FP.err') that holds the index of the token
--   where the failure occurred.
--
-- * @p '<|>' q@ runs @q@ only if @p@ failed at the token where it started,
--   that is, without consuming a token. A failure after a consumed token
--   goes through.
--
-- * @'try' p@ moves the index of a failure back to the start of @p@.
--
-- flatparse runs an error handler at the start position of the parser that
-- failed, thus '<|>' backtracks correctly.
module Aihc.Parser.Internal.Flat.Monad
  ( P,
    Env (..),
    FlatError (..),
    runP,
    tokIndex,
    tokenAt,
    failHere,
    unsupported,
    (<|>),
    try,
    optional,
    many,
    some,
    lookAhead,
    guardP,
    peekToken,
    peekTokenKind,
    nextTokenIs,
    anySingle,
    tokenSatisfy,
    expectedTok,
    optionalTok,
    optionalTokThen,
    eofTok,
    withSpanAnn,
    withSpan,
    spanFrom,
    isExtensionEnabled,
  )
where

import Aihc.Parser.Internal.Testing (LexToken (..), LexTokenKind (..))
import Aihc.Parser.Syntax
  ( Extension,
    ExtensionSet,
    SourceSpan,
    memberExtension,
    mergeSourceSpans,
    sourceSpanEndCol,
    sourceSpanEndLine,
    sourceSpanEndOffset,
    sourceSpanStartCol,
    sourceSpanStartLine,
    sourceSpanStartOffset,
  )
import Control.Monad (unless)
import Data.ByteString qualified as BS
import Data.Text (Text)
import FlatParse.Stateful qualified as FP
import GHC.Arr (Array, listArray, unsafeAt)

-- | The environment of the parser.
data Env = Env
  { envTokens :: !(Array Int LexToken),
    envCount :: !Int,
    envExtensions :: !ExtensionSet
  }

-- | A failure of the parser.
data FlatError
  = -- | The parser failed at the token with this index.
    FlatFailure !Int
  | -- | The input has a form that the flatparse parser does not support
    -- yet.
    FlatUnsupported !Text

type P = FP.Parser Env FlatError

-- | Run a parser over a list of tokens. The last token must be 'TkEOF'.
--
-- A failure gives the span of the token where the parser failed.
runP :: P a -> ExtensionSet -> [LexToken] -> Either (Either Text SourceSpan) a
runP parser extensions tokens =
  case FP.runParser parser env 0 (BS.replicate count 0) of
    FP.OK value _ _ -> Right value
    FP.Err (FlatUnsupported reason) -> Left (Left reason)
    FP.Err (FlatFailure i) -> Left (Right (consumedSpan env i i))
    FP.Fail -> Left (Right (consumedSpan env count count))
  where
    count = length tokens
    env =
      Env
        { envTokens = listArray (0, count - 1) tokens,
          envCount = count,
          envExtensions = extensions
        }

-- | The index of the next token.
tokIndex :: P Int
tokIndex = do
  FP.Pos remaining <- FP.getPos
  env <- FP.ask
  pure (envCount env - remaining)
{-# INLINE tokIndex #-}

-- | The token at an index. The index must be less than the token count.
tokenAt :: Env -> Int -> LexToken
tokenAt env = unsafeAt (envTokens env)
{-# INLINE tokenAt #-}

-- | Fail at the next token.
failHere :: P a
failHere = do
  i <- tokIndex
  FP.err (FlatFailure i)

-- | Stop the parse: the input has a form that this parser does not support.
unsupported :: Text -> P a
unsupported = FP.err . FlatUnsupported

infixl 3 <|>

-- | Run the second parser if the first parser fails without consuming a
-- token.
(<|>) :: P a -> P a -> P a
p <|> q = do
  start <- tokIndex
  FP.withError p $ \e ->
    case e of
      FlatFailure i | i == start -> q
      _ -> FP.err e
{-# INLINE (<|>) #-}

-- | Run a parser. If it fails, it fails without consuming a token.
try :: P a -> P a
try p = do
  start <- tokIndex
  FP.withError p $ \e ->
    case e of
      FlatFailure _ -> FP.err (FlatFailure start)
      _ -> FP.err e
{-# INLINE try #-}

optional :: P a -> P (Maybe a)
optional p = (Just <$> p) <|> pure Nothing
{-# INLINE optional #-}

-- | Zero or more. A failure after a consumed token goes through.
many :: P a -> P [a]
many p = go []
  where
    go acc = do
      next <- optional p
      case next of
        Just x -> go (x : acc)
        Nothing -> pure (reverse acc)
{-# INLINE many #-}

some :: P a -> P [a]
some p = (:) <$> p <*> many p
{-# INLINE some #-}

-- | Run a parser and go back to the start position. A failure goes
-- through, as in megaparsec.
lookAhead :: P a -> P a
lookAhead = FP.lookahead
{-# INLINE lookAhead #-}

guardP :: Bool -> P ()
guardP ok = unless ok failHere
{-# INLINE guardP #-}

-- | The next token. Fail at the end of the input.
peekToken :: P LexToken
peekToken = do
  i <- tokIndex
  env <- FP.ask
  if i < envCount env
    then pure (tokenAt env i)
    else failHere
{-# INLINE peekToken #-}

-- | The kind of the next token, or 'Nothing' at the end of the input.
peekTokenKind :: P (Maybe LexTokenKind)
peekTokenKind = do
  i <- tokIndex
  env <- FP.ask
  pure $
    if i < envCount env
      then Just (lexTokenKind (tokenAt env i))
      else Nothing
{-# INLINE peekTokenKind #-}

nextTokenIs :: LexTokenKind -> P Bool
nextTokenIs expected = (== Just expected) <$> peekTokenKind
{-# INLINE nextTokenIs #-}

anySingle :: P LexToken
anySingle = tokenSatisfy Just
{-# INLINE anySingle #-}

-- | Take the next token if the function accepts it.
tokenSatisfy :: (LexToken -> Maybe a) -> P a
tokenSatisfy f = do
  i <- tokIndex
  env <- FP.ask
  if i < envCount env
    then case f (tokenAt env i) of
      Just value -> value <$ FP.skip 1
      Nothing -> failHere
    else failHere
{-# INLINE tokenSatisfy #-}

expectedTok :: LexTokenKind -> P ()
expectedTok expected =
  tokenSatisfy $ \tok ->
    if lexTokenKind tok == expected then Just () else Nothing
{-# INLINE expectedTok #-}

-- | Take the next token if it has the given kind, and tell if it did.
optionalTok :: LexTokenKind -> P Bool
optionalTok expected = do
  isNext <- nextTokenIs expected
  if isNext then True <$ FP.skip 1 else pure False
{-# INLINE optionalTok #-}

optionalTokThen :: LexTokenKind -> P a -> P (Maybe a)
optionalTokThen expected parser = do
  isNext <- nextTokenIs expected
  if isNext then Just <$> (FP.skip 1 *> parser) else pure Nothing
{-# INLINE optionalTokThen #-}

eofTok :: P ()
eofTok = expectedTok TkEOF

-- | Run a parser and give its result the span of the consumed tokens. The
-- span rules are the same as those of the megaparsec parser: a parser that
-- consumed no token gets the zero-width span at the start of the next
-- token.
withSpanAnn :: (SourceSpan -> a -> b) -> P a -> P b
withSpanAnn f parser = do
  start <- tokIndex
  out <- parser
  end <- tokIndex
  env <- FP.ask
  pure (f (consumedSpan env start end) out)
{-# INLINE withSpanAnn #-}

withSpan :: P (SourceSpan -> a) -> P a
withSpan = withSpanAnn (\parserSpan out -> out parserSpan)
{-# INLINE withSpan #-}

-- | The span of the tokens from the token index @start@ to the current
-- index.
spanFrom :: Int -> P SourceSpan
spanFrom start = do
  end <- tokIndex
  env <- FP.ask
  pure (consumedSpan env start end)
{-# INLINE spanFrom #-}

consumedSpan :: Env -> Int -> Int -> SourceSpan
consumedSpan env start end
  | start < envCount env =
      let next = lexTokenSpan (tokenAt env start)
       in if end > start
            then mergeSourceSpans next (lexTokenSpan (tokenAt env (end - 1)))
            else emptySpanAtStart next
  | otherwise = emptySpanAtEnd (lexTokenSpan (tokenAt env (envCount env - 1)))
  where
    emptySpanAtStart sp =
      sp
        { sourceSpanEndLine = sourceSpanStartLine sp,
          sourceSpanEndCol = sourceSpanStartCol sp,
          sourceSpanEndOffset = sourceSpanStartOffset sp
        }
    emptySpanAtEnd sp =
      sp
        { sourceSpanStartLine = sourceSpanEndLine sp,
          sourceSpanStartCol = sourceSpanEndCol sp,
          sourceSpanStartOffset = sourceSpanEndOffset sp
        }

isExtensionEnabled :: Extension -> P Bool
isExtensionEnabled ext = memberExtension ext . envExtensions <$> FP.ask
{-# INLINE isExtensionEnabled #-}
