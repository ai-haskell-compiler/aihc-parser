{-# LANGUAGE MultiWayIf #-}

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
--
-- = Layout
--
-- The lexer gives the tokens without the virtual tokens of the layout
-- algorithm. The parser does the layout rule itself, with the same result
-- as "Aihc.Parser.Lex.Layout":
--
-- * The environment holds the stack of layout contexts. A block parser
--   pushes a context with 'FP.local'. Thus the context ends when the block
--   parser returns.
--
-- * In an implicit layout context, the token primitives do not see a token
--   that comes after a virtual @;@ or @}@ of the layout algorithm. For the
--   parser, the input ends before such a token. Thus each parser stops where
--   the megaparsec parser finds a virtual token.
--
-- * A block parser ends when its items stop. This is the parse-error rule:
--   an implicit block ends at the first token that it cannot accept.
--
-- * 'layoutSemicolon' takes a virtual @;@. It writes the index of the token
--   after the @;@ to the state. Then the token primitives see the token.
module Aihc.Parser.Internal.Flat.Monad
  ( P,
    Env (..),
    LayoutCtx (..),
    BlockKind (..),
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
    peekRawTokenKindAt,
    peekTwoTokenKinds,
    scanTokens,
    prevTokenKind,
    layoutSemicolon,
    skipSemicolons,
    semiSep,
    bracedSemiSep,
    bracedSemiSep1,
    plainSemiSep1,
    delimited,
    withClassicIf,
  )
where

import Aihc.Parser.Internal.Testing (LexToken (..), LexTokenKind (..))
import Aihc.Parser.Syntax
  ( Extension (NondecreasingIndentation),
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
import Control.Monad (unless, when)
import Data.ByteString qualified as BS
import Data.Maybe (maybeToList)
import Data.Text (Text)
import FlatParse.Stateful qualified as FP
import GHC.Arr (Array, listArray, unsafeAt)

-- | The environment of the parser.
data Env = Env
  { envTokens :: !(Array Int LexToken),
    envCount :: !Int,
    envExtensions :: !ExtensionSet,
    -- | The layout contexts. The innermost context is first.
    envLayout :: ![LayoutCtx]
  }

-- | A layout context.
data LayoutCtx
  = -- | An implicit layout block. The fields are the indentation of the
    -- block, whether a line at the indentation starts with a virtual @;@,
    -- and the count of open classic @if@ expressions if @then@ and @else@
    -- at the indentation close the block.
    CtxImplicit !Int !Bool !(Maybe Int)
  | -- | Explicit braces, parentheses or brackets. The layout algorithm
    -- inserts no virtual token in this context.
    CtxOpaque

-- | The keyword that opens a block. It gives the layout rules of the block.
data BlockKind
  = -- | @do@, @mdo@ and @rec@.
    BlockOrdinary
  | -- | @do@ directly after @then@ or @else@.
    BlockThenElseDo
  | -- | @let@ and @where@.
    BlockStrict
  | -- | @of@ and @\\case@.
    BlockCaseAlts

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
  case FP.runParser parser env noGrant (BS.replicate count 0) of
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
          envExtensions = extensions,
          envLayout = []
        }

-- | The state when no token comes after a virtual @;@.
noGrant :: Int
noGrant = -1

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

-- | Run a parser and go back to the start position and state. A failure
-- goes through, as in megaparsec.
lookAhead :: P a -> P a
lookAhead p = do
  grant <- FP.get
  out <- FP.lookahead p
  FP.put grant
  pure out
{-# INLINE lookAhead #-}

guardP :: Bool -> P ()
guardP ok = unless ok failHere
{-# INLINE guardP #-}

-- | The next token if the parser can see it. See the section on layout.
visibleToken :: P (Maybe LexToken)
visibleToken = do
  i <- tokIndex
  env <- FP.ask
  if i < envCount env
    then do
      grant <- FP.get
      pure $
        if hiddenAt env grant i
          then Nothing
          else Just (tokenAt env i)
    else pure Nothing
{-# INLINE visibleToken #-}

-- | 'True' if the layout rule hides the token at the index. The second
-- argument is the state: the index of the token after a virtual @;@.
hiddenAt :: Env -> Int -> Int -> Bool
hiddenAt env grant i =
  case envLayout env of
    CtxImplicit indent semis depth : _ ->
      let tok = tokenAt env i
       in closedByToken indent depth tok || startsLayoutItem indent semis tok && i /= grant
    _ -> False
{-# INLINE hiddenAt #-}

-- | The kinds of the next two tokens, as two @anySingle@ calls of the
-- megaparsec parser see them in a lookahead. The megaparsec parser sees a
-- virtual @;@ or @}@ where the layout rule hides a token. This parser gives
-- 'TkSpecialSemicolon' for such a token.
--
-- If the next token is the visible end of the input, the first
-- @anySingle@ takes it and the second fails. A megaparsec lookahead that
-- fails after it consumed a token also consumes the token. Thus this parser
-- then fails after the token.
peekTwoTokenKinds :: P (LexTokenKind, LexTokenKind)
peekTwoTokenKinds = do
  i <- tokIndex
  env <- FP.ask
  grant <- FP.get
  let kindAt j
        | hiddenAt env grant j = TkSpecialSemicolon
        | otherwise = lexTokenKind (tokenAt env j)
  if
    | i + 1 < envCount env -> pure (kindAt i, kindAt (i + 1))
    | i < envCount env && not (hiddenAt env grant i) -> FP.err (FlatFailure (i + 1))
    | otherwise -> failHere

-- | The tokens from the next token to the end of the input, for a scan in
-- a lookahead. The flag is 'True' if the layout rule hides the token in the
-- current context. The megaparsec parser sees a virtual @;@ or @}@ before
-- such a token.
--
-- A megaparsec scan sees the virtual tokens only outside the brackets that
-- the scan opened, because the layout algorithm inserts no virtual token in
-- brackets. Thus a scan must use the flag only at its bracket depth zero.
scanTokens :: P [(LexTokenKind, Bool)]
scanTokens = do
  i <- tokIndex
  env <- FP.ask
  grant <- FP.get
  let go j
        | j >= envCount env = []
        | otherwise = (lexTokenKind (tokenAt env j), hiddenAt env grant j) : go (j + 1)
  pure (go i)

-- | 'True' if the layout algorithm closes the implicit context before the
-- token. The arguments are the fields of 'CtxImplicit'.
closedByToken :: Int -> Maybe Int -> LexToken -> Bool
closedByToken indent depth tok =
  case lexTokenKind tok of
    TkSpecialRParen -> True
    TkSpecialUnboxedRParen -> True
    TkSpecialRBracket -> True
    TkTHExpQuoteClose -> True
    TkTHTypedQuoteClose -> True
    TkSpecialRBrace -> True
    TkEOF -> True
    TkKeywordWhere -> col <= indent
    TkKeywordIn -> col <= indent
    TkKeywordThen -> thenElse
    TkKeywordElse -> thenElse
    _ -> lexTokenAtLineStart tok && col < indent
  where
    col = sourceSpanStartCol (lexTokenSpan tok)
    thenElse =
      col < indent || col == indent && depth == Just 0

-- | 'True' if the layout algorithm puts a virtual @;@ before the token.
-- Use it only for a token that does not close the context.
startsLayoutItem :: Int -> Bool -> LexToken -> Bool
startsLayoutItem indent semis tok =
  semis
    && lexTokenAtLineStart tok
    && sourceSpanStartCol (lexTokenSpan tok) == indent
{-# INLINE startsLayoutItem #-}

-- | The next token. Fail at the end of the input.
peekToken :: P LexToken
peekToken = visibleToken >>= maybe failHere pure
{-# INLINE peekToken #-}

-- | The kind of the next token, or 'Nothing' at the end of the input.
peekTokenKind :: P (Maybe LexTokenKind)
peekTokenKind = fmap lexTokenKind <$> visibleToken
{-# INLINE peekTokenKind #-}

-- | The kind of the token at an offset from the next token. This ignores
-- the layout rule. Use it only for a token in a context without layout.
peekRawTokenKindAt :: Int -> P (Maybe LexTokenKind)
peekRawTokenKindAt offset = do
  i <- tokIndex
  env <- FP.ask
  let j = i + offset
  pure $
    if j >= 0 && j < envCount env
      then Just (lexTokenKind (tokenAt env j))
      else Nothing

-- | The kind of the token before the next token.
prevTokenKind :: P (Maybe LexTokenKind)
prevTokenKind = peekRawTokenKindAt (-1)

nextTokenIs :: LexTokenKind -> P Bool
nextTokenIs expected = (== Just expected) <$> peekTokenKind
{-# INLINE nextTokenIs #-}

anySingle :: P LexToken
anySingle = tokenSatisfy Just
{-# INLINE anySingle #-}

-- | Take the next token if the function accepts it.
tokenSatisfy :: (LexToken -> Maybe a) -> P a
tokenSatisfy f = do
  mTok <- visibleToken
  case mTok >>= f of
    Just value -> value <$ FP.skip 1
    Nothing -> failHere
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

-------------------------------------------------------------------------------
-- Layout

-- | Take a @;@: a virtual @;@ of the layout algorithm or a @;@ token. Tell
-- if there was one.
layoutSemicolon :: P Bool
layoutSemicolon = do
  i <- tokIndex
  env <- FP.ask
  grant <- FP.get
  let virtualSemi =
        case envLayout env of
          CtxImplicit indent semis depth : _
            | i < envCount env,
              i /= grant ->
                let tok = tokenAt env i
                 in not (closedByToken indent depth tok) && startsLayoutItem indent semis tok
          _ -> False
  if virtualSemi
    then True <$ FP.put i
    else optionalTok TkSpecialSemicolon

-- | 'Aihc.Parser.Internal.Common.skipSemicolons'.
skipSemicolons :: P ()
skipSemicolons = do
  found <- layoutSemicolon
  when found skipSemicolons

-- | 'Aihc.Parser.Internal.Common.layoutSemiSep': items with semicolons
-- between them. An item can be empty.
semiSep :: P a -> P [a]
semiSep item = do
  first <- optional item
  go (maybeToList first)
  where
    go acc = do
      found <- layoutSemicolon
      if found
        then do
          next <- optional item
          go (maybe acc (: acc) next)
        else pure (reverse acc)

-- | 'Aihc.Parser.Internal.Common.bracedSemiSep' after a block keyword:
-- a block in explicit braces or an implicit layout block.
bracedSemiSep :: BlockKind -> P a -> P [a]
bracedSemiSep kind item = do
  i <- tokIndex
  env <- FP.ask
  guardP (i < envCount env)
  let tok = tokenAt env i
  case lexTokenKind tok of
    TkSpecialLBrace -> do
      -- The layout algorithm can put a virtual token before the brace.
      expectedTok TkSpecialLBrace
      FP.local (pushCtx CtxOpaque) (semiSep item <* expectedTok TkSpecialRBrace)
    tkKind
      | flushesPendingLayout tkKind -> pure []
    TkEOF -> case kind of
      BlockCaseAlts -> pure []
      _ -> failHere
    _ -> do
      nondecreasing <- isExtensionEnabled NondecreasingIndentation
      let col = sourceSpanStartCol (lexTokenSpan tok)
          parentIndent =
            case envLayout env of
              CtxImplicit indent _ _ : _ -> indent
              _ -> 0
          opensEmpty =
            case kind of
              BlockOrdinary | nondecreasing -> col < parentIndent
              BlockThenElseDo | nondecreasing -> col < parentIndent
              _ -> col <= parentIndent
          depth =
            case kind of
              BlockThenElseDo -> Just 0
              _ -> Nothing
      if opensEmpty
        then pure []
        else do
          -- The first token of the block has no virtual @;@ before it.
          FP.put i
          FP.local (pushCtx (CtxImplicit col True depth)) (semiSep item)

-- | 'Aihc.Parser.Internal.Common.bracedSemiSep1'.
bracedSemiSep1 :: BlockKind -> P a -> P [a]
bracedSemiSep1 kind item = do
  items <- bracedSemiSep kind item
  case items of
    [] -> failHere
    _ -> pure items

-- | 'Aihc.Parser.Internal.Common.plainSemiSep1': items with semicolons
-- between them, without a block.
plainSemiSep1 :: P a -> P [a]
plainSemiSep1 item = do
  items <- semiSep item
  guardP (not (null items))
  pure items

-- | Tokens before which a pending layout block is empty.
flushesPendingLayout :: LexTokenKind -> Bool
flushesPendingLayout kind =
  case kind of
    TkSpecialRParen -> True
    TkSpecialUnboxedRParen -> True
    TkSpecialRBracket -> True
    TkTHExpQuoteClose -> True
    TkTHTypedQuoteClose -> True
    TkSpecialRBrace -> True
    TkKeywordWhere -> True
    TkKeywordIn -> True
    TkKeywordThen -> True
    TkKeywordElse -> True
    _ -> False

pushCtx :: LayoutCtx -> Env -> Env
pushCtx ctx env = env {envLayout = ctx : envLayout env}

-- | Run a parser in parentheses or brackets, where the layout algorithm
-- inserts no virtual token. Call it after the opening token.
delimited :: P a -> P a
delimited = FP.local (pushCtx CtxOpaque)
{-# INLINE delimited #-}

-- | Run the part of a classic @if@ from the condition to the @else@ token.
-- In this part, @then@ and @else@ do not close a block that a @do@ after
-- @then@ or @else@ opened.
withClassicIf :: P a -> P a
withClassicIf = FP.local (\env -> env {envLayout = go (envLayout env)})
  where
    go contexts =
      case contexts of
        CtxImplicit indent semis (Just n) : rest -> CtxImplicit indent semis (Just (n + 1)) : rest
        ctx : rest -> ctx : go rest
        [] -> []
