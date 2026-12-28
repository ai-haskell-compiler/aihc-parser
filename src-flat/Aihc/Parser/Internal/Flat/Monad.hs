{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Parser.Internal.Flat.Monad
-- Description : The token primitives of the flat parser
--
-- The flat parser reads a token array. The position of the parser is a token
-- index. The environment holds the tokens, and the parser reads the token at
-- an index from the array. "Aihc.Parser.Internal.Flat.Parser" has the parser
-- type.
--
-- = Commitment
--
-- The grammar is a port of the megaparsec grammar, and the two parsers must
-- accept the same inputs. Thus this module gives the megaparsec rule for
-- alternatives:
--
-- * Each failure holds the index of the token where the failure occurred.
--
-- * @p '<|>' q@ runs @q@ only if @p@ failed at the token where it started,
--   that is, without consuming a token. A failure after a consumed token
--   goes through.
--
-- * @'try' p@ moves the index of a failure back to the start of @p@.
--
-- = Layout
--
-- The lexer gives the tokens without the virtual tokens of the layout
-- algorithm. The parser does the layout rule itself, with the same result
-- as "Aihc.Parser.Lex.Layout":
--
-- * The environment holds the stack of layout contexts. A block parser
--   pushes a context with 'P.local'. Thus the context ends when the block
--   parser returns.
--
-- * In an implicit layout context, the token primitives do not see a token
--   that comes after a virtual @;@ or @}@ of the layout algorithm. For the
--   parser, the input ends before such a token. Thus each parser stops where
--   the megaparsec parser finds a virtual token.
--
-- * A bracket does not stop the layout rule, as in GHC. The tokens in the
--   bracket must be to the right of the block around it. See 'CtxBracket'.
--   Only explicit braces stop the layout rule.
--
-- * A block parser ends when its items stop. This is the parse-error rule:
--   an implicit block ends at the first token that it cannot accept.
--
-- * 'layoutSemicolon' takes a virtual @;@. It writes the index of the token
--   after the @;@ to the state. Then the token primitives see the token.
--
-- = Errors
--
-- A failure is frequent and has no message. 'recoverItems' makes an error from
-- the failure of a top-level item and continues at the next item. The other
-- blocks have no recovery, because an outer parser can go back and accept the
-- tokens where an inner block failed.
--
-- = Pragmas
--
-- The lexer gives a pragma as a 'TkPragma' token. The layout algorithm of
-- the megaparsec parser processes a pragma token as an ordinary token, thus
-- it can put a virtual token before the pragma. Then the token stream sets
-- the pragma aside as a pending pragma. A pending pragma stays until the
-- parser takes a token that is not a virtual token or a @;@.
--
-- This parser keeps the pragma tokens in the array, and the layout rule
-- applies to them. The token primitives step over a pragma token that the
-- layout rule does not hide. The pending pragmas are the pragma tokens from
-- the next index that the parser can see ('pendingPragmas'). After a virtual
-- @;@ before a later token, the next index can stay before pragma tokens,
-- thus the state can be the index of a later token.
--
-- A @;@ token also keeps the pending pragmas. A CPP macro can make such a
-- @;@, as in @{-# INLINE f #-}; f = 1@. When the parser takes a @;@ token
-- after pending pragmas, the next index stays before the pragmas, and the
-- state holds the index after the @;@. Thus the tokens from the next index to
-- the index in the state are pending pragmas and @;@ tokens that the parser
-- took. The token primitives step over all of them. The token at the index in
-- the state gets no virtual @;@ if the state comes from a virtual @;@. After
-- a @;@ token, it can get one. See 'afterVirtualSemi' and 'afterSemiToken'.
-- The end of an implicit block after pending pragmas changes the state in the
-- same way as a @;@ token. See 'closeImplicitBlock'.
module Aihc.Parser.Internal.Flat.Monad
  ( P,
    Env (..),
    LayoutCtx (..),
    BlockKind (..),
    runP,
    ParseFailure,
    tokIndex,
    tokenAt,
    failHere,
    failExpecting,
    label,
    region,
    (<|>),
    (<||>),
    try,
    tryUnless,
    optional,
    many,
    some,
    lookAhead,
    guardP,
    peekToken,
    peekTokenOf,
    peekTokenKind,
    nextTokenIs,
    anySingle,
    takePeeked,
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
    pendingPragmas,
    takePragma,
    takePragmaWithSpan,
    takeTwoPragmas,
    withPragma,
    Scan (..),
    scanTokens,
    tokenAhead,
    tokenAheadWith,
    prevTokenKind,
    layoutSemicolon,
    skipSemicolons,
    semiSep,
    bracedSemiSep,
    bracedSemiSep1,
    plainSemiSep1,
    delimited,
    braced,
    withClassicIf,
    ifKeyword,
    askEnv,
    skipToIndex,
    moduleBlock,
    moduleBlockStart,
    recoverItems,
    recoverLeadingItems,
    multiWayIfBlock,
    peekRawTokenKind,
  )
where

import Aihc.Parser.Internal.Flat.Parser (Expected (..), label, lookAhead, region, try, tryUnless, (<|>), (<||>))
import Aihc.Parser.Internal.Flat.Parser qualified as P
import Aihc.Parser.Internal.Flat.Tokens (Token, Tokens, atLineStartAt, classCloser, classPragma, classThenElse, classWhereIn, emptySpanAfter, emptySpanBefore, kindAt, layoutClassAt, lexTokenKind, lexTokenSpan, spanAt, spanBetween, startColAt, textAt, tokenCount, tokenIndex)
import Aihc.Parser.Internal.Flat.Tokens qualified as Tokens
import Aihc.Parser.Internal.Testing (LexTokenKind (..))
import Aihc.Parser.Syntax
  ( Extension (NondecreasingIndentation),
    ExtensionSet,
    Pragma,
    SourceSpan,
    memberExtension,
  )
import Control.Monad (unless, when)
import Data.Bits (unsafeShiftR)
import Data.List qualified as List
import Data.Maybe (isJust, listToMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T

-- | The environment of the parser.
data Env = Env
  { envTokens :: !Tokens,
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
  | -- | Parentheses, brackets or a quote in an implicit layout block. The
    -- fields are the indentation of the block, and whether a line at the
    -- indentation starts with a virtual @;@.
    --
    -- A line in the bracket must be to the right of the indentation. The
    -- layout algorithm puts a virtual @}@ before a token to the left of it. No
    -- parser takes this @}@, thus the token stays hidden. Only an or-pattern
    -- and an @if@ expression can take the virtual @;@.
    CtxBracket !Int !Bool
  | -- | Explicit braces, or a bracket without an implicit layout block around
    -- it. The layout algorithm inserts no virtual token in this context.
    CtxOpaque

-- | The keyword that opens a block. It gives the layout rules of the block.
data BlockKind
  = -- | @do@, @mdo@ and @rec@.
    BlockOrdinary
  | -- | @do@ directly after @then@ or @else@.
    BlockThenElseDo
  | -- | @let@, @where@, and the declarations of a @[d| ... |]@ quote.
    BlockStrict
  | -- | @of@ and @\\case@.
    BlockCaseAlts

type P = P.Parser Env

-- | Run a parser over an array of tokens. The last token must be 'TkEOF'.
runP :: P a -> ExtensionSet -> Tokens -> Either ParseFailure a
runP parser extensions tokens =
  case P.runParser parser env noGrant of
    P.Parsed value -> Right value
    P.Failed i expected -> Left (unexpectedToken tokens i expected)
  where
    count = tokenCount tokens
    env =
      Env
        { envTokens = tokens,
          envCount = count,
          envExtensions = extensions,
          envLayout = []
        }

-- | An error in the input: the source span and the message.
type ParseFailure = (SourceSpan, Text)

-- | The error for a failure at the index. An index after the last token is
-- the end of the input. A pragma token before the token is not the cause of
-- the failure, thus this function steps over it.
unexpectedToken :: Tokens -> Int -> Expected -> ParseFailure
unexpectedToken toks failIndex expected
  | i >= eof = unexpectedEnd toks eof expected
  | otherwise =
      ( spanAt toks i,
        case kindAt toks i of
          TkError message -> message
          _ -> withExpected ("unexpected '" <> textAt toks i <> "'") expected
      )
  where
    eof = tokenCount toks - 1
    i = skipPragmaTokens toks failIndex

-- | The error for an item that ends too early, before the token at the index.
-- The span is that of the last token of the item.
unexpectedEnd :: Tokens -> Int -> Expected -> ParseFailure
unexpectedEnd toks i expected =
  (spanAt toks (max 0 (i - 1)), withExpected "unexpected end of input" expected)

-- | Add the expected syntax and the contexts to a message. The innermost
-- context is first. If the alternatives of the parser were in different
-- contexts, the message has only the outer contexts that are the same.
withExpected :: Text -> Expected -> Text
withExpected message expected =
  T.intercalate "\n" $
    [message]
      <> ["expecting " <> alternatives names | not (null names)]
      <> ["context: " <> context | context <- reverse (sharedPrefix (map fst found))]
  where
    -- The contexts of a name, the outermost context first.
    found = go [] expected
    names = List.nub (map snd found)
    go contexts e =
      case e of
        ExpectedUnknown -> []
        Expected name -> [(reverse contexts, name)]
        ExpectedEither e1 e2 -> go contexts e1 <> go contexts e2
        ExpectedIn context e1 -> go (context : contexts) e1
    sharedPrefix lists =
      case lists of
        [] -> []
        first : rest -> foldl (\xs ys -> map fst (takeWhile (uncurry (==)) (zip xs ys))) first rest
    alternatives xs =
      case reverse xs of
        [x, y] -> y <> " or " <> x
        x : rest@(_ : _) -> T.intercalate ", " (reverse rest) <> ", or " <> x
        _ -> T.concat xs

-- | The first index from the given index that has no pragma token.
skipPragmaTokens :: Tokens -> Int -> Int
skipPragmaTokens toks i
  | i < tokenCount toks && layoutClassAt toks i == classPragma = skipPragmaTokens toks (i + 1)
  | otherwise = i

-- | The state when no token comes after a virtual @;@.
noGrant :: Int
noGrant = -1

-- | The state after the parser took the virtual @;@ before the token at the
-- index. This is an odd number.
--
-- The layout rule looks at each line one time. Thus the token now gets no
-- virtual @;@, and no virtual @}@ for a token to the left of a block. The
-- state is also correct for other tokens that the layout rule passed or does
-- not look at, such as the first token of a block. See 'skipLayoutRule'.
afterVirtualSemi :: Int -> Int
afterVirtualSemi i = 2 * i + 1
{-# INLINE afterVirtualSemi #-}

-- | The state after the parser took a @;@ token or the virtual @}@ of a block
-- after pending pragmas. The argument is the index of the token after it. This
-- is an even number.
afterSemiToken :: Int -> Int
afterSemiToken i = 2 * i
{-# INLINE afterSemiToken #-}

-- | The index in the state.
grantIndex :: Int -> Int
grantIndex grant = grant `unsafeShiftR` 1
{-# INLINE grantIndex #-}

-- | The index of the next token.
tokIndex :: P Int
tokIndex = P.getIndex
{-# INLINE tokIndex #-}

-- | The token at an index. The index must be less than the token count.
tokenAt :: Env -> Int -> Token
tokenAt env = Tokens.tokenAt (envTokens env)
{-# INLINE tokenAt #-}

-- | The kind of the token at an index.
kindAtIndex :: Env -> Int -> LexTokenKind
kindAtIndex env = kindAt (envTokens env)
{-# INLINE kindAtIndex #-}

-- | The span of the token at an index.
spanAtIndex :: Env -> Int -> SourceSpan
spanAtIndex env = spanAt (envTokens env)
{-# INLINE spanAtIndex #-}

-- | The start column of the token at an index.
colAtIndex :: Env -> Int -> Int
colAtIndex env = startColAt (envTokens env)
{-# INLINE colAtIndex #-}

-- | 'True' if the token at the index is a pragma.
isPragmaAt :: Env -> Int -> Bool
isPragmaAt env j = layoutClassAt (envTokens env) j == classPragma
{-# INLINE isPragmaAt #-}

-- | Fail at the next token.
failHere :: P a
failHere = tokIndex >>= \i -> P.failAt i ExpectedUnknown
{-# INLINE failHere #-}

-- | Fail at the next token. The argument is the name of the expected syntax.
--
-- In a parser that runs frequently, use this at the place of the failure and
-- not 'label' around the parser. A 'label' around a parser has a cost in
-- correct input, because the call of the parser is then not a tail call.
failExpecting :: Text -> P a
failExpecting name = tokIndex >>= \i -> P.failAt i (Expected name)
{-# INLINE failExpecting #-}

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

guardP :: Bool -> P ()
guardP ok = unless ok failHere
{-# INLINE guardP #-}

-- | Run the first function on the next token that the parser can see, or
-- the second parser if the parser cannot see a token. The arguments of the
-- function are the environment, the count of tokens to skip to take the
-- token, and the index of the token. The count includes the pragma tokens
-- before the token. See the section on layout.
withVisibleToken :: (Env -> Int -> Int -> P a) -> P a -> P a
withVisibleToken found missing = do
  i <- tokIndex
  env <- P.ask
  grant <- P.get
  case visibleIndexFrom env grant i of
    Just j -> found env (j - i + 1) j
    Nothing -> missing
{-# INLINE withVisibleToken #-}

-- | The index of the next token that the parser can see, from index @i@.
-- The search steps over the pragma tokens that the layout rule does not
-- hide. 'Nothing' if the layout rule hides a token first.
visibleIndexFrom :: Env -> Int -> Int -> Maybe Int
visibleIndexFrom env grant i = go (max i (grantIndex grant))
  where
    go j
      | j >= envCount env = Nothing
      | hiddenFromGrant env grant j = Nothing
      | isPragmaAt env j = go (j + 1)
      | otherwise = Just j
{-# INLINE visibleIndexFrom #-}

-- | The pending pragmas: the pragma tokens from the next index, up to a
-- token that is not a pragma or that the layout rule hides. The list steps
-- over a @;@ token that the parser took after a pending pragma.
pendingPragmas :: P [Pragma]
pendingPragmas = do
  i <- tokIndex
  env <- P.ask
  grant <- P.get
  let go j
        | j >= envCount env = []
        | j < grantIndex grant && not (isPragmaAt env j) = go (j + 1)
        | hiddenAt env grant j = []
        | otherwise =
            case kindAtIndex env j of
              TkPragma pragma -> pragma : go (j + 1)
              _ -> []
  pure (go i)

-- | 'pendingPragmas' with the index of each pragma token.
pendingPragmaIndices :: P [(Int, Pragma)]
pendingPragmaIndices = do
  i <- tokIndex
  env <- P.ask
  grant <- P.get
  let go j
        | j >= envCount env = []
        | j < grantIndex grant && not (isPragmaAt env j) = go (j + 1)
        | hiddenAt env grant j = []
        | otherwise =
            case kindAtIndex env j of
              TkPragma pragma -> (j, pragma) : go (j + 1)
              _ -> []
  pure (go i)

-- | 'Aihc.Parser.Internal.Common.optionalHiddenPragma': take the first
-- pending pragma that the function accepts.
--
-- The megaparsec parser keeps the pending pragmas before the pragma that it
-- takes. This parser drops them. The result is the same: no parser looks for
-- such a pragma before the next token, and that token drops them in the
-- megaparsec parser too. A parser that needs two pragmas before the next
-- token must use 'takeTwoPragmas'.
takePragma :: (Pragma -> Maybe a) -> P (Maybe a)
takePragma f = fmap snd <$> takePragmaWithSpan f

-- | 'takePragma', and the span of the pragma token.
takePragmaWithSpan :: (Pragma -> Maybe a) -> P (Maybe (SourceSpan, a))
takePragmaWithSpan f = do
  i0 <- tokIndex
  env0 <- P.ask
  grant0 <- P.get
  -- Most calls find no pending pragma. Look at the first token before the
  -- parser makes the list of the pending pragmas.
  let first j
        | j < envCount env0 && j < grantIndex grant0 && not (isPragmaAt env0 j) = first (j + 1)
        | otherwise = j
      j0 = first i0
  if j0 >= envCount env0 || not (isPragmaAt env0 j0) || hiddenAt env0 grant0 j0
    then pure Nothing
    else takePendingPragma f

-- | Take a pragma, and run the parser that the function gives. If this
-- parser fails at its first token, the failure is at the pragma: in the
-- megaparsec parser, a pragma that a parser takes is not a consumed token.
-- Thus '<|>' runs the next alternative.
withPragma :: (Pragma -> Maybe a) -> (Maybe a -> P b) -> P b
withPragma f parser = do
  start <- tokIndex
  found <- takePragma f
  case found of
    Nothing -> parser Nothing
    _ -> P.failFrom start (parser found)
{-# INLINE withPragma #-}

-- | The slow path of 'takePragmaWithSpan': a pragma token is pending.
takePendingPragma :: (Pragma -> Maybe a) -> P (Maybe (SourceSpan, a))
takePendingPragma f = do
  pragmas <- pendingPragmaIndices
  case firstPragma f pragmas of
    Nothing -> pure Nothing
    Just (j, result) -> do
      env <- P.ask
      skipPendingPragma j
      pure (Just (spanAtIndex env j, result))

-- | Take the first pending pragma that the first function accepts, and the
-- first pending pragma that the second function accepts. The two pragmas can
-- come in any order. The functions must not accept the same pragma.
takeTwoPragmas :: (Pragma -> Maybe a) -> (Pragma -> Maybe b) -> P (Maybe a, Maybe b)
takeTwoPragmas f g = do
  pragmas <- pendingPragmaIndices
  let first = firstPragma f pragmas
      second = firstPragma g pragmas
  mapM_ skipPendingPragma (max (fst <$> first) (fst <$> second))
  pure (snd <$> first, snd <$> second)

firstPragma :: (Pragma -> Maybe a) -> [(Int, Pragma)] -> Maybe (Int, a)
firstPragma f pragmas = listToMaybe [(j, result) | (j, pragma) <- pragmas, Just result <- [f pragma]]

-- | Move the next index after the pending pragma at the index. Also step
-- over the @;@ tokens after the pragma that the parser took.
skipPendingPragma :: Int -> P ()
skipPendingPragma j = do
  i <- tokIndex
  env <- P.ask
  grant <- P.get
  let next k
        | k < grantIndex grant && not (isPragmaAt env k) = next (k + 1)
        | otherwise = k
  P.advance (next (j + 1) - i)

-- | 'True' if the layout rule hides the token at the index. The second
-- argument is the state.
--
-- A token before the index in the state is a pragma that comes before a virtual @;@.
-- The layout rule passed it already, thus it is not hidden.
hiddenAt :: Env -> Int -> Int -> Bool
hiddenAt env grant i = i >= grantIndex grant && hiddenFromGrant env grant i
{-# INLINE hiddenAt #-}

-- | 'hiddenAt' for a token that is not before the index in the state.
hiddenFromGrant :: Env -> Int -> Int -> Bool
hiddenFromGrant env grant i =
  case envLayout env of
    CtxImplicit indent semis depth : _ ->
      closedByToken env indent depth passed i || startsLayoutItem env indent semis i && not passed
    CtxBracket indent semis : _ ->
      atLineStartAt (envTokens env) i
        && not passed
        && ( let col = colAtIndex env i
              in col < indent || semis && col == indent
           )
    _ -> False
  where
    passed = afterVirtualSemi i == grant
{-# INLINE hiddenFromGrant #-}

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
  env <- P.ask
  grant <- P.get
  let first = streamIndexFrom env grant (max i (grantIndex grant))
      kindOf j
        | hiddenAt env grant j = TkSpecialSemicolon
        | otherwise = kindAtIndex env j
  if first < 0
    then failHere
    else
      let second = streamIndexFrom env grant (first + 1)
       in if second >= 0
            then
              let !firstKind = kindOf first
                  !secondKind = kindOf second
               in pure (firstKind, secondKind)
            else
              if hiddenAt env grant first
                then failHere
                else P.failAt (first + 1) ExpectedUnknown

-- | The index of the next token from index @i@ as the megaparsec parser
-- sees it, or -1 at the end of the input. The search steps over the pragma
-- tokens that the layout rule does not hide. The index must not be less
-- than the state.
streamIndexFrom :: Env -> Int -> Int -> Int
streamIndexFrom env grant = go
  where
    go !j
      | j >= envCount env = -1
      | isPragmaAt env j && not (hiddenFromGrant env grant j) = go (j + 1)
      | otherwise = j
{-# INLINE streamIndexFrom #-}

-- | The result of one step of a 'scanTokens' scan.
data Scan s
  = -- | Stop the scan with this result.
    ScanDone !Bool
  | -- | Go to the next token with this scan state.
    ScanNext !s

-- | A scan in a lookahead over the tokens from the next token to the end of
-- the input. The step function gets the scan state, the token kind, and
-- 'True' if the layout rule hides the token in the current context. The
-- megaparsec parser sees a virtual @;@ or @}@ before such a token. The scan
-- gives 'False' at the end of the input.
--
-- The flag is correct only outside the brackets that the scan opened: the
-- scan does not know the blocks in these brackets. Thus a scan must use the
-- flag only at its bracket depth zero.
--
-- The scan steps over a pragma token if the layout rule does not hide it.
--
-- The scan reads the token arrays directly and makes no list.
scanTokens :: (s -> LexTokenKind -> Bool -> Scan s) -> s -> P Bool
scanTokens step s0 = do
  i <- tokIndex
  env <- P.ask
  grant <- P.get
  let go !j s
        | j >= envCount env = False
        | otherwise =
            -- The check is cheap. A lazy value costs more.
            let !hidden = hiddenFromGrant env grant j
             in if isPragmaAt env j && not hidden
                  then go (j + 1) s
                  else case kindAtIndex env j of
                    !kind -> case step s kind hidden of
                      ScanDone result -> result
                      ScanNext s' -> go (j + 1) s'
  pure $! go (max i (grantIndex grant)) s0
{-# INLINE scanTokens #-}

-- | Find a token outside brackets. The function gets the kind of each token
-- that is outside the brackets that the scan opened. It gives 'Just' to
-- stop the scan with a result. The scan gives 'False' at a token that the
-- layout rule hides, and at a bracket that closes an outer bracket.
--
-- Use this scan before a parser for a rare form that has a mandatory token.
-- The scan makes no syntax tree. It can give 'True' for a different form,
-- thus the caller must be able to go back. It must not give 'False' for the
-- rare form.
tokenAhead :: (LexTokenKind -> Maybe Bool) -> P Bool
tokenAhead test = tokenAheadWith (\() -> maybe (Right ()) Left . test) ()
{-# INLINE tokenAhead #-}

-- | 'tokenAhead' with a state. The function gives 'Left' to stop the scan with
-- a result, or 'Right' to continue with a new state.
tokenAheadWith :: (s -> LexTokenKind -> Either Bool s) -> s -> P Bool
tokenAheadWith step s0 = scanTokens go (0 :: Int, s0)
  where
    {-# INLINE go #-}
    go (!depth, s) kind hidden
      | depth == 0 && hidden = ScanDone False
      | depth == 0 = either ScanDone (next kind depth) (step s kind)
      | otherwise = next kind depth s
    {-# INLINE next #-}
    next kind depth s =
      case bracketChange kind of
        0
          | TkEOF <- kind -> ScanDone False
          | otherwise -> ScanNext (depth, s)
        change
          | depth + change < 0 -> ScanDone False
          | otherwise -> ScanNext (depth + change, s)
{-# INLINE tokenAheadWith #-}

-- | 1 for an opening bracket, -1 for a closing bracket, and 0 for each
-- other token.
bracketChange :: LexTokenKind -> Int
bracketChange kind =
  case kind of
    TkSpecialLParen -> 1
    TkSpecialUnboxedLParen -> 1
    TkSpecialLBracket -> 1
    TkSpecialLBrace -> 1
    TkBananaOpen -> 1
    TkTHExpQuoteOpen -> 1
    TkTHTypedQuoteOpen -> 1
    TkTHDeclQuoteOpen -> 1
    TkTHTypeQuoteOpen -> 1
    TkTHPatQuoteOpen -> 1
    TkSpecialRParen -> -1
    TkSpecialUnboxedRParen -> -1
    TkSpecialRBracket -> -1
    TkSpecialRBrace -> -1
    TkBananaClose -> -1
    TkTHExpQuoteClose -> -1
    TkTHTypedQuoteClose -> -1
    _ -> 0

-- | 'True' if the layout algorithm closes the implicit context before the
-- token at the index. The arguments are the fields of 'CtxImplicit', and
-- whether the token passed the layout rule for a new line.
closedByToken :: Env -> Int -> Maybe Int -> Bool -> Int -> Bool
closedByToken env indent depth passed i
  | cls == classCloser = True
  | not (atLineStartAt (envTokens env) i) = False
  | cls == classWhereIn = col <= indent
  | cls == classThenElse = col < indent || col == indent && depth == Just 0
  | otherwise = col < indent && not passed
  where
    cls = layoutClassAt (envTokens env) i
    col = colAtIndex env i
{-# INLINE closedByToken #-}

-- | 'True' if the layout algorithm puts a virtual @;@ before the token at
-- the index. Use it only for a token that does not close the context.
startsLayoutItem :: Env -> Int -> Bool -> Int -> Bool
startsLayoutItem env indent semis i =
  semis
    && atLineStartAt (envTokens env) i
    && colAtIndex env i == indent
{-# INLINE startsLayoutItem #-}

-- | The next token. Fail at the end of the input.
peekToken :: P Token
peekToken = withVisibleToken (\env _ j -> pure (tokenAt env j)) failHere
{-# INLINE peekToken #-}

-- | 'peekToken' at the start of the given syntax. See 'failExpecting'.
peekTokenOf :: Text -> P Token
peekTokenOf name = withVisibleToken (\env _ j -> pure (tokenAt env j)) (failExpecting name)
{-# INLINE peekTokenOf #-}

-- | The kind of the next token, or 'Nothing' at the end of the input.
peekTokenKind :: P (Maybe LexTokenKind)
peekTokenKind = withVisibleToken (\env _ j -> pure (Just $! kindAtIndex env j)) (pure Nothing)
{-# INLINE peekTokenKind #-}

-- | The kind of the token at an offset from the next token. This ignores
-- the layout rule. Use it only for a token in a context without layout.
-- The offset does not count pragma tokens. It must not be negative.
peekRawTokenKindAt :: Int -> P (Maybe LexTokenKind)
peekRawTokenKindAt offset = do
  i <- tokIndex
  env <- P.ask
  grant <- P.get
  let forward j n
        | j >= envCount env = Nothing
        | isPragmaAt env j = forward (j + 1) n
        | n == 0 = Just $! kindAtIndex env j
        | otherwise = forward (j + 1) (n - 1)
  pure $! forward (max i (grantIndex grant)) offset

-- | The kind of the token directly before the next token. This can be a
-- pragma token: the layout algorithm also looks at pragma tokens.
prevTokenKind :: P (Maybe LexTokenKind)
prevTokenKind =
  withVisibleToken
    (\env _ j -> pure $! if j > 0 then Just $! kindAtIndex env (j - 1) else Nothing)
    (pure Nothing)

nextTokenIs :: LexTokenKind -> P Bool
nextTokenIs expected = (== Just expected) <$> peekTokenKind
{-# INLINE nextTokenIs #-}

anySingle :: P Token
anySingle = tokenSatisfy Just
{-# INLINE anySingle #-}

-- | Take a token that 'peekToken' gave at the current position. Use it
-- only when the parser did not move after the 'peekToken'. This is the
-- same as 'anySingle', without a second search for the token.
takePeeked :: Token -> P ()
takePeeked tok = do
  i <- tokIndex
  let j = tokenIndex tok
  skipTo (j - i + 1) j (lexTokenKind tok)
{-# INLINE takePeeked #-}

-- | Take the next token if the function accepts it.
tokenSatisfy :: (Token -> Maybe a) -> P a
tokenSatisfy f =
  withVisibleToken
    ( \env n j ->
        case f (tokenAt env j) of
          Just value -> value <$ skipTo n j (kindAtIndex env j)
          Nothing -> failHere
    )
    failHere
{-# INLINE tokenSatisfy #-}

-- | Take the token at index @j@, after @n - 1@ pragma tokens. A @;@ token
-- keeps the pending pragmas: the next index stays before the pragmas, and
-- the state is the index after the @;@. See the section on pragmas.
skipTo :: Int -> Int -> LexTokenKind -> P ()
skipTo n j kind
  | n > 1, TkSpecialSemicolon <- kind = P.put (afterSemiToken (j + 1))
  | otherwise = P.advance n
{-# INLINE skipTo #-}

expectedTok :: LexTokenKind -> P ()
expectedTok expected =
  withVisibleToken
    ( \env n j ->
        let kind = kindAtIndex env j
         in if kind == expected then skipTo n j kind else missing
    )
    missing
  where
    -- If the kind is a constant, GHC makes a constant of this value.
    missing = tokIndex >>= \i -> P.failAt i (Expected (tokenKindName expected))
{-# INLINE expectedTok #-}

-- | The name of a token kind in an error message.
tokenKindName :: LexTokenKind -> Text
tokenKindName kind =
  case kind of
    TkEOF -> "end of input"
    TkVarId name -> quoted name
    TkVarSym op -> quoted op
    TkConSym op -> quoted op
    TkReservedDotDot -> quoted ".."
    TkReservedColon -> quoted ":"
    TkReservedDoubleColon -> quoted "::"
    TkReservedEquals -> quoted "="
    TkReservedBackslash -> quoted "\\"
    TkReservedPipe -> quoted "|"
    TkReservedLeftArrow -> quoted "<-"
    TkReservedRightArrow -> quoted "->"
    TkReservedAt -> quoted "@"
    TkReservedDoubleArrow -> quoted "=>"
    TkPrefixPercent -> quoted "%"
    TkLinearArrow -> quoted "%1 ->"
    TkArrowTail -> quoted "-<"
    TkArrowTailReverse -> quoted ">-"
    TkDoubleArrowTail -> quoted "-<<"
    TkDoubleArrowTailReverse -> quoted ">>-"
    TkBananaOpen -> quoted "(|"
    TkBananaClose -> quoted "|)"
    TkSpecialLParen -> quoted "("
    TkSpecialRParen -> quoted ")"
    TkSpecialUnboxedLParen -> quoted "(#"
    TkSpecialUnboxedRParen -> quoted "#)"
    TkSpecialComma -> quoted ","
    TkSpecialSemicolon -> quoted ";"
    TkSpecialLBracket -> quoted "["
    TkSpecialRBracket -> quoted "]"
    TkSpecialBacktick -> quoted "`"
    TkSpecialLBrace -> quoted "{"
    TkSpecialRBrace -> quoted "}"
    TkMinusOperator -> quoted "-"
    TkPrefixMinus -> quoted "-"
    TkPrefixBang -> quoted "!"
    TkPrefixTilde -> quoted "~"
    TkRecordDot -> quoted "."
    TkTypeApp -> quoted "@"
    TkPragmaClose -> quoted "#-}"
    TkTHExpQuoteOpen -> quoted "[|"
    TkTHExpQuoteClose -> quoted "|]"
    TkTHTypedQuoteOpen -> quoted "[||"
    TkTHTypedQuoteClose -> quoted "||]"
    TkTHDeclQuoteOpen -> quoted "[d|"
    TkTHTypeQuoteOpen -> quoted "[t|"
    TkTHPatQuoteOpen -> quoted "[p|"
    TkTHQuoteTick -> quoted "'"
    TkTHTypeQuoteTick -> quoted "''"
    TkTHSplice -> quoted "$"
    TkTHTypedSplice -> quoted "$$"
    TkKeywordUnderscore -> quoted "_"
    _
      -- The name of a keyword is in the name of its constructor.
      | Just keyword <- T.stripPrefix "TkKeyword" shown -> quoted (T.toLower keyword)
      | otherwise -> shown
  where
    quoted name = "'" <> name <> "'"
    shown = T.pack (show kind)
{-# NOINLINE tokenKindName #-}

-- | Take the next token if it has the given kind, and tell if it did.
optionalTok :: LexTokenKind -> P Bool
optionalTok expected =
  withVisibleToken
    ( \env n j ->
        let kind = kindAtIndex env j
         in if kind == expected then True <$ skipTo n j kind else pure False
    )
    (pure False)
{-# INLINE optionalTok #-}

optionalTokThen :: LexTokenKind -> P a -> P (Maybe a)
optionalTokThen expected parser = do
  found <- optionalTok expected
  if found then Just <$> parser else pure Nothing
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
  end <- spanEnd
  env <- P.ask
  pure (f (consumedSpan env start end) out)
{-# INLINE withSpanAnn #-}

withSpan :: P (SourceSpan -> a) -> P a
withSpan = withSpanAnn (\parserSpan out -> out parserSpan)
{-# INLINE withSpan #-}

-- | The span of the tokens from the token index @start@ to the current
-- index.
spanFrom :: Int -> P SourceSpan
spanFrom start = do
  end <- spanEnd
  env <- P.ask
  pure (consumedSpan env start end)
{-# INLINE spanFrom #-}

-- | The index after the last token that the parser took. If the parser took
-- a @;@ after pending pragmas, the state holds this index.
spanEnd :: P Int
spanEnd = do
  i <- tokIndex
  grant <- P.get
  pure $! max i (grantIndex grant)
{-# INLINE spanEnd #-}

-- | The span of the tokens from index @start0@ to index @end0@.
--
-- A span does not start at a pragma token: the megaparsec parser does not
-- take pragmas as tokens. A span can end at a pragma that a parser took. The
-- megaparsec parser then takes a virtual token after the pragma, and the
-- span of a virtual token is that of the source token before it.
--
-- A span also does not start at a @;@ token after a pragma token. When the
-- parser takes such a @;@ token, the next index stays before the pragma (see
-- the section on pragmas).
consumedSpan :: Env -> Int -> Int -> SourceSpan
consumedSpan env start0 end0
  | start < envCount env =
      if end > start
        then spanBetween (envTokens env) start (end - 1)
        else emptySpanBefore (envTokens env) start
  | otherwise = emptySpanAfter (envTokens env) (envCount env - 1)
  where
    start
      | start0 < envCount env && isPragmaAt env start0 = skipAfterPragma env (start0 + 1)
      | otherwise = start0
    end = max start end0

-- | The first index from @j@ that is not a pragma token or a @;@ token. A
-- span that starts at a pragma starts there.
skipAfterPragma :: Env -> Int -> Int
skipAfterPragma env j
  | j < envCount env,
    isPragmaAt env j || kindAtIndex env j == TkSpecialSemicolon =
      skipAfterPragma env (j + 1)
  | otherwise = j
{-# NOINLINE skipAfterPragma #-}

isExtensionEnabled :: Extension -> P Bool
isExtensionEnabled ext = memberExtension ext . envExtensions <$> P.ask
{-# INLINE isExtensionEnabled #-}

-------------------------------------------------------------------------------
-- Layout

-- | Take a @;@: a virtual @;@ of the layout algorithm or a @;@ token. Tell
-- if there was one.
--
-- The virtual @;@ can come after pending pragmas. Then the next index
-- stays before the pragmas, and the state is the index after the @;@.
layoutSemicolon :: P Bool
layoutSemicolon = do
  i <- tokIndex
  env <- P.ask
  grant <- P.get
  let firstNonVisiblePragma j
        | j < envCount env,
          isPragmaAt env j,
          not (hiddenFromGrant env grant j) =
            firstNonVisiblePragma (j + 1)
        | otherwise = j
      k = firstNonVisiblePragma (max i (grantIndex grant))
      virtualSemi =
        case envLayout env of
          CtxImplicit indent semis depth : _
            | k < envCount env,
              afterVirtualSemi k /= grant ->
                not (closedByToken env indent depth False k) && startsLayoutItem env indent semis k
          CtxBracket indent semis : _
            | k < envCount env,
              afterVirtualSemi k /= grant ->
                startsLayoutItem env indent semis k
          _ -> False
  if virtualSemi
    then True <$ P.put (afterVirtualSemi k)
    else optionalTok TkSpecialSemicolon

-- | 'Aihc.Parser.Internal.Common.skipSemicolons'.
skipSemicolons :: P ()
skipSemicolons = do
  found <- layoutSemicolon
  when found skipSemicolons

-- | 'Aihc.Parser.Internal.Common.layoutSemiSep': items with semicolons
-- between them. An item can be empty.
--
-- The combinators that take an item parser are INLINE, thus the call of
-- the item parser is a known call. An unknown call of a parser goes
-- through the generic apply code of the runtime, and this code makes
-- partial applications for the arguments of the parser.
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
{-# INLINE semiSep #-}

-- | How a block starts: see 'openBlock'.
data BlockStart
  = -- | The parser took a @{@.
    BlockBraces
  | -- | The block is empty.
    BlockEmpty
  | -- | An implicit layout block: the indentation, and the count of open
    -- classic @if@ expressions.
    BlockImplicit !Int !(Maybe Int)

-- | 'Aihc.Parser.Internal.Common.bracedSemiSep' after a block keyword:
-- a block in explicit braces or an implicit layout block.
bracedSemiSep :: BlockKind -> P a -> P [a]
bracedSemiSep kind item = do
  start <- openBlock kind
  case start of
    BlockBraces -> braced (semiSep item <* label "';' or '}'" (expectedTok TkSpecialRBrace))
    BlockEmpty -> pure []
    BlockImplicit col depth ->
      P.local (pushCtx (CtxImplicit col True depth)) (semiSep item <* closeImplicitBlock)
{-# INLINE bracedSemiSep #-}

-- | The end of an implicit block.
--
-- If the layout rule closes the block after pending pragmas, the virtual @}@
-- comes after the pragmas. The pragmas stay pending, but the span of the
-- block ends at the last of them.
--
-- If the layout rule does not close the block, the parse-error rule must
-- close it. The megaparsec parser cannot do this before an opening bracket:
-- the layout algorithm already has the context of the bracket on its stack.
-- GHC also gives an error for such input, as in @x = a where [| i |]@.
--
-- A closing bracket can be at the indentation of the block. The layout rule
-- then gives a virtual @;@ in this block, and the parse-error rule closes the
-- block. The layout rule applies one time to each line. Thus the state shows
-- that the bracket passed the rule, and an outer block with the same
-- indentation gives no virtual @;@.
closeImplicitBlock :: P ()
closeImplicitBlock = do
  i <- tokIndex
  env <- P.ask
  grant <- P.get
  let first = max i (grantIndex grant)
      close j
        | j >= envCount env = pure ()
        | hiddenFromGrant env grant j =
            if startsItemHere env j
              then P.put (afterVirtualSemi j)
              else when (j > first) (P.put (afterSemiToken j))
        | isPragmaAt env j = close (j + 1)
        | otherwise = guardP (bracketChange (kindAtIndex env j) /= 1)
  close first
  where
    startsItemHere env j =
      layoutClassAt (envTokens env) j == classCloser
        && case envLayout env of
          CtxImplicit indent _ _ : _ -> startsLayoutItem env indent True j
          _ -> False

-- | The start of a block for 'bracedSemiSep'. This part does not use the
-- item parser, thus it is not INLINE.
openBlock :: BlockKind -> P BlockStart
openBlock kind = do
  i <- tokIndex
  env <- P.ask
  guardP (i < envCount env)
  case kindAtIndex env i of
    TkSpecialLBrace -> do
      when (colAtIndex env i >= enclosingIndent (envLayout env)) skipLayoutRule
      expectedTok TkSpecialLBrace
      pure BlockBraces
    tkKind
      | flushesPendingLayout tkKind -> pure BlockEmpty
    TkEOF -> case kind of
      BlockCaseAlts -> pure BlockEmpty
      _ -> label (blockItemName kind) failHere
    _ -> do
      nondecreasing <- isExtensionEnabled NondecreasingIndentation
      let col = colAtIndex env i
          parentIndent = enclosingIndent (envLayout env)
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
        then pure BlockEmpty
        else do
          -- The first token of the block has no virtual @;@ before it.
          P.put (afterVirtualSemi i)
          pure (BlockImplicit col depth)

-- | Do not apply the layout rule to the next token, also if it is at the start
-- of a line. In GHC, this is the rule for the token directly after a layout
-- keyword or after @if@. If the token is a @{@, use this function only if the
-- brace is not to the left of the enclosing block.
skipLayoutRule :: P ()
skipLayoutRule = do
  i <- tokIndex
  P.put (afterVirtualSemi i)
{-# INLINE skipLayoutRule #-}

-- | Take the @if@ keyword. The layout rule does not look at the next token:
-- see 'skipLayoutRule'.
ifKeyword :: P ()
ifKeyword = do
  expectedTok TkKeywordIf
  i <- tokIndex
  env <- P.ask
  let skips = case kindAtIndex env i of
        TkSpecialLBrace -> colAtIndex env i >= enclosingIndent (envLayout env)
        _ -> True
  when (i < envCount env && skips) skipLayoutRule

-- | The indentation that a new block must be to the right of.
enclosingIndent :: [LayoutCtx] -> Int
enclosingIndent contexts =
  case contexts of
    CtxImplicit indent _ _ : _ -> indent
    CtxBracket indent _ : _ -> indent
    _ -> 0

-- | The name of an item of the block in an error message.
blockItemName :: BlockKind -> Text
blockItemName kind =
  case kind of
    BlockOrdinary -> "statement"
    BlockThenElseDo -> "statement"
    BlockStrict -> "declaration"
    BlockCaseAlts -> "case alternative"

-- | 'Aihc.Parser.Internal.Common.bracedSemiSep1'.
bracedSemiSep1 :: BlockKind -> P a -> P [a]
bracedSemiSep1 kind item = do
  items <- bracedSemiSep kind item
  case items of
    [] -> label (blockItemName kind) failHere
    _ -> pure items
{-# INLINE bracedSemiSep1 #-}

-- | 'Aihc.Parser.Internal.Common.plainSemiSep1': items with semicolons
-- between them, without a block.
plainSemiSep1 :: P a -> P [a]
plainSemiSep1 item = do
  items <- semiSep item
  guardP (not (null items))
  pure items
{-# INLINE plainSemiSep1 #-}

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

-- | Run a parser in parentheses, brackets or a quote. Call it after the
-- opening token. For explicit braces, use 'braced'.
--
-- A bracket does not stop the layout rule. See 'CtxBracket'.
delimited :: P a -> P a
delimited = P.local (\env -> pushCtx (bracketCtx (envLayout env)) env)
{-# INLINE delimited #-}

-- | The context of a bracket in the given contexts.
bracketCtx :: [LayoutCtx] -> LayoutCtx
bracketCtx contexts =
  case contexts of
    CtxImplicit indent semis _ : _ -> CtxBracket indent semis
    ctx@(CtxBracket _ _) : _ -> ctx
    _ -> CtxOpaque

-- | Run a parser in explicit braces, where the layout algorithm inserts no
-- virtual token. Call it after the @{@.
braced :: P a -> P a
braced = P.local (pushCtx CtxOpaque)
{-# INLINE braced #-}

-- | Run the part of a classic @if@ from the condition to the @else@ token.
-- In this part, @then@ and @else@ do not close a block that a @do@ after
-- @then@ or @else@ opened.
withClassicIf :: P a -> P a
withClassicIf = P.local (\env -> env {envLayout = go (envLayout env)})
  where
    go contexts =
      case contexts of
        CtxImplicit indent semis (Just n) : rest -> CtxImplicit indent semis (Just (n + 1)) : rest
        ctx : rest -> ctx : go rest
        [] -> []

-- | The environment of the parser.
askEnv :: P Env
askEnv = P.ask
{-# INLINE askEnv #-}

-- | Move forward to the token index. The index must not be less than the
-- index of the next token.
skipToIndex :: Int -> P ()
skipToIndex j = do
  i <- tokIndex
  when (j > i) (P.advance (j - i))

-- | The top-level block of a module, and then the end of the input. The
-- result has the errors, and the span of the @}@ token if the block has
-- explicit braces.
--
-- The block opens at the next token, also if the token is a pragma. This is
-- the same as in the layout algorithm of the lexer, which applies the
-- layout rule to pragma tokens.
--
-- The body gives its errors. It must end with 'recoverItems', thus it stops
-- only at the end of the block. A missing @}@ and a token after the @}@ are
-- errors only if the body has no error: after an error, the braces that the
-- parser found are possibly not the correct pairs.
moduleBlock :: P (ItemErrors, a) -> P ([ParseFailure], a, Maybe SourceSpan)
moduleBlock body = do
  i <- tokIndex
  env <- P.ask
  case kindAtIndex env i of
    TkSpecialLBrace -> do
      expectedTok TkSpecialLBrace
      ((errs, out), closeSpan) <-
        braced $ do
          result <- body
          closeSpan <-
            optional . tokenSatisfy $ \t ->
              case lexTokenKind t of
                TkSpecialRBrace -> Just (lexTokenSpan t)
                _ -> Nothing
          pure (result, closeSpan)
      end <- spanEnd
      atEnd <- nextTokenIs TkEOF
      let blockErrs
            | null errs && not (isJust closeSpan && atEnd) = [unexpectedToken (envTokens env) end (Expected (if isJust closeSpan then "end of input" else tokenKindName TkSpecialRBrace))]
            | otherwise = inOrder errs
      pure (blockErrs, out, closeSpan)
    _ -> do
      let col = colAtIndex env i
      -- The first token of the block has no virtual @;@ before it.
      P.put (afterVirtualSemi i)
      (errs, out) <- P.local (pushCtx (CtxImplicit col True Nothing)) body
      pure (inOrder errs, out, Nothing)
  where
    inOrder = reverse . map snd

-- | The errors in the items of a block, the last error first. Each error has
-- the index of its token.
type ItemErrors = [(Int, ParseFailure)]

-- | Items with zero or more semicolons before and after each item, up to the
-- end of the block of the module. If an item fails, the parser records the
-- error and continues at the next item of the block ('skipToNextItem'). The
-- first argument is the errors before the items.
--
-- An item can end before a token that cannot come next, as in @f = 1 )@. Then
-- the item stays, and the error is at the token.
--
-- Use this function only for a block that is not in a 'try' or a
-- 'lookAhead': there, a failure is possibly not an error of the input. The
-- caller must also make sure that nothing after the block can accept the
-- token where an item fails.
--
-- The check for the end of the block comes after an item fails. Thus an item
-- that does not fail has no additional work.
--
-- An import can come after items that all failed, as in @imprt A@ before
-- @import B@. Then the items end before the import, thus the caller can read
-- the import. In all other cases, the items end at the end of the block.
recoverItems :: ItemErrors -> P a -> P (ItemErrors, [a])
recoverItems = recoverItemsWith False
{-# INLINE recoverItems #-}

-- | The same as 'recoverItems', but the items also end at a token that cannot
-- start an item.
--
-- A separator or the end of the block must come after each item. If a
-- different token comes after an item, as in @import A B@, the error is at
-- the token, and the parser continues at the next item. Without this rule, the
-- items would end at the token, and the caller would read it as the start of
-- a declaration.
recoverLeadingItems :: ItemErrors -> P a -> P (ItemErrors, [a])
recoverLeadingItems = recoverItemsWith True
{-# INLINE recoverLeadingItems #-}

-- | The result of one item of 'recoverItemsWith'.
data ItemResult a
  = ItemParsed !a
  | -- | The item failed. The fields are those of the handler of 'P.recover'.
    ItemFailed !Int !Int Expected

recoverItemsWith :: Bool -> ItemErrors -> P a -> P (ItemErrors, [a])
recoverItemsWith stopAtOtherItem errs0 item = go errs0 []
  where
    go errs acc = do
      skipSemicolons
      result <- P.recover (ItemParsed <$> item) (\j far expected -> pure (ItemFailed j far expected))
      case result of
        ItemParsed parsed
          | stopAtOtherItem -> do
              ended <- atItemEnd
              next <- if ended then pure (Just errs) else skipToNextItem True 0 ExpectedUnknown errs
              case next of
                Nothing -> pure (errs, reverse (parsed : acc))
                Just errs' -> go errs' (parsed : acc)
          | otherwise -> go errs (parsed : acc)
        ItemFailed j far expected -> do
          start <- tokIndex
          next <-
            if stopAtOtherItem && j == start
              then pure Nothing
              else skipToNextItem stopAtOtherItem far expected errs
          case next of
            Nothing -> pure (errs, reverse acc)
            Just errs' -> do
              skipSemicolons
              atImport <- nextTokenIs TkKeywordImport
              if atImport && null acc && not stopAtOtherItem
                then pure (errs', [])
                else go errs' acc
{-# INLINE recoverItemsWith #-}

-- | 'True' if the item before the next index is complete: the next token is a
-- separator, the @}@ of explicit braces or the end of the input, or the next
-- token starts a new item of the block or closes the block. A closing bracket
-- does not complete an item, although the token primitives do not see it.
atItemEnd :: P Bool
atItemEnd = do
  i <- tokIndex
  env <- P.ask
  grant <- P.get
  let ends j =
        case kindAtIndex env j of
          TkEOF -> True
          TkSpecialSemicolon -> True
          kind
            | CtxImplicit indent _ _ : _ <- envLayout env ->
                atLineStartAt (envTokens env) j
                  && colAtIndex env j <= indent
                  && layoutClassAt (envTokens env) j /= classCloser
                  || isPragmaAt env j && ends (j + 1)
            | otherwise -> kind == TkSpecialRBrace || isPragmaAt env j && ends (j + 1)
  pure $! ends (max i (grantIndex grant))

-- | Go from the start of an item that failed to the next item of the block of
-- the module. The arguments are whether the item is an import, the index of the
-- farthest token that the item reached, what the parser expected there, and
-- the errors before it. The result is the errors with the new error, or
-- 'Nothing' at the end of the block. At the end of the block, the parser does
-- not move.
--
-- * In an implicit layout block, the next item starts at the next token that
--   gets a virtual @;@ in this block. The search ignores a @;@ token, because
--   it can be a part of an inner block. But an import has no inner block, thus
--   the next item after an import can also start at a @;@ token.
--
--   The search starts at the failed item and not at the failure. After a
--   missing closing brace, the parser reads into the next item, because
--   there is no layout in explicit braces. The next item is then before the
--   failure. For the same reason, the parser can find an error again. Thus an
--   error is new only if it comes after the last error.
--
--   A line to the left of the block ends the search at the end of the input,
--   because it ends the block. This occurs if only the first item of the
--   module has an indentation. A later token at the same indentation is then
--   a part of an item, and an error in it is not a real error.
--
-- * In explicit braces, the next item starts at the next @;@ outside the
--   braces that the failed item opened. The search ignores the other
--   brackets, because an error is frequently a missing bracket.
--
-- * An @import@ that is not in the import section gives one error together
--   with the imports directly after it. They have the same cause.
skipToNextItem :: Bool -> Int -> Expected -> ItemErrors -> P (Maybe ItemErrors)
skipToNextItem isImport failIndex0 itemExpected errs = do
  i <- tokIndex
  env <- P.ask
  grant <- P.get
  let toks = envTokens env
      eof = envCount env - 1
      start = skipPragmaTokens toks (max i (grantIndex grant))
      -- The next index can be before pending pragmas and a @;@ that the
      -- parser took.
      failIndex = max start failIndex0
      expected
        | failIndex /= start = itemExpected
        | atItemStart = Expected "declaration"
        -- The item before this one ended at a token that is not a separator.
        | otherwise = Expected "end of declaration"
      atItemStart =
        grant == afterVirtualSemi start
          || case previousKind (start - 1) of
            Just TkSpecialSemicolon -> True
            Just TkSpecialLBrace -> True
            _ -> False
      -- The item failed at its first token, and the token is @import@.
      isMisplacedImport = not isImport && failIndex == start && kindAtIndex env start == TkKeywordImport
      skipsItemAt j = isMisplacedImport && kindAtIndex env (skipPragmaTokens toks j) == TkKeywordImport
      previousKind j
        | j < 0 = Nothing
        | isPragmaAt env j = previousKind (j - 1)
        | otherwise = Just (kindAtIndex env j)
      isLeftOf indent j = atLineStartAt toks j && colAtIndex env j < indent
      nextLayoutItem indent semis depth = go start
        where
          go j
            | j >= eof = eof
            | isLeftOf indent j = eof
            | isImport && j >= failIndex && kindAtIndex env j == TkSpecialSemicolon = j
            | j == start = go (j + 1)
            | startsLayoutItem env indent semis j
                && not (closedByToken env indent depth False j)
                -- A comma cannot start an item. It is a part of a list.
                && kindAtIndex env j /= TkSpecialComma
                && not (skipsItemAt j) =
                j
            | otherwise = go (j + 1)
      nextBracedItem = go (0 :: Int) start
        where
          go !open j
            | j >= eof = eof
            | otherwise =
                case kindAtIndex env j of
                  TkSpecialLBrace -> go (open + 1) (j + 1)
                  TkSpecialRBrace
                    | open == 0 -> j
                    | otherwise -> go (open - 1) (j + 1)
                  TkSpecialSemicolon
                    | open == 0 && j >= failIndex && not (skipsItemAt (j + 1)) -> j
                  _ -> go open (j + 1)
      -- The parser is at the next item. The state shows that the parser took
      -- the virtual @;@ before the item.
      continueAt next errIndex err = do
        P.setIndex next
        P.put (afterVirtualSemi next)
        pure . Just $
          case errs of
            (lastIndex, _) : _ | errIndex <= lastIndex -> errs
            _ -> (errIndex, err) : errs
  case envLayout env of
    _ | start >= eof -> pure Nothing
    CtxImplicit indent semis depth : _ ->
      let next = nextLayoutItem indent semis depth
          layoutEndsItem =
            failIndex == next && kindAtIndex env next /= TkSpecialSemicolon
              || failIndex /= start && isLeftOf indent failIndex
       in if layoutEndsItem
            then
              -- The parser needed more tokens, but the layout rule ended the
              -- item. The error is at the last token of the item.
              continueAt next (failIndex - 1) (unexpectedEnd toks failIndex expected)
            else continueAt next failIndex (unexpectedToken toks failIndex expected)
    _
      | kindAtIndex env start == TkSpecialRBrace -> pure Nothing
      | otherwise -> continueAt nextBracedItem failIndex (unexpectedToken toks failIndex expected)
{-# NOINLINE skipToNextItem #-}

-- | The start of the body of a module: 'moduleBlock' without the end of
-- the block. The parser can stop before the end of the module.
moduleBlockStart :: P a -> P a
moduleBlockStart body = do
  i <- tokIndex
  env <- P.ask
  case kindAtIndex env i of
    TkSpecialLBrace -> do
      expectedTok TkSpecialLBrace
      braced body
    _ -> do
      let col = colAtIndex env i
      -- The first token of the block has no virtual @;@ before it.
      P.put (afterVirtualSemi i)
      P.local (pushCtx (CtxImplicit col True Nothing)) body

-- | The kind of the token at the next index. This does not step over a
-- pragma token.
peekRawTokenKind :: P (Maybe LexTokenKind)
peekRawTokenKind = do
  i <- tokIndex
  env <- P.ask
  pure $
    if i < envCount env
      then Just $! kindAtIndex env i
      else Nothing

-- | The block of a multi-way if. Call it before the first @|@. The block
-- has no virtual @;@, and it is empty if the @|@ is not to the right of the
-- enclosing block. An empty block has no alternative, thus the parser then
-- fails.
multiWayIfBlock :: P a -> P a
multiWayIfBlock body = do
  i <- tokIndex
  env <- P.ask
  guardP (i < envCount env)
  let col = colAtIndex env i
      parentIndent = enclosingIndent (envLayout env)
  guardP (col > parentIndent)
  P.local (pushCtx (CtxImplicit col False Nothing)) (body <* closeImplicitBlock)
