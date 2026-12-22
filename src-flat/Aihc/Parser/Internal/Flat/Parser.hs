{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}

-- |
-- Module      : Aihc.Parser.Internal.Flat.Parser
-- Description : The parser type of the flat parser
--
-- A parser is a function from an environment, a token index and a state to
-- a result. The design is that of the stateful parser of the @flatparse@
-- library, with one difference: a failure holds the index of the token where
-- it occurred, and the index is not boxed. A failure is frequent, because
-- each optional part that is not in the input gives one. Thus a failure must
-- allocate no memory.
--
-- This module knows nothing about tokens. See
-- "Aihc.Parser.Internal.Flat.Monad" for the token primitives.
module Aihc.Parser.Internal.Flat.Parser
  ( Parser,
    Outcome (..),
    Expected (..),
    runParser,
    ask,
    local,
    get,
    put,
    getIndex,
    setIndex,
    advance,
    failAt,
    (<|>),
    (<||>),
    try,
    tryUnless,
    failFrom,
    lookAhead,
    recover,
    label,
    region,
  )
where

import Data.Text (Text)
import GHC.Exts (Int (I#), Int#, isTrue#, oneShot, (+#), (==#), (>#))

-- | What the parser expected at the token of a failure. A failure occurs
-- frequently in correct input. Thus most failures have a constant value, which
-- allocates no memory.
data Expected
  = -- | The parser does not know what it expected.
    ExpectedUnknown
  | -- | The name of the expected syntax.
    Expected Text
  | -- | The alternatives of '<|>'.
    ExpectedEither Expected Expected
  | -- | The syntax that the parser was in. See 'region'.
    ExpectedIn Text Expected

-- | The result of a parser. It is a value with the next index and the next
-- state, or a failure.
--
-- A failure has two indices. The first index is for '<|>': the second parser
-- runs only if this index is the start index. 'try' changes it. The second
-- index is the farthest token that the parser reached. It is for the error
-- message, and it is not less than the first index. The last field is what the
-- parser expected at the second index.
--
-- The two alternatives of the sum use the same registers, thus the additional
-- fields of a failure do not make the result larger.
type Result# a = (# (# a, Int#, Int# #) | (# Int#, Int#, Expected #) #)

pattern OK# :: a -> Int# -> Int# -> Result# a
pattern OK# value i s = (# (# value, i, s #) | #)

pattern Failed# :: Int# -> Int# -> Expected -> Result# a
pattern Failed# i far e = (# | (# i, far, e #) #)

{-# COMPLETE OK#, Failed# #-}

-- | A parser with the environment @r@. The arguments of the function are the
-- environment, the index of the next token, and the state.
--
-- 'pure', 'fmap' and '<*>' calculate the value to weak head normal form,
-- thus they make no thunk.
newtype Parser r a = MkParser (r -> Int# -> Int# -> Result# a)

-- | The constructor of a parser. It marks the function as one-shot: a parser
-- usually runs one time for each time that the program makes it. Without the
-- mark, GHC does not move the work before a parser into the function. For
-- example, @f x = let y = g x in p y@ then has one argument, and a call of
-- @f@ with the three other arguments makes partial applications. This is the
-- one-shot trick for state monads in the notes of GHC.
pattern Parser :: (r -> Int# -> Int# -> Result# a) -> Parser r a
pattern Parser p <- MkParser p
  where
    Parser p = MkParser (oneShot (\env -> oneShot (\(i :: Int#) -> oneShot (\(s :: Int#) -> p env i s))))

{-# COMPLETE Parser #-}

-- | The result of 'runParser'.
data Outcome a
  = Parsed !a
  | -- | The parser failed. The fields are the index of the farthest token that
    -- it reached, and what it expected there.
    Failed !Int Expected

instance Functor (Parser r) where
  fmap f (Parser p) = Parser $ \ !env i s ->
    case p env i s of
      OK# a i' s' -> case f a of !b -> OK# b i' s'
      Failed# j far e -> Failed# j far e
  {-# INLINE fmap #-}

  b <$ Parser p = Parser $ \ !env i s ->
    case p env i s of
      OK# _ i' s' -> OK# b i' s'
      Failed# j far e -> Failed# j far e
  {-# INLINE (<$) #-}

instance Applicative (Parser r) where
  pure !a = Parser $ \ !_ i s -> OK# a i s
  {-# INLINE pure #-}

  Parser pf <*> Parser pa = Parser $ \ !env i s ->
    case pf env i s of
      OK# f i' s' ->
        case pa env i' s' of
          OK# a i'' s'' -> case f a of !b -> OK# b i'' s''
          Failed# j far e -> Failed# j far e
      Failed# j far e -> Failed# j far e
  {-# INLINE (<*>) #-}

  Parser pa <* Parser pb = Parser $ \ !env i s ->
    case pa env i s of
      OK# a i' s' ->
        case pb env i' s' of
          OK# _ i'' s'' -> OK# a i'' s''
          Failed# j far e -> Failed# j far e
      Failed# j far e -> Failed# j far e
  {-# INLINE (<*) #-}

  Parser pa *> Parser pb = Parser $ \ !env i s ->
    case pa env i s of
      OK# _ i' s' -> pb env i' s'
      Failed# j far e -> Failed# j far e
  {-# INLINE (*>) #-}

instance Monad (Parser r) where
  Parser p >>= f = Parser $ \ !env i s ->
    case p env i s of
      OK# a i' s' -> case f a of Parser q -> q env i' s'
      Failed# j far e -> Failed# j far e
  {-# INLINE (>>=) #-}

  (>>) = (*>)
  {-# INLINE (>>) #-}

-- | Run a parser from index 0 with an environment and a start state.
runParser :: Parser r a -> r -> Int -> Outcome a
runParser (Parser p) !env (I# s) =
  case p env 0# s of
    OK# a _ _ -> Parsed a
    Failed# _ far e -> Failed (I# far) e

-- | The environment.
ask :: Parser r r
ask = Parser $ \ !env i s -> OK# env i s
{-# INLINE ask #-}

-- | Run a parser with a changed environment.
local :: (r -> r) -> Parser r a -> Parser r a
local f (Parser p) = Parser $ \ !env i s -> case f env of !env' -> p env' i s
{-# INLINE local #-}

-- | The state.
get :: Parser r Int
get = Parser $ \ !_ i s -> OK# (I# s) i s
{-# INLINE get #-}

put :: Int -> Parser r ()
put (I# s) = Parser $ \ !_ i _ -> OK# () i s
{-# INLINE put #-}

-- | The index of the next token.
getIndex :: Parser r Int
getIndex = Parser $ \ !_ i s -> OK# (I# i) i s
{-# INLINE getIndex #-}

-- | Set the index. The new index must not be after the end of the tokens.
setIndex :: Int -> Parser r ()
setIndex (I# i) = Parser $ \ !_ _ s -> OK# () i s
{-# INLINE setIndex #-}

-- | Move the index forward. The function does not know the count of tokens,
-- thus the caller must make sure that the new index is not after the end.
advance :: Int -> Parser r ()
advance (I# n) = Parser $ \ !_ i s -> OK# () (i +# n) s
{-# INLINE advance #-}

-- | Fail with the index of the failure and what the parser expected there.
failAt :: Int -> Expected -> Parser r a
failAt (I# j) e = Parser $ \ !_ _ _ -> Failed# j j e
{-# INLINE failAt #-}

infixl 3 <|>

infixl 3 <||>

-- | Run the second parser if the first parser fails without consuming a
-- token. The second parser starts with the index and the state of the first.
--
-- If the two parsers fail, the failure has the farthest token of the two. If
-- the two tokens are the same, the parser expected the two alternatives.
(<|>) :: Parser r a -> Parser r a -> Parser r a
(<|>) = alternative $ \e e' ->
  case (e, e') of
    (ExpectedUnknown, _) -> e'
    (_, ExpectedUnknown) -> e
    _ -> ExpectedEither e e'
{-# INLINE (<|>) #-}

-- | The same as '<|>', but a failure of the two parsers at the same token has
-- only the expected syntax of the second parser. Thus the failure allocates no
-- memory. Use this in a parser with a 'label', because the label replaces the
-- expected syntax, and in a parser that fails frequently in correct input.
(<||>) :: Parser r a -> Parser r a -> Parser r a
(<||>) = alternative (\_ e' -> e')
{-# INLINE (<||>) #-}

alternative :: (Expected -> Expected -> Expected) -> Parser r a -> Parser r a -> Parser r a
alternative merge (Parser p) (Parser q) = Parser $ \ !env i s ->
  case p env i s of
    OK# a i' s' -> OK# a i' s'
    Failed# j far e
      | isTrue# (j ==# i) ->
          case q env i s of
            OK# a i' s' -> OK# a i' s'
            Failed# j' far' e'
              | isTrue# (far ># far') -> Failed# j' far e
              | isTrue# (far ==# far') -> case merge e e' of !both -> Failed# j' far both
              | otherwise -> Failed# j' far' e'
      | otherwise -> Failed# j far e
{-# INLINE alternative #-}

-- | Run a parser. If it fails, it fails without consuming a token. The failure
-- keeps the farthest token.
try :: Parser r a -> Parser r a
try (Parser p) = Parser $ \ !env i s ->
  case p env i s of
    OK# a i' s' -> OK# a i' s'
    Failed# _ far e -> Failed# i far e
{-# INLINE try #-}

-- | The same as 'try', but if the first parser succeeds with 'True' after a
-- failure, the failure does not change. The first parser starts at the start
-- index, and it runs only after a failure.
tryUnless :: Parser r Bool -> Parser r a -> Parser r a
tryUnless (Parser commit) (Parser p) = Parser $ \ !env i s ->
  case p env i s of
    OK# a i' s' -> OK# a i' s'
    Failed# j far e ->
      case commit env i s of
        OK# True _ _ -> Failed# j far e
        _ -> Failed# i far e
{-# INLINE tryUnless #-}

-- | Run a parser. If it fails without consuming a token, the failure gets
-- the index. Other failures go through.
failFrom :: Int -> Parser r a -> Parser r a
failFrom (I# start) (Parser p) = Parser $ \ !env i s ->
  case p env i s of
    OK# a i' s' -> OK# a i' s'
    Failed# j far e
      | isTrue# (j ==# i) -> Failed# start (if isTrue# (far ==# i) then start else far) e
      | otherwise -> Failed# j far e
{-# INLINE failFrom #-}

-- | Run a parser and go back to the start index and state. A failure goes
-- through, as in megaparsec.
lookAhead :: Parser r a -> Parser r a
lookAhead (Parser p) = Parser $ \ !env i s ->
  case p env i s of
    OK# a _ _ -> OK# a i s
    Failed# j far e -> Failed# j far e
{-# INLINE lookAhead #-}

-- | Run a parser. If it fails, run the handler. The arguments of the handler
-- are the index of the failure, the index of the farthest token, and what the
-- parser expected there. The handler starts with the index and the state of the
-- parser. In contrast to '<|>', the handler also runs after a consumed token.
recover :: Parser r a -> (Int -> Int -> Expected -> Parser r a) -> Parser r a
recover (Parser p) handler = Parser $ \ !env i s ->
  case p env i s of
    OK# a i' s' -> OK# a i' s'
    Failed# j far e -> case handler (I# j) (I# far) e of Parser q -> q env i s
{-# INLINE recover #-}

-- | Give a name to the syntax that a parser reads. If the parser fails at its
-- first token, it expected this syntax.
label :: Text -> Parser r a -> Parser r a
label name (Parser p) = Parser $ \ !env i s ->
  case p env i s of
    OK# a i' s' -> OK# a i' s'
    Failed# j far e
      | isTrue# (far ==# i) -> Failed# j far (Expected name)
      | otherwise -> Failed# j far e
{-# INLINE label #-}

-- | Add a context to a failure of the parser, for example @while parsing
-- lambda body@.
region :: Text -> Parser r a -> Parser r a
region context (Parser p) = Parser $ \ !env i s ->
  case p env i s of
    OK# a i' s' -> OK# a i' s'
    Failed# j far e -> Failed# j far (ExpectedIn context e)
{-# INLINE region #-}
