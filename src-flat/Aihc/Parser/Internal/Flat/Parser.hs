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
    runParser,
    ask,
    local,
    get,
    put,
    getIndex,
    setIndex,
    advance,
    failAt,
    unsupported,
    (<|>),
    try,
    lookAhead,
    recover,
  )
where

import Data.Text (Text)
import GHC.Exts (Int (I#), Int#, isTrue#, oneShot, (+#), (==#))

-- | The result of a parser. It is a value with the next index and the next
-- state, or the index of a failure, or the name of an unsupported form.
type Result# a = (# (# a, Int#, Int# #) | Int# | Text #)

pattern OK# :: a -> Int# -> Int# -> Result# a
pattern OK# value i s = (# (# value, i, s #) | | #)

pattern Failed# :: Int# -> Result# a
pattern Failed# i = (# | i | #)

pattern Unsupported# :: Text -> Result# a
pattern Unsupported# reason = (# | | reason #)

{-# COMPLETE OK#, Failed#, Unsupported# #-}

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
  | -- | The parser failed at this index.
    Failed !Int
  | -- | The input has a form that the parser does not support.
    Unsupported !Text

instance Functor (Parser r) where
  fmap f (Parser p) = Parser $ \ !env i s ->
    case p env i s of
      OK# a i' s' -> case f a of !b -> OK# b i' s'
      Failed# j -> Failed# j
      Unsupported# reason -> Unsupported# reason
  {-# INLINE fmap #-}

  b <$ Parser p = Parser $ \ !env i s ->
    case p env i s of
      OK# _ i' s' -> OK# b i' s'
      Failed# j -> Failed# j
      Unsupported# reason -> Unsupported# reason
  {-# INLINE (<$) #-}

instance Applicative (Parser r) where
  pure !a = Parser $ \ !_ i s -> OK# a i s
  {-# INLINE pure #-}

  Parser pf <*> Parser pa = Parser $ \ !env i s ->
    case pf env i s of
      OK# f i' s' ->
        case pa env i' s' of
          OK# a i'' s'' -> case f a of !b -> OK# b i'' s''
          Failed# j -> Failed# j
          Unsupported# reason -> Unsupported# reason
      Failed# j -> Failed# j
      Unsupported# reason -> Unsupported# reason
  {-# INLINE (<*>) #-}

  Parser pa <* Parser pb = Parser $ \ !env i s ->
    case pa env i s of
      OK# a i' s' ->
        case pb env i' s' of
          OK# _ i'' s'' -> OK# a i'' s''
          Failed# j -> Failed# j
          Unsupported# reason -> Unsupported# reason
      Failed# j -> Failed# j
      Unsupported# reason -> Unsupported# reason
  {-# INLINE (<*) #-}

  Parser pa *> Parser pb = Parser $ \ !env i s ->
    case pa env i s of
      OK# _ i' s' -> pb env i' s'
      Failed# j -> Failed# j
      Unsupported# reason -> Unsupported# reason
  {-# INLINE (*>) #-}

instance Monad (Parser r) where
  Parser p >>= f = Parser $ \ !env i s ->
    case p env i s of
      OK# a i' s' -> case f a of Parser q -> q env i' s'
      Failed# j -> Failed# j
      Unsupported# reason -> Unsupported# reason
  {-# INLINE (>>=) #-}

  (>>) = (*>)
  {-# INLINE (>>) #-}

-- | Run a parser from index 0 with an environment and a start state.
runParser :: Parser r a -> r -> Int -> Outcome a
runParser (Parser p) !env (I# s) =
  case p env 0# s of
    OK# a _ _ -> Parsed a
    Failed# j -> Failed (I# j)
    Unsupported# reason -> Unsupported reason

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

-- | Fail with the index of the failure.
failAt :: Int -> Parser r a
failAt (I# j) = Parser $ \ !_ _ _ -> Failed# j
{-# INLINE failAt #-}

-- | Stop the parse: the input has a form that the parser does not support.
unsupported :: Text -> Parser r a
unsupported reason = Parser $ \ !_ _ _ -> Unsupported# reason

infixl 3 <|>

-- | Run the second parser if the first parser fails without consuming a
-- token. The second parser starts with the index and the state of the first.
(<|>) :: Parser r a -> Parser r a -> Parser r a
Parser p <|> Parser q = Parser $ \ !env i s ->
  case p env i s of
    OK# a i' s' -> OK# a i' s'
    Failed# j
      | isTrue# (j ==# i) -> q env i s
      | otherwise -> Failed# j
    Unsupported# reason -> Unsupported# reason
{-# INLINE (<|>) #-}

-- | Run a parser. If it fails, it fails without consuming a token.
try :: Parser r a -> Parser r a
try (Parser p) = Parser $ \ !env i s ->
  case p env i s of
    OK# a i' s' -> OK# a i' s'
    Failed# _ -> Failed# i
    Unsupported# reason -> Unsupported# reason
{-# INLINE try #-}

-- | Run a parser and go back to the start index and state. A failure goes
-- through, as in megaparsec.
lookAhead :: Parser r a -> Parser r a
lookAhead (Parser p) = Parser $ \ !env i s ->
  case p env i s of
    OK# a _ _ -> OK# a i s
    Failed# j -> Failed# j
    Unsupported# reason -> Unsupported# reason
{-# INLINE lookAhead #-}

-- | Run a parser. If it fails, run the handler with the index of the
-- failure. The handler starts with the index and the state of the parser. In
-- contrast to '<|>', the handler also runs after a consumed token.
recover :: Parser r a -> (Int -> Parser r a) -> Parser r a
recover (Parser p) handler = Parser $ \ !env i s ->
  case p env i s of
    OK# a i' s' -> OK# a i' s'
    Failed# j -> case handler (I# j) of Parser q -> q env i s
    Unsupported# reason -> Unsupported# reason
{-# INLINE recover #-}
