{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Parser.FlatLayout
-- Description : Prototype of parser-driven layout with flatparse
-- License     : Unlicense
--
-- This prototype shows that a flatparse parser can do the Haskell layout
-- rule, including the parse-error(t) rule, without a change to the token
-- stream. The grammar is a small part of Haskell.
--
-- = Layout state
--
-- * The reader environment holds the current layout context ('Ctx'). A block
--   parser sets it with 'FP.local'. When the block parser returns, the old
--   context is back. flatparse also gives the old environment back when the
--   parser backtracks.
--
-- * The 'Int' state of flatparse holds one /grant/: the token index and the
--   block indentation of the token that already has its virtual @{@ or @;@.
--   flatparse resets the 'Int' state when the parser backtracks.
--
-- = Layout rules
--
-- * A token at the start of a line, at or to the left of the indentation of
--   the current implicit block, is hidden from the parser ('layoutGuard').
--   This stops the current item.
--
-- * A virtual @;@ ('virtualSemi') is a parser that consumes no token. It
--   succeeds at a hidden token that is at the block indentation, and then
--   grants that token.
--
-- * A virtual @}@ is the block parser that returns. The block ends when an
--   item cannot start or continue at the next token. This is the
--   parse-error(t) rule of the Haskell Report.
--
-- = Commitment
--
-- flatparse backtracks on each failure. Thus an item that fails after it
-- consumed tokens would go back to its start, and its block would end at the
-- wrong place. To prevent this, the parser uses 'commit' and 'expect' after
-- the first tokens of a construct. They change a failure into an error,
-- which does not backtrack.
module Aihc.Parser.FlatLayout
  ( parseLayoutModule,
    ParseError (..),
    formatParseError,
  )
where

import Aihc.Parser.FlatLayout.Lexer (lexSource)
import Aihc.Parser.FlatLayout.Syntax
import Aihc.Parser.FlatLayout.Tokens
import Control.Monad (unless, when)
import Data.Bits (shiftL)
import Data.Text (Text)
import Data.Text qualified as T
import FlatParse.Stateful qualified as FP

-- | The layout context of the current block.
data Ctx
  = -- | An implicit block with its indentation column.
    CtxImplicit !Int
  | -- | An explicit block, or no block. The layout rule does not hide tokens.
    CtxExplicit

data Env = Env
  { envTable :: !TokTable,
    envCtx :: !Ctx
  }

-- | A parse error at a token index.
data ParseError = ParseError
  { parseErrorToken :: !Int,
    parseErrorExpecting :: !Text
  }
  deriving (Eq, Show)

type P = FP.Parser Env ParseError

-- | Parse a module of the prototype grammar.
parseLayoutModule :: Text -> Either Text Module
parseLayoutModule src = do
  (bytes, table) <- lexSource src
  case FP.runParser moduleP (Env {envTable = table, envCtx = CtxExplicit}) 0 bytes of
    FP.OK m _ _ -> Right m
    FP.Err e -> Left (formatParseError table e)
    FP.Fail -> Left "parse failed"

formatParseError :: TokTable -> ParseError -> Text
formatParseError table (ParseError i expecting) =
  T.concat
    [ T.pack (show (tokenLine table i)),
      ":",
      T.pack (show (tokenCol table i)),
      ": unexpected ",
      found,
      ", expecting ",
      expecting
    ]
  where
    found =
      case tokenText table i of
        "" -> "end of input"
        t -> "'" <> t <> "'"

-------------------------------------------------------------------------------
-- Token primitives

-- | The index of the next token.
tokIndex :: P Int
tokIndex = do
  FP.Pos remaining <- FP.getPos
  env <- FP.ask
  pure (tokTableCount (envTable env) - remaining)
{-# INLINE tokIndex #-}

-- | The value of the 'Int' state that grants token @i@ in a block with
-- indentation @m@.
grant :: Int -> Int -> Int
grant i m = (i `shiftL` 24) + m
{-# INLINE grant #-}

-- | Fail if the layout rule hides token @i@ from the current block.
layoutGuard :: Int -> P ()
layoutGuard i = do
  env <- FP.ask
  case envCtx env of
    CtxImplicit m
      | tokenAtLineStart (envTable env) i -> hiddenAtLineStart env m
    _ -> pure ()
  where
    -- The slow path: a token at the start of a line.
    hiddenAtLineStart env m =
      when (tokenCol (envTable env) i <= m) $ do
        granted <- FP.get
        unless (granted == grant i m) FP.failed
{-# INLINE layoutGuard #-}

-- | The tag of the next token. The token stays in the input. Fail if the
-- layout rule hides it.
--
-- The grammar dispatches on this tag with @case@, so that it reads each
-- token once and does not try one alternative after another.
peekTag :: P Tag
peekTag = do
  i <- tokIndex
  layoutGuard i
  w <- FP.lookahead FP.anyWord8
  pure (toEnum (fromIntegral w))
{-# INLINE peekTag #-}

-- | Skip the next token. Use it only after 'peekTag'.
skipTok :: P ()
skipTok = FP.skip 1
{-# INLINE skipTok #-}

-- | Take the next token and return its text. Use it only after 'peekTag'.
takeText :: P Text
takeText = do
  i <- tokIndex
  env <- FP.ask
  skipTok
  pure (tokenText (envTable env) i)
{-# INLINE takeText #-}

-- | Take a token of the given tag.
tag :: Tag -> P ()
tag t = do
  t' <- peekTag
  if t == t' then skipTok else FP.failed
{-# INLINE tag #-}

-- | Take a token of the given tag and return its text.
tagText :: Tag -> P Text
tagText t = do
  t' <- peekTag
  if t == t' then takeText else FP.failed
{-# INLINE tagText #-}

-- | An error at the next token. 'FP.<|>' runs it at the position where the
-- failed alternative started.
errorHere :: Text -> P a
errorHere expecting = do
  i <- tokIndex
  FP.err (ParseError i expecting)

-- | Run a parser. Change a failure into an error at the next token. The
-- error value is made only when the parser fails.
commit :: Text -> P a -> P a
commit expecting p = p FP.<|> errorHere expecting
{-# INLINE commit #-}

expect :: Tag -> Text -> P ()
expect t expecting = tag t FP.<|> errorHere expecting
{-# INLINE expect #-}

-- | Zero or more. The loop makes no 'Maybe'.
manyP :: P a -> P [a]
manyP p = go
  where
    go = FP.withOption p (\x -> (x :) <$> go) (pure [])
{-# INLINE manyP #-}

-- | One or more.
someP :: P a -> P [a]
someP p = (:) <$> p <*> manyP p
{-# INLINE someP #-}

-------------------------------------------------------------------------------
-- Layout

-- | A virtual semicolon: the next token starts a line at the indentation of
-- the current implicit block, and has no grant yet.
virtualSemi :: P ()
virtualSemi = do
  env <- FP.ask
  case envCtx env of
    CtxImplicit m -> do
      i <- tokIndex
      granted <- FP.get
      let table = envTable env
      if tokenAtLineStart table i && tokenCol table i == m && granted /= grant i m
        then FP.put (grant i m)
        else FP.failed
    CtxExplicit -> FP.failed

semi :: P Sep
semi = (SepExplicit <$ tag TagSemicolon) FP.<|> (SepVirtual <$ virtualSemi)

-- | A block after @where@, @let@, @do@, or @of@.
block :: P a -> P (Block a)
block item = explicitBlock FP.<|> implicitBlock
  where
    explicitBlock = do
      tag TagLBrace
      FP.local (\e -> e {envCtx = CtxExplicit}) $ do
        (xs, seps) <- items item
        expect TagRBrace "'}'"
        pure (Block Explicit xs seps)

    implicitBlock = do
      env <- FP.ask
      i <- tokIndex
      let n = tokenCol (envTable env) i
          parent =
            case envCtx env of
              CtxImplicit m -> m
              CtxExplicit -> 0
      if n > parent
        then do
          -- The virtual @{@ takes the place of the virtual @;@ of the first
          -- token.
          FP.put (grant i n)
          (xs, seps) <- FP.local (\e -> e {envCtx = CtxImplicit n}) (items item)
          pure (Block Implicit xs seps)
        else -- The next token is not to the right of the enclosing block.
        -- The block is empty, and the token stays for the enclosing block.
          pure (Block Implicit [] [])

-- | Items separated by semicolons. An item can be empty. The list ends at
-- the first place where no item can start and no semicolon follows.
--
-- The result has the items and, for each item after the first, the last
-- separator before it.
items :: P a -> P ([a], [Sep])
items item = go [] [] Nothing
  where
    go acc seps lastSep =
      FP.withOption
        item
        ( \x -> case (lastSep, acc) of
            (Just s, _ : _) -> next (x : acc) (s : seps)
            _ -> next (x : acc) seps
        )
        (next acc seps)
    next acc seps =
      FP.withOption
        semi
        (go acc seps . Just)
        (pure (reverse acc, reverse seps))

-------------------------------------------------------------------------------
-- Grammar

moduleP :: P Module
moduleP = do
  name <- FP.withOption (tag TagModule) (const (Just <$> header)) (pure Nothing)
  body <- block decl
  expect TagEOF "a declaration or end of input"
  pure (Module name body)
  where
    header = do
      n <- commit "module name" (tagText TagConId)
      expect TagWhere "'where'"
      pure n

decl :: P Decl
decl = do
  name <- tagText TagVarId
  pats <- manyP apat
  r <- commit "'=' or '|'" (rhs TagEquals "'='")
  Decl name pats r <$> optionalWhere

rhs :: Tag -> Text -> P Rhs
rhs arrowTag arrowName = plain FP.<|> guarded
  where
    plain = do
      tag arrowTag
      Plain <$> commit "an expression" expr
    guarded = Guarded <$> someP guardAlt
    guardAlt = do
      tag TagPipe
      g <- commit "a guard" expr
      expect arrowTag arrowName
      e <- commit "an expression" expr
      pure (g, e)

optionalWhere :: P (Maybe (Block Decl))
optionalWhere = FP.withOption (tag TagWhere) (const (Just <$> block decl)) (pure Nothing)

expr :: P Exp
expr = do
  e <- lexp
  rest <- manyP ((,) <$> operator <*> commit "an expression" lexp)
  pure (if null rest then e else Infix e rest)

operator :: P Op
operator = do
  t <- peekTag
  case t of
    TagVarSym -> OpSym <$> takeText
    TagConSym -> OpSym <$> takeText
    TagBacktick -> skipTok >> backtick
    _ -> FP.failed
  where
    backtick = do
      v <- commit "an identifier" name
      expect TagBacktick "'`'"
      pure (OpBacktick v)
    name = do
      t <- peekTag
      case t of
        TagVarId -> takeText
        TagConId -> takeText
        _ -> FP.failed

lexp :: P Exp
lexp = do
  t <- peekTag
  case t of
    TagBackslash -> skipTok >> lambda
    TagLet -> skipTok >> letExpr
    TagIf -> skipTok >> ifExpr
    TagCase -> skipTok >> caseExpr
    TagDo -> skipTok >> doExpr
    _ -> fexp
  where
    -- Each parser below starts after its keyword.
    lambda = do
      ps <- commit "a pattern" (someP apat)
      expect TagRightArrow "'->'"
      Lambda ps <$> commit "an expression" expr

    letExpr = do
      ds <- block decl
      expect TagIn "'in'"
      Let ds <$> commit "an expression" expr

    -- DoAndIfThenElse: an optional semicolon before @then@ and @else@. A
    -- virtual semicolon comes when @then@ or @else@ is at the indentation
    -- of the enclosing @do@ block.
    ifExpr = do
      c <- commit "an expression" expr
      s1 <- optionalSemi
      expect TagThen "'then'"
      t <- commit "an expression" expr
      s2 <- optionalSemi
      expect TagElse "'else'"
      If c s1 t s2 <$> commit "an expression" expr

    caseExpr = do
      scrut <- commit "an expression" expr
      expect TagOf "'of'"
      Case scrut <$> block alt

    doExpr = Do <$> block stmt
    optionalSemi = FP.withOption semi (pure . Just) (pure Nothing)

alt :: P Alt
alt = do
  p <- pat
  r <- commit "'->' or '|'" (rhs TagRightArrow "'->'")
  Alt p r <$> optionalWhere

stmt :: P Stmt
stmt = do
  t <- peekTag
  case t of
    TagLet -> skipTok >> letStmt
    -- A pattern and an expression can start the same way. The parser tries
    -- the pattern first and backtracks when no @<-@ follows.
    _ -> bindStmt FP.<|> (ExpStmt <$> expr)
  where
    -- A @let@ statement, or a @let@ expression when @in@ follows.
    letStmt = do
      ds <- block decl
      FP.branch
        (tag TagIn)
        (ExpStmt . Let ds <$> commit "an expression" expr)
        (pure (LetStmt ds))

    bindStmt = do
      p <- pat
      tag TagLeftArrow
      BindStmt p <$> commit "an expression" expr

fexp :: P Exp
fexp = do
  f <- aexp
  args <- manyP aexp
  pure (if null args then f else App f args)

aexp :: P Exp
aexp = do
  t <- peekTag
  case t of
    TagVarId -> Var <$> takeText
    TagConId -> Con <$> takeText
    TagLiteral -> Lit <$> takeText
    TagLParen -> skipTok >> parens
    TagLBracket -> skipTok >> list
    _ -> FP.failed
  where
    -- Each parser below starts after its opening bracket.
    parens =
      FP.branch (tag TagRParen) (pure (Tuple [])) $ do
        e <- commit "an expression" expr
        es <- manyP (tag TagComma *> commit "an expression" expr)
        expect TagRParen "')' or ','"
        pure (if null es then Paren e else Tuple (e : es))

    list =
      FP.branch (tag TagRBracket) (pure (List [])) $ do
        e <- commit "an expression" expr
        es <- manyP (tag TagComma *> commit "an expression" expr)
        expect TagRBracket "']' or ','"
        pure (List (e : es))

pat :: P Pat
pat = do
  t <- peekTag
  case t of
    -- A constructor with zero or more arguments.
    TagConId -> PCon <$> takeText <*> manyP apat
    _ -> apat

apat :: P Pat
apat = do
  t <- peekTag
  case t of
    TagVarId -> PVar <$> takeText
    TagConId -> (`PCon` []) <$> takeText
    TagUnderscore -> PWildcard <$ skipTok
    TagLiteral -> PLit <$> takeText
    TagLParen -> skipTok >> parens
    _ -> FP.failed
  where
    -- After the opening parenthesis.
    parens = do
      p <- pat
      ps <- manyP (tag TagComma *> pat)
      tag TagRParen
      pure (if null ps then PParen p else PTuple (p : ps))
