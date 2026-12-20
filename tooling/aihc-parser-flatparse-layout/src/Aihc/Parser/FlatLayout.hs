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

import Aihc.Parser.FlatLayout.Syntax
import Aihc.Parser.FlatLayout.Tokens
import Aihc.Parser.Token (lexModuleTokensWithExtensions)
import Control.Applicative (many, some)
import Control.Monad (unless)
import Data.Bits (shiftL)
import Data.Functor (void)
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
parseLayoutModule src =
  case FP.runParser moduleP env 0 bytes of
    FP.OK m _ _ -> Right m
    FP.Err e -> Left (formatParseError table e)
    FP.Fail -> Left "parse failed"
  where
    (bytes, table) = encodeTokens (lexModuleTokensWithExtensions [] src)
    env = Env {envTable = table, envCtx = CtxExplicit}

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

-- | The value of the 'Int' state that grants token @i@ in a block with
-- indentation @m@.
grant :: Int -> Int -> Int
grant i m = (i `shiftL` 24) + m

-- | Fail if the layout rule hides token @i@ from the current block.
layoutGuard :: Int -> P ()
layoutGuard i = do
  env <- FP.ask
  case envCtx env of
    CtxImplicit m
      | tokenAtLineStart (envTable env) i,
        tokenCol (envTable env) i <= m -> do
          granted <- FP.get
          unless (granted == grant i m) FP.failed
    _ -> pure ()

-- | Take the next token if the layout rule does not hide it.
anyTok :: P (Int, Tag)
anyTok = do
  i <- tokIndex
  layoutGuard i
  w <- FP.anyWord8
  pure (i, toEnum (fromIntegral w))

-- | Look at the next token. Fail if the layout rule hides it.
peek :: P Tag
peek = FP.lookahead (snd <$> anyTok)

-- | Take a token of the given tag. Return its index.
tag :: Tag -> P Int
tag t = do
  (i, t') <- anyTok
  if t == t' then pure i else FP.failed

tagText :: Tag -> P Text
tagText t = do
  i <- tag t
  env <- FP.ask
  pure (tokenText (envTable env) i)

-- | Run a parser. Change a failure into an error at the next token.
commit :: Text -> P a -> P a
commit expecting p = do
  i <- tokIndex
  FP.cut p (ParseError i expecting)

expect :: Tag -> Text -> P ()
expect t expecting = void (commit expecting (tag t))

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
      _ <- tag TagLBrace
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
    go acc seps lastSep = do
      mx <- FP.optional item
      let (acc', seps') =
            case (mx, lastSep, acc) of
              (Nothing, _, _) -> (acc, seps)
              (Just x, Just s, _ : _) -> (x : acc, s : seps)
              (Just x, _, _) -> (x : acc, seps)
      FP.withOption
        semi
        (go acc' seps' . Just)
        (pure (reverse acc', reverse seps'))

-------------------------------------------------------------------------------
-- Grammar

moduleP :: P Module
moduleP = do
  name <- FP.optional $ do
    _ <- tag TagModule
    n <- commit "module name" (tagText TagConId)
    expect TagWhere "'where'"
    pure n
  body <- block decl
  expect TagEOF "a declaration or end of input"
  pure (Module name body)

decl :: P Decl
decl = do
  name <- tagText TagVarId
  pats <- many apat
  r <- commit "'=' or '|'" (rhs TagEquals "'='")
  Decl name pats r <$> optionalWhere

rhs :: Tag -> Text -> P Rhs
rhs arrowTag arrowName = plain FP.<|> guarded
  where
    plain = do
      _ <- tag arrowTag
      Plain <$> commit "an expression" expr
    guarded = Guarded <$> some guardAlt
    guardAlt = do
      _ <- tag TagPipe
      g <- commit "a guard" expr
      expect arrowTag arrowName
      e <- commit "an expression" expr
      pure (g, e)

optionalWhere :: P (Maybe (Block Decl))
optionalWhere = FP.optional (tag TagWhere *> block decl)

expr :: P Exp
expr = do
  e <- lexp
  rest <- many ((,) <$> operator <*> commit "an expression" lexp)
  pure (if null rest then e else Infix e rest)

operator :: P Op
operator =
  (OpSym <$> tagText TagVarSym)
    FP.<|> (OpSym <$> tagText TagConSym)
    FP.<|> backtick
  where
    backtick = do
      _ <- tag TagBacktick
      v <- commit "an identifier" (tagText TagVarId FP.<|> tagText TagConId)
      expect TagBacktick "'`'"
      pure (OpBacktick v)

lexp :: P Exp
lexp = do
  t <- peek
  case t of
    TagBackslash -> lambda
    TagLet -> letExpr
    TagIf -> ifExpr
    TagCase -> caseExpr
    TagDo -> doExpr
    _ -> fexp
  where
    lambda = do
      _ <- tag TagBackslash
      ps <- commit "a pattern" (some apat)
      expect TagRightArrow "'->'"
      Lambda ps <$> commit "an expression" expr

    letExpr = do
      _ <- tag TagLet
      ds <- block decl
      expect TagIn "'in'"
      Let ds <$> commit "an expression" expr

    -- DoAndIfThenElse: an optional semicolon before @then@ and @else@. A
    -- virtual semicolon comes when @then@ or @else@ is at the indentation
    -- of the enclosing @do@ block.
    ifExpr = do
      _ <- tag TagIf
      c <- commit "an expression" expr
      s1 <- FP.optional semi
      expect TagThen "'then'"
      t <- commit "an expression" expr
      s2 <- FP.optional semi
      expect TagElse "'else'"
      If c s1 t s2 <$> commit "an expression" expr

    caseExpr = do
      _ <- tag TagCase
      scrut <- commit "an expression" expr
      expect TagOf "'of'"
      Case scrut <$> block alt

    doExpr = do
      _ <- tag TagDo
      Do <$> block stmt

alt :: P Alt
alt = do
  p <- pat
  r <- commit "'->' or '|'" (rhs TagRightArrow "'->'")
  Alt p r <$> optionalWhere

stmt :: P Stmt
stmt = letStmt FP.<|> bindStmt FP.<|> (ExpStmt <$> expr)
  where
    -- A @let@ statement, or a @let@ expression when @in@ follows.
    letStmt = do
      _ <- tag TagLet
      ds <- block decl
      FP.branch
        (tag TagIn)
        (ExpStmt . Let ds <$> commit "an expression" expr)
        (pure (LetStmt ds))

    bindStmt = do
      p <- pat
      _ <- tag TagLeftArrow
      BindStmt p <$> commit "an expression" expr

fexp :: P Exp
fexp = do
  f <- aexp
  args <- many aexp
  pure (if null args then f else App f args)

aexp :: P Exp
aexp =
  (Var <$> tagText TagVarId)
    FP.<|> (Con <$> tagText TagConId)
    FP.<|> (Lit <$> tagText TagLiteral)
    FP.<|> parens
    FP.<|> list
  where
    parens = do
      _ <- tag TagLParen
      FP.branch (tag TagRParen) (pure (Tuple [])) $ do
        e <- commit "an expression" expr
        es <- many (tag TagComma *> commit "an expression" expr)
        expect TagRParen "')' or ','"
        pure (if null es then Paren e else Tuple (e : es))

    list = do
      _ <- tag TagLBracket
      FP.branch (tag TagRBracket) (pure (List [])) $ do
        e <- commit "an expression" expr
        es <- many (tag TagComma *> commit "an expression" expr)
        expect TagRBracket "']' or ','"
        pure (List (e : es))

pat :: P Pat
pat = conApp FP.<|> apat
  where
    conApp = do
      c <- tagText TagConId
      args <- some apat
      pure (PCon c args)

apat :: P Pat
apat =
  (PVar <$> tagText TagVarId)
    FP.<|> ((`PCon` []) <$> tagText TagConId)
    FP.<|> (PWildcard <$ tag TagUnderscore)
    FP.<|> (PLit <$> tagText TagLiteral)
    FP.<|> parens
  where
    parens = do
      _ <- tag TagLParen
      p <- pat
      ps <- many (tag TagComma *> pat)
      _ <- tag TagRParen
      pure (if null ps then PParen p else PTuple (p : ps))
