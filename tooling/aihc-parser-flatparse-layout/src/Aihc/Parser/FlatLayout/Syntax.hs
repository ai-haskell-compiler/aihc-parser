{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Parser.FlatLayout.Syntax
-- Description : Syntax tree of the flatparse layout prototype
-- License     : Unlicense
--
-- The syntax tree keeps each layout decision of the parser: the kind of each
-- block and of each semicolon in an @if@ expression. Thus 'layoutTokens' can
-- give the token stream with the virtual layout tokens again. A flatparse
-- parser cannot record a token trace while it parses, because a trace does
-- not go back when the parser backtracks. This module rebuilds the trace from
-- the syntax tree after the parse.
module Aihc.Parser.FlatLayout.Syntax
  ( Module (..),
    Block (..),
    BlockKind (..),
    Sep (..),
    Decl (..),
    Rhs (..),
    Alt (..),
    Stmt (..),
    Exp (..),
    Op (..),
    Pat (..),
    LayoutToken (..),
    layoutTokens,
    renderExplicit,
    eraseLayoutKinds,
  )
where

import Data.List (intercalate)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)

data Module = Module (Maybe Text) (Block Decl)
  deriving (Eq, Show, Generic)

-- | The kind of a block: with explicit braces from the source, or with
-- virtual braces from the layout rule.
data BlockKind = Explicit | Implicit
  deriving (Eq, Show, Generic)

-- | A block: its kind, its items, and the separator before each item after
-- the first. A block in layout can also have semicolons from the source.
data Block a = Block BlockKind [a] [Sep]
  deriving (Eq, Show, Generic)

-- | A semicolon from the source or a virtual semicolon.
data Sep = SepExplicit | SepVirtual
  deriving (Eq, Show, Generic)

data Decl = Decl Text [Pat] Rhs (Maybe (Block Decl))
  deriving (Eq, Show, Generic)

data Rhs
  = Plain Exp
  | Guarded [(Exp, Exp)]
  deriving (Eq, Show, Generic)

data Alt = Alt Pat Rhs (Maybe (Block Decl))
  deriving (Eq, Show, Generic)

data Stmt
  = BindStmt Pat Exp
  | LetStmt (Block Decl)
  | ExpStmt Exp
  deriving (Eq, Show, Generic)

data Exp
  = Var Text
  | Con Text
  | Lit Text
  | App Exp [Exp]
  | Infix Exp [(Op, Exp)]
  | Lambda [Pat] Exp
  | Let (Block Decl) Exp
  | If Exp (Maybe Sep) Exp (Maybe Sep) Exp
  | Case Exp (Block Alt)
  | Do (Block Stmt)
  | Paren Exp
  | Tuple [Exp]
  | List [Exp]
  deriving (Eq, Show, Generic)

data Op
  = OpSym Text
  | OpBacktick Text
  deriving (Eq, Show, Generic)

data Pat
  = PVar Text
  | PCon Text [Pat]
  | PWildcard
  | PLit Text
  | PParen Pat
  | PTuple [Pat]
  deriving (Eq, Show, Generic)

-- | A token of the layout-resolved stream.
data LayoutToken
  = -- | A token from the source, with its text.
    RealToken Text
  | -- | A virtual @{@, @;@, or @}@ from the layout rule.
    VirtualToken Text
  deriving (Eq, Show, Generic)

-- | The token stream of a module, with the virtual layout tokens.
layoutTokens :: Module -> [LayoutToken]
layoutTokens (Module name body) =
  maybe [] (\n -> map RealToken ["module", n, "where"]) name <> block decl body

-- | Show a module with explicit braces and semicolons only. The result does
-- not use the layout rule.
renderExplicit :: Module -> Text
renderExplicit = T.unwords . map tokText . layoutTokens
  where
    tokText (RealToken t) = t
    tokText (VirtualToken t) = t

-- | Make all blocks and separators explicit. A module and the result of
-- parsing its 'renderExplicit' text have the same erased syntax tree.
eraseLayoutKinds :: Module -> Module
eraseLayoutKinds (Module name body) = Module name (eBlock eDecl body)
  where
    eBlock f (Block _ xs seps) = Block Explicit (map f xs) (map (const SepExplicit) seps)
    eDecl (Decl n ps rhs wh) = Decl n ps (eRhs rhs) (fmap (eBlock eDecl) wh)
    eRhs (Plain e) = Plain (eExp e)
    eRhs (Guarded gs) = Guarded [(eExp g, eExp e) | (g, e) <- gs]
    eAlt (Alt p rhs wh) = Alt p (eRhs rhs) (fmap (eBlock eDecl) wh)
    eStmt (BindStmt p e) = BindStmt p (eExp e)
    eStmt (LetStmt ds) = LetStmt (eBlock eDecl ds)
    eStmt (ExpStmt e) = ExpStmt (eExp e)
    eSep = fmap (const SepExplicit)
    eExp ex =
      case ex of
        App f xs -> App (eExp f) (map eExp xs)
        Infix e rest -> Infix (eExp e) [(o, eExp x) | (o, x) <- rest]
        Lambda ps e -> Lambda ps (eExp e)
        Let ds e -> Let (eBlock eDecl ds) (eExp e)
        If c s1 t s2 e -> If (eExp c) (eSep s1) (eExp t) (eSep s2) (eExp e)
        Case e alts -> Case (eExp e) (eBlock eAlt alts)
        Do stmts -> Do (eBlock eStmt stmts)
        Paren e -> Paren (eExp e)
        Tuple es -> Tuple (map eExp es)
        List es -> List (map eExp es)
        _ -> ex

real :: [Text] -> [LayoutToken]
real = map RealToken

block :: (a -> [LayoutToken]) -> Block a -> [LayoutToken]
block f (Block kind items seps) =
  [open] <> interleave (map f items) seps <> [close]
  where
    (open, close) =
      case kind of
        Explicit -> (RealToken "{", RealToken "}")
        Implicit -> (VirtualToken "{", VirtualToken "}")
    interleave (x : xs) ss = x <> concat (zipWith (\s y -> sep (Just s) <> y) ss xs)
    interleave [] _ = []

sep :: Maybe Sep -> [LayoutToken]
sep Nothing = []
sep (Just SepExplicit) = [RealToken ";"]
sep (Just SepVirtual) = [VirtualToken ";"]

decl :: Decl -> [LayoutToken]
decl (Decl name pats rhs wh) = real [name] <> concatMap pat pats <> rhsTokens "=" rhs <> whereTokens wh

whereTokens :: Maybe (Block Decl) -> [LayoutToken]
whereTokens = maybe [] (\ds -> real ["where"] <> block decl ds)

rhsTokens :: Text -> Rhs -> [LayoutToken]
rhsTokens arrow rhs =
  case rhs of
    Plain e -> real [arrow] <> expr e
    Guarded gs -> concat [real ["|"] <> expr g <> real [arrow] <> expr e | (g, e) <- gs]

alt :: Alt -> [LayoutToken]
alt (Alt p rhs wh) = pat p <> rhsTokens "->" rhs <> whereTokens wh

stmt :: Stmt -> [LayoutToken]
stmt s =
  case s of
    BindStmt p e -> pat p <> real ["<-"] <> expr e
    LetStmt ds -> real ["let"] <> block decl ds
    ExpStmt e -> expr e

expr :: Exp -> [LayoutToken]
expr ex =
  case ex of
    Var v -> real [v]
    Con c -> real [c]
    Lit l -> real [l]
    App f xs -> expr f <> concatMap expr xs
    Infix e rest -> expr e <> concat [op o <> expr x | (o, x) <- rest]
    Lambda ps e -> real ["\\"] <> concatMap pat ps <> real ["->"] <> expr e
    Let ds e -> real ["let"] <> block decl ds <> real ["in"] <> expr e
    If c s1 t s2 e -> real ["if"] <> expr c <> sep s1 <> real ["then"] <> expr t <> sep s2 <> real ["else"] <> expr e
    Case e alts -> real ["case"] <> expr e <> real ["of"] <> block alt alts
    Do stmts -> real ["do"] <> block stmt stmts
    Paren e -> real ["("] <> expr e <> real [")"]
    Tuple es -> real ["("] <> intercalate (real [","]) (map expr es) <> real [")"]
    List es -> real ["["] <> intercalate (real [","]) (map expr es) <> real ["]"]

op :: Op -> [LayoutToken]
op (OpSym s) = real [s]
op (OpBacktick v) = real ["`", v, "`"]

pat :: Pat -> [LayoutToken]
pat p =
  case p of
    PVar v -> real [v]
    PCon c ps -> real [c] <> concatMap pat ps
    PWildcard -> real ["_"]
    PLit l -> real [l]
    PParen q -> real ["("] <> pat q <> real [")"]
    PTuple ps -> real ["("] <> intercalate (real [","]) (map pat ps) <> real [")"]
