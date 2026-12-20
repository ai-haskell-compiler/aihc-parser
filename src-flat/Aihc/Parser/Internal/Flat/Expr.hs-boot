module Aihc.Parser.Internal.Flat.Expr where

import Aihc.Parser.Internal.Flat.Monad (P)
import Aihc.Parser.Syntax (Expr)

exprParser :: P Expr

atomExprParser :: P Expr
