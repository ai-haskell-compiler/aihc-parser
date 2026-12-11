{- ORACLE_TEST pass -}
{-# LANGUAGE Arrows #-}
module M where

noArgs = proc x -> (| op |)

nested = proc x -> (| op (| inner (f -< x) |) (g -< x) |)

applied = proc x -> (| op (f -< x) |) x

qualified = proc x -> (| M.op (do y <- f -< x; g -< y) |)

infixArg = proc x -> (| op ((f -< x) <+> (g -< x)) |) <+> (h -< x)

doStmt = proc x -> do
  y <- (| op (f -< x) |)
  (| op (g -< y) |)

recordOp = proc x -> (| C {} (f -< x) |)
