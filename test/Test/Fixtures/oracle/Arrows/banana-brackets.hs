{- ORACLE_TEST pass -}
{-# LANGUAGE Arrows #-}
module M where

f = proc x -> (| untilA (increment -< x + y) (within 0.5 -< x) |)
