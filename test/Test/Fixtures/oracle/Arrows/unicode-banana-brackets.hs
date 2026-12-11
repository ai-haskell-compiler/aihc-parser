{- ORACLE_TEST pass -}
{-# LANGUAGE Arrows #-}
{-# LANGUAGE UnicodeSyntax #-}
module M where

f = proc x → ⦇ untilA (increment ⤙ x) (within 0.5 ⤙ x) ⦈
