{- ORACLE_TEST pass -}
{-# LANGUAGE TypeData #-}
module Existential where

type data Subst = forall k. k :\ k | forall k. Within k
