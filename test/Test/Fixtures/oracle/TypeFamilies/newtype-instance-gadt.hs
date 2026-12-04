{- ORACLE_TEST pass -}
{-# LANGUAGE TypeFamilies, GADTs #-}
module NewtypeInstanceGADT where

data family F a
newtype instance F Int where
  MkF :: Int -> F Int
  deriving Show
