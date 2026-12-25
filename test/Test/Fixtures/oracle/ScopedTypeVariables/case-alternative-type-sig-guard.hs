{- ORACLE_TEST pass -}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
module CaseAlternativeTypeSigGuard where

f = \case
  Just x :: Maybe Int
    | x > 0 -> x
  _ -> 0
