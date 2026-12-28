{- ORACLE_TEST pass -}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE TypeAbstractions #-}

module CaseAlternativeTypeArguments where

import GHC.TypeLits

data Tagged (s :: Symbol) a = Tagged a

f :: Tagged "text" a -> a
f t = case t of
  Tagged @"text" @b x -> (x :: b)
