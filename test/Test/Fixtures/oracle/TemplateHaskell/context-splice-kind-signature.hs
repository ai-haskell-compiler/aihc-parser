{- ORACLE_TEST pass -}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE TemplateHaskell #-}

module ContextSpliceKindSignature where

f :: (Show a, $(do { x <- c; pure x }) :: k) => a -> String
f = show
