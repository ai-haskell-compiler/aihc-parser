{- ORACLE_TEST pass -}
{-# LANGUAGE OrPatterns #-}

module OrPatternsLambda where

h :: Either () () -> Int
h = \(Left (); Right ()) -> 1
