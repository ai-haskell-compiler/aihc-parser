{- ORACLE_TEST pass -}
{-# LANGUAGE OrPatterns #-}

module OrPatternsFunArg where

f :: Int -> Bool
f (1; 2) = True
f _ = False
