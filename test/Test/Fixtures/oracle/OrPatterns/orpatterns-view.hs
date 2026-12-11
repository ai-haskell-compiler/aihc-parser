{- ORACLE_TEST pass -}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE ViewPatterns #-}

module OrPatternsView where

v :: [Int] -> Bool
v (null -> True; [_]) = True
v _ = False
