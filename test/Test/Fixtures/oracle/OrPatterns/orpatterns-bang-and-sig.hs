{- ORACLE_TEST pass -}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OrPatterns #-}

module OrPatternsBangAndSig where

p :: Int -> Bool
p (!0; (1 :: Int)) = True
p _ = False
