{- ORACLE_TEST pass -}
{-# LANGUAGE OrPatterns #-}

module OrPatternsCase where

g :: Maybe Int -> Int
g m = case m of
  (Nothing; Just 0) -> 0
  Just n -> n
