{- ORACLE_TEST pass -}
{-# LANGUAGE OrPatterns #-}

module OrPatternsNewLine where

f :: Maybe (Maybe Int) -> Int
f x = case x of
  (Just (Just 1)
  Nothing
  Just (Just 2)) -> 1
  _ -> 2

g :: Int -> Int
g x = case x of
  (1
  2) -> 1
  _ -> 2
