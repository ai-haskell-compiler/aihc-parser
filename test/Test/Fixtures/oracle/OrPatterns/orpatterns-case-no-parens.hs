{- ORACLE_TEST pass -}
{-# LANGUAGE Arrows #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OrPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE ViewPatterns #-}

module OrPatternsCaseNoParens where

data T = A | B | C Int | D T T

f :: T -> Int
f x = case x of
  A; B -> 1
  C 1
  C 2 | even 2 -> 2
      | otherwise -> 3
  D (A; B) _; (D C {} A)
    -> 4
  (g -> 1); (C 3 :: T); D y@A !_ -> 5
  _ -> 6

g :: T -> Int
g = \case { A; B -> 1; C _ -> 2; ; D _ _ -> 3 }

h :: [Int] -> Int
h x = (case x of 1 : _; [] -> 1; _ -> -1)

i = proc x -> case x of
  A; B -> returnA -< 1
  _ -> returnA -< 2
