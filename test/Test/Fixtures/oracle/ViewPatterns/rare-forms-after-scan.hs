{- ORACLE_TEST pass -}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE ViewPatterns #-}

module RareFormsAfterScan where

import Data.Kind (Type)

infixr 5 :+:

-- The arrow of the view pattern comes after a comma and other arrows.
viewIf :: Bool -> Bool -> Int -> Int
viewIf a b ((if | a, b -> (+ 1) | otherwise -> id) -> x) = x

viewCase :: Int -> Int
viewCase ((\y -> case y of { 0 -> (1, y); _ -> (y, 0) }) -> (p, _)) = p

nested :: (((Int, Int), Int), Int) -> Int
nested ((fst -> a, b), c) = a + b + c

-- The name of an as-pattern can be an operator.
operatorAs :: Maybe Int -> Maybe Int
operatorAs (<+>)@(Just _) = (<+>)
operatorAs whole@Nothing = whole

spacedAs :: [Int] -> [Int]
spacedAs xs@(_ : ys@(_ : _)) = xs ++ ys
spacedAs (x) = x

class Eq a => WithoutParens a

data Kinded (a :: Type) (b :: Type -> Type) = Kinded a (b a) | a `Tick` (b a)

data a :+: b
  = a :+: b
  | (Maybe a) :*: [b]
  | (:-:) a b
  | Fields {left :: a, right :: Either a b}
  | Function (a -> b)


class (Eq a, Show a) => Both a where
  both :: (Ord a) => a -> a

class Single a

instance (Single a) => Single [a]

instance Single (a -> b)
