{- ORACLE_TEST pass -}
{-# LANGUAGE BlockArguments, LambdaCase, RecursiveDo, TypeApplications #-}
module BlockAsFunction where

a x y = do { x } y

b x y z =
  case x of { Just f -> f; Nothing -> id } do
    y

c x y = \case { Just f -> f; Nothing -> id } x y

d x y = id $ mdo { x } y do { x }

e x = \case { _ -> show } @Int x

f x y =
  do x
 y

g x y = - do { x } y
