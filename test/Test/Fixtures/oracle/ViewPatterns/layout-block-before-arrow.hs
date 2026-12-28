{- ORACLE_TEST pass -}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ViewPatterns #-}

module LayoutBlockBeforeArrow where

f (z, (let y = 2 in (
  y)) -> _) = 1

g (z, [d|
         x | let z = 2 = (a,
          b,
          c) |] -> _) = 1
