{- ORACLE_TEST pass -}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE TypeOperators #-}

module ContextParenthesizedHead where

import Data.Kind (Constraint, Type)

f :: (Show) a => a -> String
f = show

g :: (Show :: Type -> Constraint) a => a -> String
g = show

h :: ((Show)) a => a -> String
h = show

class (Eq) a => C a

instance (C) a => C [a]

instance ((Show :: Type -> Constraint) a, (C) a) => C (Maybe a)
