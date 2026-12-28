{- ORACLE_TEST pass -}
{-# LANGUAGE TypeFamilies #-}

module AssociatedTypeDefaultConstructorArgument where

-- The parser of GHC accepts these defaults. GHC rejects them after the
-- parser (GHC-41522).
class C a where
  type T a
  type T F = n
  type T [a] = n

class D where type U F = n
