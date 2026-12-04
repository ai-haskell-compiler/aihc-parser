{- ORACLE_TEST pass -}
{-# LANGUAGE TypeFamilies, GADTs #-}
module NewtypeInstanceGADTInClassInstance where

class C a where
  data D a

instance C Int where
  newtype D Int where
    MkD :: { unD :: Int } -> D Int
