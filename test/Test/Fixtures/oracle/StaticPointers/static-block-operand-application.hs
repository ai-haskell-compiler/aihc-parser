{- ORACLE_TEST pass -}
{-# LANGUAGE StaticPointers #-}
module StaticBlockOperandApplication where

ref1 = static do
    inc
  1
ref2 = static do { inc } 1
ref3 = static case inc of
    f -> f
  1
ref4 = (static do inc) 1

{-# RULES
"static/app" forall x. static do
    x
  [] = x
#-}
