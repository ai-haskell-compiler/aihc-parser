{- ORACLE_TEST pass -}
{-# LANGUAGE DataKinds, DefaultSignatures, DerivingVia, ExistentialQuantification, FlexibleContexts, FlexibleInstances, GADTs, ImplicitParams, KindSignatures, LinearTypes, PatternSynonyms, QuantifiedConstraints, RankNTypes, RoleAnnotations, StandaloneDeriving, TypeApplications, TypeFamilies, TypeOperators #-}
module DotAndBangOperators where

newtype (f . g) a = Compose (f (g a))
type role (.) representational nominal nominal

type a ! b = Either a b
type T = a . b . c ! d + e
type P = '[a '. b, a '! b]
type Q = (a . b, [a ! b], (a . b :: k ! l))

type family a .: b where
  a .: b = a . b

type family (f .+ g) x where
  (f .+ g) x = f (g . x)

type instance a ! b = a
type instance (f . g) x = f (g x)
type instance F (a . b) = a

f0 :: a . b
f1 :: a.b
f2 :: a . b -> c ! d
f3 :: a!b
f4 :: forall a. a . b
f5 :: forall a b . a . b => a ! b
f6 :: forall (a :: k . l). a
f7 :: (a . b, C (a ! b)) => (forall a. a . b) -> c
f8 :: (forall a. a ! b) => c
f9 :: (a . b) => (a ! b) => c
f10 :: (a, b) . c => d
f11 :: (?x :: a . b) => c %1 -> d . e

data R = R {r1 :: a . b, r2 :: !a, r3 :: !(a ! b), r4 :: a ! b}
data C1 = C1 (f . g) !(f ! g) !a
data C2 = forall a. a . b => C2 !a
data C3 = !a :+ !(b . c)
data G where
  G1 :: a . b -> !c -> G
  G2 :: !(a ! b) -> a ! b -> G

class C a where
  m :: a ! b
  default m :: a . b

instance C (a . b)
instance a . b
deriving instance C (a ! b)
newtype N = N Int deriving C via a . b

pattern Pat :: a . b => c ! d

g = h @(a . b) @(a ! b) (x :: a . b)
