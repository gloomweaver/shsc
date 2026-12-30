{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Main where

import Data.Kind

data Dict c where Dict :: (c) => Dict c

class HasDict c e | e -> c where evidence :: e -> Dict c

instance HasDict a (Dict a) where evidence = id

infixl 1 \\

(\\) :: (HasDict c e) => ((c) => r) -> e -> r
r \\ e = case evidence e of Dict -> r

type family AU (r :: Type) :: Constraint

type family Mp (g :: Type) (r :: Type) :: Type

um :: forall (g :: Type) r. Dict (AU (Mp g r) ~ AU r)
um = undefined

need :: forall r. (AU r) => Int
need = 3

newtype a :- b = Sub ((a) => Dict b)

instance (a) => HasDict b (a :- b) where evidence (Sub x) = x

type family IsAll (r :: Type) :: Constraint

mf :: forall g r. IsAll r :- IsAll (Mp g r)
mf = undefined

class Fo r where fo :: r -> Int

mg :: forall g r. Fo r :- Fo (Mp g r)
mg = undefined

need2 :: forall r. (AU r, Fo r) => Int
need2 = 3

g1, g2, g3 :: forall (g :: Type) r. (Fo r, AU r) => Int
g1 = need2 @(Mp g r) \\ mg @g @r \\ um @g @r
g2 = need2 @(Mp g r) \\ um @g @r \\ mg @g @r
g3 = need @(Mp g r) \\ mg @g @r \\ um @g @r

main :: IO ()
main = print 1
