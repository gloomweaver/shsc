{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE ViewPatterns #-}

module Main where

import Data.Kind

newtype Row a = R [a]

data Rec (r :: Row Type) = Rec

class Un a

instance Un a

type family (l :: Row k) .+ (r :: Row k) :: Row k where
  'R a .+ 'R b = 'R (a ++ b)

type family (l :: [k]) ++ (r :: [k]) :: [k] where
  '[] ++ b = b
  (a ': as) ++ b = a ': (as ++ b)

type family Sub (a :: Row k) (b :: Row k) :: Constraint where
  Sub ('R '[]) b = ()

type family (a :: Row k) .- (b :: Row k) :: Row k where
  a .- 'R '[] = a

class Fo (r :: Row k) (c :: k -> Constraint)

type Dis l r = (Fo l Un, Fo r Un, Sub l (l .+ r), Sub r (l .+ r), ((l .+ r) .- l) ~ r, ((l .+ r) .- r) ~ l)

(.+) :: forall l r. (Fo l Un) => Rec l -> Rec r -> Rec (l .+ r)
_ .+ _ = Rec

pattern (:+) :: forall l r. (Dis l r) => Rec l -> Rec r -> Rec (l .+ r)
pattern l :+ r <- (sp @l @r -> (l, r))
  where
    (:+) l r = l .+ r

sp :: forall l r. Rec (l .+ r) -> (Rec l, Rec r)
sp _ = (Rec, Rec)

mf :: forall u v r f. (Functor f, Dis u r, Dis v r) => (Rec u -> f (Rec v)) -> Rec (u .+ r) -> f (Rec (v .+ r))
mf f (u :+ r) = (.+ r) <$> f u

main :: IO ()
main = print 1
