{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE ViewPatterns #-}

module Main where

import Data.Kind
import GHC.TypeLits

newtype Row a = R [a]

type family (r :: Row k) .! (t :: Symbol) :: k where
  'R (x ': xs) .! l = x

type family Extend (l :: Symbol) (a :: k) (r :: Row k) :: Row k where
  Extend l a ('R xs) = 'R (a ': xs)

data Dict c where Dict :: (c) => Dict c

class HasDict c e | e -> c where evidence :: e -> Dict c

instance HasDict a (Dict a) where evidence = id

infixl 1 \\

(\\) :: (HasDict c e) => ((c) => r) -> e -> r
r \\ e = case evidence e of Dict -> r

data Label (l :: Symbol) = Label

data Var (r :: Row Type) = V

mk :: forall l r. Label l -> r .! l -> Var r
mk _ _ = V

has :: forall l t r. Dict ((Extend l t r .! l) ~ t)
has = undefined

f1, f2 :: forall f l t r. (Functor f) => Label l -> f t -> f (Var (Extend l t r))
f1 l fx = mk l <$> fx \\ has @l @t @r
f2 l fx = fmap (mk l) fx \\ has @l @t @r

main :: IO ()
main = print 1
