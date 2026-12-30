{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Main where

import Data.Kind

data A

data B

class JoinK k l m | k l -> m where joinK :: ((Con k p, Con l p) => r) -> ((Con m p) => r)

type family Con k (p :: Type) :: Constraint where
  Con A p = Show p
  Con B p = (Show p, Eq p)

instance (k ~ A) => JoinK A A k where joinK r = r

instance (k ~ B) => JoinK A B k where joinK r = r

instance (k ~ B) => JoinK B B k where joinK r = r

class App xs ys ks | xs ys -> ks where app :: xs -> ys -> ks -> ()

instance {-# INCOHERENT #-} (xs ~ zs) => App xs () zs where app _ _ _ = ()

instance (ys ~ zs) => App () ys zs where app _ _ _ = ()

instance (App xs ys ks) => App (x, xs) ys (x, ks) where app _ _ _ = ()

newtype O k is s t = O ((Con k Int) => is -> s -> t)

(%) :: (JoinK k l m, App is js ks) => O k is s t -> O l js s t -> O m ks s t
_ % _ = undefined

just :: O B () (Maybe a) (Maybe a)
just = undefined

infixl 9 %, %?

(%?) :: (App is js ks, JoinK k B k', JoinK k' l m) => O k is (Maybe s) (Maybe s) -> O l js (Maybe s) (Maybe s) -> O m ks (Maybe s) (Maybe s)
o1 %? o2 = o1 % just % o2

main :: IO ()
main = print 1
