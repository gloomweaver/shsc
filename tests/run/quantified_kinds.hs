{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}

module Main where

import Data.Kind

data Dict a where Dict :: (a) => Dict a

newtype a :- b = Sub ((a) => Dict b)

class (forall a. p a) => Forall (p :: k -> Constraint)

instance (forall a. p a) => Forall (p :: k -> Constraint)

inst :: forall p a. Forall p :- p a
inst = Sub Dict

class (p (f a)) => ComposeC (p :: k2 -> Constraint) (f :: k1 -> k2) (a :: k1)

instance (p (f a)) => ComposeC p f a

class (Forall (ComposeC p f)) => ForallF (p :: k2 -> Constraint) (f :: k1 -> k2)

instance (Forall (ComposeC p f)) => ForallF p f

instF :: forall p f a. ForallF p f :- p (f a)
instF = Sub $
  case inst :: Forall (ComposeC p f) :- ComposeC p f a of
    Sub Dict -> Dict

class (p (t a b)) => R (p :: k3 -> Constraint) (t :: k1 -> k2 -> k3) (a :: k1) (b :: k2)

instance (p (t a b)) => R p t a b

class (Forall (R p t a)) => Q (p :: k3 -> Constraint) (t :: k1 -> k2 -> k3) (a :: k1)

instance (Forall (R p t a)) => Q p t a

class (Forall (Q p t)) => ForallT (p :: k4 -> Constraint) (t :: (k1 -> k2) -> k3 -> k4)

instance (Forall (Q p t)) => ForallT p t

instT :: forall k1 k2 k3 k4 (p :: k4 -> Constraint) (t :: (k1 -> k2) -> k3 -> k4) (f :: k1 -> k2) (a :: k3). ForallT p t :- p (t f a)
instT = Sub $
  case inst :: Forall (Q p t) :- Q p t f of
    Sub Dict ->
      case inst :: Forall (R p t f) :- R p t f a of
        Sub Dict -> Dict

type family ForallV :: k -> Constraint

type instance ForallV = ForallV_

class (ForallV' p) => ForallV_ (p :: k)

instance (ForallV' p) => ForallV_ p

class InstV (p :: k) c | k c -> p where
  type ForallV' (p :: k) :: Constraint
  instV :: ForallV p :- c

instance (p ~ c) => InstV (p :: Constraint) c where
  type ForallV' (p :: Constraint) = p
  instV = Sub Dict

instance (p a ~ c) => InstV (p :: k -> Constraint) c where
  type ForallV' (p :: k -> Constraint) = Forall p
  instV = Sub $ case inst :: Forall p :- c of
    Sub Dict -> Dict

-- What the class says for an argument of either kind.
class Always a where
  always :: a -> Int

instance Always a where
  always _ = 3

whole :: Dict (ForallV (Show Int)) -> String
whole d = case instV :: ForallV (Show Int) :- Show Int of
  Sub e -> case d of
    Dict -> case e of
      Dict -> show (5 :: Int)

part :: Dict (ForallV Always) -> Int
part d = case instV :: ForallV Always :- Always Bool of
  Sub e -> case d of
    Dict -> case e of
      Dict -> always True

-- The result type of a comprehension comes from outside of it.
data T a where TI :: T Int

newtype G t = G {getG :: forall b. (forall a. t a -> b) -> b}

data S t f = forall a. S (t a) (f a)

readAll :: forall f. (forall x r. T x -> ((Read (f x)) => r) -> r) -> [G T] -> String -> [S T f]
readAll has l s = concat [getG w (\tag -> [S tag v | (v, _) <- has tag (readsPrec 1 s)]) | w <- l]

one :: S T Maybe -> String
one (S TI m) = show m

main :: IO ()
main = do
  putStrLn (whole Dict)
  print (part Dict)
  putStrLn (concatMap one (readAll @Maybe (\TI k -> k) [G (\k -> k TI)] "Just 3 z"))
