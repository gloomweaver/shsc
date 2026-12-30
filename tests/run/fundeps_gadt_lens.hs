{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Main where

import Data.Kind

data HL (l :: [Type]) where Nil :: HL '[]; (:>) :: a -> HL as -> HL (a ': as)

infixr 5 :>

lens :: (s -> (c, a)) -> ((c, b) -> t) -> (s -> a, s -> b -> t)
lens g p = (snd . g, \s b -> p (fst (g s), b))

class Ix as bs a b | as -> a, bs -> b, as b -> bs, bs a -> as where pt :: (HL as -> a, HL as -> b -> HL bs)

instance (as ~ (a ': as'), bs ~ (b ': as')) => Ix as bs a b where
  pt = lens (\(x :> xs) -> (xs, x)) (\(xs, x') -> x' :> xs)

q :: (HL (a ': as) -> a, HL (a ': as) -> b -> HL (b ': as))
q = lens (\(x :> xs) -> (xs, x)) (\(xs, x') -> x' :> xs)

main :: IO ()
main = print (fst q ('x' :> Nil))
