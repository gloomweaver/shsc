{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE StandaloneDeriving #-}

import Data.Kind (Type)

-- | Patterns that take a polymorphic argument apart.
newtype W b a = W (b -> (b, a))

data P a b = P a b | N

run :: Int -> (forall b. (Monoid b) => W b a) -> a
run _ (W f) = snd (f "x")

both :: (forall a. (Num a) => P a a) -> (Int, Double)
both (P x _) = (x, 1)
both N = (0, 0)

both2 :: (forall a. (Num a) => P a a) -> (Int, Double)
both2 q@(P x _) = (x, case q of P y _ -> y; N -> 0)
both2 _ = (0, 0)

-- | Parameters that only the kind shows.
data Info :: Type -> Type where
  Info :: Int -> x -> Info x
  More :: [y] -> Info y
  deriving (Show, Eq, Ord, Functor, Foldable, Traversable)

data Pair c :: Type -> Type where
  Pair :: c -> d -> Pair c d
  deriving (Show, Functor)

newtype Many a = Many [a] deriving (Show)

type Ints = Many Int

deriving instance Eq Ints

deriving instance Ord Ints

data Eql b a = (b ~ a) => Hit a | (b ~ Int) => Num b | Miss

eql :: Eql Int a -> a -> a
eql (Hit x) _ = x + 1
eql (Num _) y = y
eql Miss y = y

main :: IO ()
main = do
  print (run 1 (W (\b -> (b <> mempty, 'c'))))
  print (both (P 3 4), both N, both2 (P 5 4))
  print (fmap (+ 1) (Info 1 2), sum (More [1, 2, 3]), fmap not (Pair 'a' True))
  mapM_ print (traverse (\x -> [x, x * 10]) (More [1, 2]))
  print (Many [1 :: Int] < Many [2], Many [1 :: Int] == Many [1])
  print (eql (Hit 4) 0, eql Miss 'x', eql (Num 3) 'y')
