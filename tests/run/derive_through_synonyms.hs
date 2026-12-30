{-# LANGUAGE DeriveDataTypeable, DeriveTraversable #-}
import Data.Data
data Loc a = Loc Int a deriving (Eq, Show, Functor, Foldable, Traversable)
type LF a = Loc (F a)
data F a = V a | And [LF a] | Par (LF a) deriving (Eq, Show, Functor, Foldable, Traversable)
main :: IO ()
main = print (fmap (+ 1) t) >> print (sum t) >> traverse print t >> pure ()
  where
    t :: F Int
    t = And [Loc 1 (V 1), Loc 2 (Par (Loc 3 (V 2)))]
