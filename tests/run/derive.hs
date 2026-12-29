{-# LANGUAGE DeriveFunctor, DeriveFoldable, DeriveTraversable, GeneralizedNewtypeDeriving #-}
-- Deriving over type constructors.
import Data.Foldable
import Data.Traversable
import Control.Monad.Trans.State

data Tree a = Leaf | Node (Tree a) a (Tree a) deriving (Show, Functor, Foldable, Traversable)
data Rose f a = Rose a (f (Rose f a)) deriving (Functor, Foldable, Traversable)
data Mix b a = Mix { one :: a, other :: b, many :: [Maybe a], pair :: (Int, a) } | !a :*: b | None
  deriving (Show, Eq, Functor, Foldable, Traversable)
newtype Reader' r a = Reader' (r -> (a, Int)) deriving Functor
newtype Cont' r a = Cont' ((a -> r) -> r) deriving Functor
data Empty a deriving (Functor, Foldable, Traversable)
newtype Counter a = Counter (State Int a) deriving (Functor, Applicative, Monad)

tick :: Counter Int
tick = Counter (state (\n -> (n, n + 1)))
runCounter :: Counter a -> Int -> (a, Int)
runCounter (Counter m) = runState m

build :: [a] -> Tree a
build [] = Leaf
build (x : xs) = let (l, r) = splitAt (length xs `div` 2) xs in Node (build l) x (build r)

main :: IO ()
main = do
  let t = build [1 .. 7 :: Int]
  print (fmap (* 2) t)
  print (toList t, sum t, product t, maximum t, length t, elem 3 t, null t, null (Leaf :: Tree ()))
  print (traverse (\x -> if x > 0 then Just (show x) else Nothing) t)
  print (traverse (\x -> if x > 1 then Just x else Nothing) t)
  _ <- for t print
  print (fst (runCounter (mapM (\x -> tick >>= \n -> return (n, x)) t) 100))
  print (mapAccumL (\a x -> (a + x, a)) 0 t)
  let r = Rose 1 [Rose 2 [], Rose 3 [Rose 4 []]]
  print (sum r, toList (fmap negate r))
  _ <- traverse print r
  let m = Mix 'a' True [Just 'b', Nothing, Just 'c'] (5, 'd')
  print (fmap succ m, toList m, toList ('z' :*: 'y'), length (None :: Mix () ()))
  print (sequenceA (fmap (\c -> [c, succ c]) m) !! 3)
  let Reader' f = fmap show (Reader' (\x -> (x + 1, x))) in print (f 41)
  let Cont' k = fmap (+ 1) (Cont' ($ 5)) in print (k show)
