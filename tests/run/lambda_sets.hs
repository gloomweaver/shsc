-- Functions that get copies for the functions they are given.
module Main where
import Data.Char
data T = Leaf | Node T Int T
mapT :: (Int -> Int) -> T -> T
mapT _ Leaf = Leaf
mapT f (Node l x r) = Node (mapT f l) (f x) (mapT f r)
foldT :: (b -> Int -> b -> b) -> b -> T -> b
foldT _ z Leaf = z
foldT f z (Node l x r) = f (foldT f z l) x (foldT f z r)
build :: Int -> Int -> T
build lo hi | lo > hi = Leaf
            | otherwise = let m = (lo + hi) `div` 2 in Node (build lo (m - 1)) m (build (m + 1) hi)
iter :: (a -> a) -> Int -> a -> a
iter f 0 x = x
iter f n x = iter f (n - 1) (f x)
until' :: (a -> Bool) -> (a -> a) -> a -> a
until' p f x | p x = x
             | otherwise = until' p f (f x)
both :: (Int -> Int) -> (Int -> Int) -> T -> T
both f g t = mapT (\x -> f (g x)) (mapT g t)
main :: IO ()
main = do
  let t = build 1 200000
      k = length (show (foldT (\a x b -> a + x + b) 0 t))
  print k
  print (foldT (\a x b -> a + x * k + b) 0 (mapT (+ k) t))
  print (foldT (\a x b -> a + x + b) 0 (iter (mapT (\x -> x * k `mod` 1000)) 20 t))
  print (until' (> 10000000 * k) (\x -> x + k) 1)
  print (foldT (\a x b -> max a (max x b)) 0 (both (subtract k) (+ 3) t))
