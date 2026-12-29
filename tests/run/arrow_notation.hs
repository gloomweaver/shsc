{-# LANGUAGE Arrows #-}

module Main where

import Control.Arrow
import qualified Control.Category as C

-- Counts what it does.
newtype Step a b = Step {runStep :: a -> (Int, b)}

instance C.Category Step where
  id = Step (\a -> (0, a))
  Step g . Step f = Step (\a -> let (m, b) = f a; (n, c) = g b in (m + n, c))

instance Arrow Step where
  arr f = Step (\a -> (0, f a))
  first (Step f) = Step (\(a, c) -> let (n, b) = f a in (n, (b, c)))

instance ArrowChoice Step where
  left (Step f) = Step (either (\a -> let (n, b) = f a in (n, Left b)) (\c -> (0, Right c)))

instance ArrowApply Step where app = Step (\(Step f, a) -> f a)

step :: (a -> b) -> Step a b
step f = Step (\a -> (1, f a))

sums :: Step (Int, Int) Int
sums = proc (x, y) -> do
  a <- step (+ 1) -< x * 2
  let b = a + y
      c = b * b
  step id -< ()
  (d, _) <- step (\n -> (n, 'x')) -< c - x
  returnA -< a + b + c + d

choice :: Step (Maybe Int, Int) String
choice = proc (m, n) -> case m of
  Just k
    | k > lim -> step show -< k + n
    | even k, let h = k `div` 2 -> do
        r <- step (* 2) -< h
        returnA -< "even " ++ show (r, n)
    where
      lim = 10
  Just x -> if x == n then step id -< "same" else returnA -< "other"
  Nothing -> step (const "none") -< ()

apply :: Step (Int, Int) Int
apply = proc (a, b) -> do
  f <- step (+) -< a
  step f -<< b

counter :: (ArrowLoop a) => a Int [Int]
counter = proc n -> do
  rec let out = take n (1 : next)
      next <- arr (map (* 2)) -< out
  returnA -< out

main :: IO ()
main = do
  print (runStep sums (3, 4))
  mapM_ (print . runStep choice) [(Just 12, 1), (Just 4, 1), (Just 3, 3), (Just 3, 4), (Nothing, 0)]
  print (runStep apply (3, 4))
  print (counter 6)
  print (runKleisli (proc x -> (returnA -< x + 1) <+> (Kleisli replicate' -< x) <+> (if x > 3 then returnA -< 0 else zeroArrow -< ())) (4 :: Int))
  where
    replicate' n = replicate 2 (n * 10)
