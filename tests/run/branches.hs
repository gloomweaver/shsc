{-# LANGUAGE RankNTypes #-}
-- Bindings that only some branches use, and functions with types between their parameters.
module Main where

import Control.Exception
import Control.Monad.Trans.State.Strict

data Shape = Dot | Line Int | Box Int Int | Many [Shape]

-- `side` in two of four branches, `failed` in none that runs.
area :: Int -> Shape -> Int
area k s =
  let side = k * 2 + 1
      failed = error ("no area for " ++ show k) :: Int
      pair = (side, k)
   in case s of
        Dot -> 0
        Line n | n < 0 -> failed
               | otherwise -> n
        Box a b -> a * side + b * fst pair
        Many l -> sum (map (area side) l) + snd pair

-- Must stay outside of the function, or it is computed each time.
table :: Int -> Int -> Int
table n = let t = sum [1 .. n] in \i -> if i > 0 then t + i else 0

-- A binding used in a loop and after it.
loop :: Int -> [Int] -> (Int, Int)
loop n l =
  let big = n * n
      go acc [] = acc
      go acc (x : r) = if x > big then go (acc + big) r else go (acc + x) r
   in case l of
        [] -> (0, 0)
        _ -> (go 0 l, big)

newtype P a = P {runP :: forall r. [Int] -> (a -> [Int] -> r) -> (String -> r) -> r}

instance Functor P where fmap f (P p) = P (\s ok no -> p s (ok . f) no)
instance Applicative P where
  pure x = P (\s ok _ -> ok x s)
  P f <*> P p = P (\s ok no -> f s (\g s' -> p s' (ok . g) no) no)
instance Monad P where P p >>= k = P (\s ok no -> p s (\a s' -> runP (k a) s' ok no) no)

item :: P Int
item = P (\s ok no -> case s of [] -> no "end"; x : r -> ok x r)

orElse :: P a -> P a -> P a
orElse (P a) (P b) = P (\s ok no -> a s ok (\_ -> b s ok no))

many' :: P a -> P [a]
many' p = ((:) <$> p <*> many' p) `orElse` pure []

group :: P [Int]
group = do
  n <- item
  if n < 0 then P (\_ _ no -> no ("negative " ++ show n)) else mapM (const item) [1 .. n]

counted :: StateT Int P [Int]
counted = do
  n <- get
  g <- StateT (\s -> fmap (\x -> (x, s)) group)
  put (n + length g)
  pure (n : g)

parse :: P a -> [Int] -> Either String a
parse p s = runP p s (\a _ -> Right a) Left

main :: IO ()
main = do
  print (map (area 3) [Dot, Line 4, Box 2 5, Many [Line 1, Box 1 1, Dot]])
  r <- try (evaluate (area 7 (Line (-1))))
  putStrLn (either (\(ErrorCall m) -> m) show r)
  let f = table 100000
  print (sum (map f [-5 .. 20000]))
  print (loop 3 [], loop 3 [1, 20, 5, 100])
  print (parse (many' group) [2, 5, 6, 0, 1, 9, 3, 1])
  print (parse group [-4])
  print (parse (runStateT ((,) <$> counted <*> counted) 10) [2, 5, 6, 1, 7, 8])
