-- Also with -O.
{-# LANGUAGE BangPatterns, ExistentialQuantification #-}
-- Loops whose state changes its shape at every step: copies for the shapes call each other.
module Main where

data Step s a = Done | Skip s | Yield a s
data Stream a = forall s. Stream (s -> Step s a) s

range :: Int -> Int -> Stream Int
range a b = Stream (\i -> if i > b then Done else Yield i (i + 1)) a

smap :: (a -> b) -> Stream a -> Stream b
smap f (Stream n s) = Stream go s
  where
    go t = case n t of
      Done -> Done
      Skip u -> Skip u
      Yield a u -> Yield (f a) u

keep :: (a -> Bool) -> Stream a -> Stream a
keep p (Stream n s) = Stream go s
  where
    go t = case n t of
      Done -> Done
      Skip u -> Skip u
      Yield a u -> if p a then Yield a u else Skip u

szip :: (a -> b -> c) -> Stream a -> Stream b -> Stream c
szip f (Stream n s) (Stream m t) = Stream go (s, t, Nothing)
  where
    go (a, b, Nothing) = case n a of
      Done -> Done
      Skip a' -> Skip (a', b, Nothing)
      Yield x a' -> Skip (a', b, Just x)
    go (a, b, Just x) = case m b of
      Done -> Done
      Skip b' -> Skip (a, b', Just x)
      Yield y b' -> Yield (f x y) (a, b', Nothing)

append :: Stream a -> Stream a -> Stream a
append (Stream n s) (Stream m t) = Stream go (Left s)
  where
    go (Left a) = case n a of
      Done -> Skip (Right t)
      Skip b -> Skip (Left b)
      Yield x b -> Yield x (Left b)
    go (Right a) = case m a of
      Done -> Done
      Skip b -> Skip (Right b)
      Yield x b -> Yield x (Right b)

total :: Stream Int -> Int
total (Stream n s) = go 0 s
  where
    go !k t = case n t of
      Done -> k
      Skip u -> go k u
      Yield a u -> go (k * 3 + a) u

list :: Stream a -> [a]
list (Stream n s) = go s
  where
    go t = case n t of
      Done -> []
      Skip u -> go u
      Yield a u -> a : go u

-- Three shapes in a ring, entered at any of them.
data Light = Red Int | Green Int Int | Amber (Maybe Int)

ring :: Int -> Light -> [Int]
ring 0 _ = []
ring n (Red a) = ring (n - 1) (Green a (a + n))
ring n (Green a b) = a : ring (n - 1) (Amber (if even b then Just (a + b) else Nothing))
ring n (Amber Nothing) = 0 : ring (n - 1) (Red n)
ring n (Amber (Just a)) = ring (n - 1) (Red (a `rem` 10))

count :: Int -> Light -> Int
count n0 l0 = go n0 l0 0
  where
    go :: Int -> Light -> Int -> Int
    go 0 _ !k = k
    go n (Red a) k = go (n - 1) (Green a (a + 1)) (k + a)
    go n (Green a b) k
      | k > 1000 = go (n - 1) (Red 1) (k - 1000)
      | otherwise = go (n - 1) (Amber (Just (a + b))) (k + 1)
    go n (Amber m) k = go (n - 1) (Red (maybe 7 (`quot` 2) m)) (k + 2)

-- What is put into the state is not evaluated before it is needed.
lazy :: Int -> Maybe Int -> Int
lazy 0 _ = 0
lazy n Nothing = lazy (n - 1) (Just (n `quot` (n - n)))
lazy n (Just x) = if n > 1 then lazy (n - 1) Nothing else x

main :: IO ()
main = do
  print (total (szip (*) (smap (+ 1) (range 1 40)) (keep even (range 1 100))))
  print (list (szip (,) (keep odd (range 1 9)) (append (range 1 2) (smap negate (range 1 9)))))
  print (total (append (szip (-) (range 1 9) (range 5 7)) (keep (> 3) (range 1 6))))
  print (ring 12 (Red 1), ring 9 (Green 2 2), ring 7 (Amber Nothing))
  print [count n l | n <- [0, 1, 5, 1000], l <- [Red 1, Green 2 3, Amber Nothing]]
  print (lazy 5 Nothing)
