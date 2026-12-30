-- Also with -O.
-- Loops over lists that go on with each other at the end of their lists, which are
-- written out in the program or empty.
module Main (main) where

up, down :: [Int] -> Int -> Int
up [] n = if n > 1000 then n else down [] (n + 1)
up (x : xs) n = up xs (n + x)
down [] n = if n > 500 then n else up [] (n * 2)
down (x : xs) n = down xs (n - x)

-- Each goes on with a new list.
left, right :: [Int] -> Int -> [Int]
left [] n = if n > 40 then [n] else n : right [n, 1] (n + 1)
left (x : xs) n = left xs (n + x)
right [] n = if n > 30 then [n] else n : left [2] (n + 2) ++ left [] (n + 9)
right (x : xs) n = right xs (n + x `mod` 3)

-- Twice in each round.
twice, again :: [Int] -> Int -> Int
twice [] n = if n > 12 then 1 else again [] (n + 1) + again [] (n + 2)
twice (x : xs) n = twice xs (n + x)
again [] n = if n > 11 then 2 else twice [] (n + 1) + twice [] (n + 3)
again (x : xs) n = again xs (n * x)

-- Each gives the other a list that only the caller knows.
ping, pong :: [Int] -> [Int] -> Int -> Int
ping [] ys n = pong ys [] (n + 1)
ping (x : xs) ys n = ping xs ys (n + x)
pong [] ys n = if n > 100 then n else ping ys [] (n * 2)
pong (x : xs) ys n = pong xs ys (n * x)

main :: IO ()
main = do
  mapM_ (\n -> print (ping [1, 2] [3] n, pong [] [4] n, ping [] [] n)) (map read (words "0 1 7"))
  print (up [] 1, down [] 1, up [1, 2, 3] 4, down [5, 6] 7)
  print (left [] 1)
  print (right [4, 5] 1)
  print (twice [] 1, again [] 1, twice [1, 2] 3)
