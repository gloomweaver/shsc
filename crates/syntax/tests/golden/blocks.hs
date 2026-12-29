module Main (main) where

import Data.List

data T = A { x :: Int
  , y :: Int }

main :: IO ()
main = do
  let f x = case x of A -> 1; B -> 2
      g = 3
  print (case x of Just y -> y; _ -> 0, 1)
  print [do a; b, let z = 1 in z]
  if a then do
    b
  else do
    c
  when ok $ do
  print 1
  where
    a | p, q = 1
      | otherwise = let { u = 1; v = 2 } in u
    k = \case
      1 -> 2
class Empty a where
instance Empty T where
