-- Also with -O.
-- A function that adds to its own result, calls itself in tail position, and ends in a
-- call of its copy for a known argument. clang 20 broke off at that in optimized builds.
module Main where

data Space = Hard | Soft | Break Int deriving (Eq, Ord)

data Part = Gap Space | Word Int Int Bool String | Group Int [Part]

merge :: Space -> Space -> Space
merge (Break a) (Break b) = Break (a + b)
merge a b = max a b

width :: [Part] -> Int
width [] = 0
width (Word _ 1 _ _ : r) = width r
width (Word _ 2 _ _ : r) = width r
width (Word _ _ _ t : r) = length t + width r
width (Gap a : Gap b : r) = width (Gap (merge a b) : r)
width (Gap Hard : r) = 1 + width r
width (Gap _ : _) = 0
width (Group _ l : r) = width (l ++ r)

main :: IO ()
main = do
  let w = Word 0 0 True
  print (width [w "one", Gap Hard, Word 0 1 False "none", w "two", Gap Soft, w "three"])
  print (width [Group 1 [w "a", Gap Hard, Gap Hard, Gap Hard], w "bc", Gap Hard, Gap (Break 1), w "d"])
  print (width (concat (replicate 1000 [w "ab", Gap Hard, Group 2 [w "c"]])))
