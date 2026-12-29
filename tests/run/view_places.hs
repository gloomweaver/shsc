{-# LANGUAGE ViewPatterns #-}
-- | View patterns without parentheses of their own.
module Main where
import Data.Char (toUpper)

data R = R { name :: String, size :: Int }

inList :: [String] -> String
inList [map toUpper -> "A"] = "one a"
inList [length -> 2, words -> [x, y], _] = "two, then " ++ y ++ " " ++ x
inList [] = "none"
inList _ = "other"

inTuple :: (Int, Int) -> Int
inTuple (subtract 1 -> 0, _) = 0
inTuple (a, negate -> b) = a + b

twice :: Int -> Int
twice ((+ 1) -> (* 2) -> n) = n

inRecord :: R -> String
inRecord R { name = reverse -> "ba", size = even -> True } = "ab, even"
inRecord R { size = n } = show n

main :: IO ()
main = do
  mapM_ (putStrLn . inList) [["a"], ["xy", "p q", ""], [], ["b"]]
  print (inTuple (1, 5), inTuple (7, 5), twice 4)
  putStrLn (inRecord (R "ab" 2) ++ ", " ++ inRecord (R "ab" 3))
