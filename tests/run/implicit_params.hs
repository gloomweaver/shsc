{-# LANGUAGE ImplicitParams, RankNTypes #-}
import Data.List (sortBy)
import GHC.Stack
import Data.Either (isLeft)

sortWith' :: (?cmp :: a -> a -> Ordering) => [a] -> [a]
sortWith' = sortBy ?cmp

area :: (?width :: Int, ?height :: Int) => Int
area = ?width * ?height

inner :: (?x :: Int) => Int -> Int
inner n = let ?x = ?x + n in ?x * 10

bare :: (?name :: String) => String
bare = "hello " ++ ?name

guess a = a + ?step

run :: ((?depth :: Int) => r) -> r
run k = let ?depth = 7 in k

failing :: HasCallStack => String -> Either CallStack String
failing s = if null s then Left ?callStack else Right s

main :: IO ()
main = do
  let ?cmp = flip compare
  print (sortWith' [3, 1, 2 :: Int])
  let ?width = 3
      ?height = 4
  print area
  let ?width = 10
  print area
  let ?x = 1
  print (inner 4, ?x)
  let ?name = "you"
  putStrLn bare
  print (let ?step = 2 :: Int in guess 5)
  print (run (?depth + 1))
  print (isLeft (failing ""), either (const "") id (failing "abc"))
