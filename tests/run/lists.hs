-- Data.List, Data.Char, Data.Maybe, Data.Ord and friends.
import Data.Char
import Data.Either
import Data.Foldable (foldl', foldrM, for_, toList)
import Data.Function (on)
import Data.List
import Data.Maybe
import Data.Ord (Down(..), comparing)
import qualified Data.List.NonEmpty as NE
import Data.Monoid
main :: IO ()
main = do
  let xs = [3, 1, 4, 1, 5, 9, 2, 6, 5, 3, 5 :: Int]
  print (sort xs, sortBy (flip compare) xs, sortOn negate xs, sortOn Down xs, nub xs)
  print (group (sort xs), map (\g -> (head g, length g)) (group (sort xs)))
  print (partition even xs, splitAt 3 xs, span (< 4) xs, findIndex (> 4) xs, elemIndices 5 xs)
  print (isPrefixOf "ab" "abc", isSuffixOf "bc" "abc", isInfixOf "xx" "abc", stripPrefix "ab" "abc")
  print (intercalate ", " ["a", "b"], transpose ["abc", "d", "ef"], subsequences [1, 2, 3 :: Int])
  print (permutations [1, 2, 3 :: Int], foldl' (-) 10 [1, 2, 3 :: Int], scanl (+) 0 [1, 2, 3 :: Int], scanr1 max xs)
  print (mapAccumL (\a x -> (a + x, a * x)) 0 [1 .. 5 :: Int], mapAccumR (\a x -> (a + x, a * x)) 0 [1 .. 5 :: Int])
  print (insert 4 [1, 3, 5, 7 :: Int], delete 3 xs, xs \\ [5, 5, 1], union [1, 2] [2, 3 :: Int], intersect xs [1, 5])
  print (unfoldr (\n -> if n > 5 then Nothing else Just (n * n, n + 1)) (1 :: Int), zip3 xs "abc" [True, False, True], lookup 2 [(1, "a"), (2, "b")])
  print (tails "abc", inits "abc", dropWhileEnd isSpace "hi  ", groupBy ((==) `on` (`div` 10)) [1, 5, 11, 12, 30, 2 :: Int])
  print (map toUpper "straße é", map ord "aé€", isAlpha 'é', isUpper 'É', generalCategory '€', digitToInt 'f', show "é\1234\&5\SOH\DEL")
  print (mapMaybe (\x -> if x > 3 then Just (x * 2) else Nothing) xs, catMaybes [Just 1, Nothing, Just (3 :: Int)], fromMaybe 0 Nothing + 1 :: Int, partitionEithers [Left 'a', Right 1, Left 'b', Right (2 :: Int)])
  print (getSum (foldMap Sum xs), getAll (foldMap (All . (> 0)) xs), getFirst (First (Just 1) <> First Nothing <> First (Just (3 :: Int))), appEndo (Endo (+ 1) <> Endo (* 2)) (5 :: Int))
  print (NE.head (3 NE.:| [4]), NE.group "aabbb", maximumBy (comparing snd) [(1, 'a'), (2, 'c'), (3, 'b')])
  r <- foldrM (\x acc -> do { putStr (show x ++ " "); return (acc + x) }) 0 xs
  print r
  print (words "one two  three\tfour\nfive", unwords ["a", "b"], unlines ["x", "y"], zipWith3 (\a b c -> a + b * c) [1, 2] [3, 4] [5, 6 :: Int])
  print (genericLength xs :: Integer, replicate 3 'x', and [], or [], iterate (* 2) 1 !! 20 :: Int, lines "a\n\nb")
