-- Data.Map, Data.Set, Data.IntMap and state monads.
import Control.Monad
import Control.Monad.Trans.Class
import Control.Monad.Trans.State.Strict
import qualified Data.IntMap.Strict as IM
import qualified Data.Map as M
import qualified Data.Map.Strict as MS
import qualified Data.Set as S
import Data.List (foldl')
lcg :: Int -> Int
lcg x = (x * 1103515245 + 12345) `mod` 2147483648
main :: IO ()
main = do
  let rs = take 2000 (iterate lcg 42)
      ks = map (`mod` 500) rs
      m = foldl' (\acc k -> MS.insertWith (+) k 1 acc) MS.empty ks
      d = foldl' (flip M.delete) m (take 700 (map (`mod` 500) (drop 100 rs)))
  print (M.size m, M.foldl' (+) 0 m, M.lookupMin m, M.lookupMax m, M.valid m)
  print (M.size d, take 5 (M.toList d), M.valid d)
  print (M.unionWith (+) (M.fromList [(1, 1), (2, 2)]) (M.fromList [(2, 3), (3, 4 :: Int)]) :: M.Map Int Int)
  print (M.intersectionWith (,) (M.fromList [(1, 'a'), (2, 'b')]) (M.fromList [(2, "x"), (3, "y")]), M.fromListWith (++) [(1, "a"), (2, "b"), (1, "c")])
  print (M.foldrWithKey (\k v r -> k + v + r) 0 (M.fromList [(1, 2), (3, 4)]), M.alter (fmap (* 2)) 3 (M.fromList [(3, 4)]), M.partition even (M.fromList (zip "abcd" [1 ..])))
  print (M.lookupLE 4 (M.fromList [(1, 'a'), (5, 'b')]), M.elemAt 1 (M.fromList [(1, 'a'), (5, 'b')]), M.split 3 (M.fromList (zip [1 .. 5] "abcde")))
  let s = S.fromList ks
  print (S.size s, S.member 7 s, S.toList (S.map (`div` 100) s), S.size (S.union s (S.fromList [490 .. 510])), S.isSubsetOf (S.fromList [1]) s)
  print (S.difference (S.fromList "hello") (S.fromList "world"), S.powerSet (S.fromList [1, 2, 3 :: Int]))
  print (IM.toList (IM.fromListWith (+) [(k `mod` 7, 1) | k <- ks]))
  r <- execStateT (forM_ [1 .. 5 :: Int] (\i -> do { s <- get; when (even i) (lift (print (i, s))); put (s + i) })) 0
  print (r, evalState (replicateM 5 (state (\x -> (x, x * 2)))) (1 :: Int))
  print (fmap length (M.fromList [(1, "abc"), (2, "de")]), sum (M.fromList [(1, 10), (2, 20)]), traverse (\x -> if x > 0 then Just (x + 1) else Nothing) (M.fromList [(1, 1), (2, 2)]))
