{-# LANGUAGE GADTs, DataKinds #-}
data E = O | C
data N (e :: E) where
  Entry :: Int -> N 'C
  Store :: Int -> N 'O
val :: N e -> Int
val n = case n of { Entry i -> i; Store i -> i }
fix1, fix2, fix3 :: Int -> N e -> N e
fix1 p s = f s
  where
    f s = case s of
        Store a -> if a > p then Store 1 else s
        other -> other
fix2 p s = f s
  where
    f s = case s of
        Store a | a > p -> s
        other -> other
fix3 p s = f s
  where
    f s = case s of
        other | val other > p -> other
        Store a -> Store 1
        other -> other
main :: IO ()
main = print [val (fix1 1 (Store 3)), val (fix2 1 (Entry 3)), val (fix3 5 (Store 3))]
