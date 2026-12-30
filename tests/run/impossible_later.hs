{-# LANGUAGE DataKinds, GADTs, KindSignatures, LambdaCase, MonoLocalBinds #-}
module Main (main) where

-- That the first two branches are never reached is found out only after their types are
-- checked. They are well typed all the same, also where the patterns say it at once.
data E = O | C
data MaybeO (e :: E) t where
  J :: t -> MaybeO O t
  N :: MaybeO C t
data G (e :: E) (x :: E) where
  Nil :: G O O
  Unit :: Int -> G O O
  Many :: MaybeO e Int -> [Int] -> MaybeO x Int -> G e x

add :: Int -> G C C -> Maybe (G C C)
add k g0 = graph g0
  where
    graph = \case
      Nil -> pure Nil
      Unit n -> Unit <$> one n
      Many a b c -> Many <$> m a <*> mapM one b <*> m c
    one n = Just (n + k)
    m :: MaybeO e Int -> Maybe (MaybeO e Int)
    m (J x) = J <$> one x
    m N = pure N

data H (e :: E) where
  Hn :: H O
  Hm :: Int -> H e

same :: H C -> Maybe (H C)
same h = case h of
  Hn -> pure Hn
  Hm a -> pure (Hm (a + 1))

main :: IO ()
main = do
  case same (Hm 1) of
    Just (Hm n) -> print n
    _ -> pure ()
  case add 3 (Many N [1, 2] N) of
    Just (Many N b N) -> print b
    Nothing -> putStrLn "nothing"
