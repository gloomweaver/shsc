{-# LANGUAGE ApplicativeDo, RankNTypes, ScopedTypeVariables #-}
newtype P a = P [String]
instance Functor P where fmap _ (P l) = P l
instance Applicative P where
  pure _ = P ["pure"]
  P a <*> P b = P (a ++ b)

p :: String -> P Int
p s = P [s]

several :: (Int -> P Int) -> [Int] -> P [Int]
several f = go
  where
    go [] = P ["end"]
    go (i : is) = do
      a <- p "a"
      i' <- f i
      more <- go is
      pure $ a : i' : more

lets :: Int -> P (Int, Int)
lets n = do
  a <- p "x"
  let k = n + 1
  b <- p (show k)
  pure $ (a, b)

main :: IO ()
main = do
  let P l = several (\i -> p (show i)) [1, 2] in print l
  let P l = lets 5 in print l
