{-# LANGUAGE RankNTypes, KindSignatures, PolyKinds, ScopedTypeVariables #-}
import Type.Reflection
type G r = forall a. Show a => a -> r
f :: Int -> G (G String)
f 0 x y = show x ++ show y
f n x y | n > 5 = show y
        | otherwise = z
  where z = show (n, x, y)
g :: Bool -> forall a. (Num a, Show a) => a -> forall b. Show b => b -> (a, String)
g True = \x y -> (x + 1, show y)
g False = \x -> \y -> (x, show (x, y))
h :: Int -> forall a. [a] -> Int
h = \n xs -> n + length xs
main :: IO ()
main = do
  putStrLn (f 0 'a' True)
  putStrLn (f 9 'a' True)
  putStrLn (f 2 "x" 1.5)
  print (g True (3 :: Int) 'x')
  print (g False (2.5 :: Double) [()])
  print (h 3 "abc")
