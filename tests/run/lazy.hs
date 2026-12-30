-- Also with -O.
-- Laziness, knots, sharing and exceptions in thunks.
import Control.Exception
import System.IO
primes :: [Int]
primes = sieve [2 ..] where sieve (p : xs) = p : sieve [x | x <- xs, x `mod` p /= 0]
fibs :: [Integer]
fibs = 0 : 1 : zipWith (+) fibs (tail fibs)
data T = T { left :: T, val :: Int, right :: T }
ring :: T
ring = a where
  a = T c 1 b
  b = T a 2 c
  c = T b 3 a
bad :: Int
bad = if length (show (10 :: Int)) == 2 then errorWithoutStackTrace "boom" else 1
main :: IO ()
main = do
  print (take 20 primes)
  print (fibs !! 300)
  print (val (right (right (left ring))), val (left ring))
  r <- try (evaluate bad) :: IO (Either ErrorCall Int)
  print r
  r <- try (evaluate bad) :: IO (Either ErrorCall Int)
  print r
  r <- try (evaluate (foldr (\x k -> if x > 50000 then throw (userError "deep") else x + k) 0 [1 ..])) :: IO (Either IOException Int)
  print r
  r <- try (evaluate (1 `div` (0 :: Int)))
  print (either (\e -> show (e :: ArithException)) show r)
  print (fst (1 :: Int, undefined :: Int))
  print (foldr (\x acc -> x + acc) 0 [1 .. 1000000 :: Int])
  handle (\e -> putStrLn ("caught " ++ show (e :: SomeException))) (print (head ([] :: [Int])) `seq` throwIO (userError "x"))
  (do putStrLn "body"; _ <- throwIO (ErrorCall "inner"); return ()) `catch` (\e -> putStrLn ("handler " ++ show (e :: ErrorCall))) `finally` putStrLn "finally"
  hFlush stdout
