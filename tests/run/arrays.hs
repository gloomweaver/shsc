-- Arrays, ST, bits, fixed-width integers, printf, exceptions and handles.
import Control.Exception
import Control.Monad
import Control.Monad.ST
import Data.Array
import Data.Array.ST
import Data.Array.Unboxed (UArray)
import qualified Data.Array.Unboxed as U
import Data.Bits
import Data.IORef
import Data.Int
import Data.STRef
import Data.Word
import Numeric
import System.IO
import Text.Printf
sieve :: Int -> UArray Int Bool
sieve n = runSTUArray $ do
  a <- newArray (2, n) True
  forM_ [2 .. n] $ \i -> do
    p <- readArray a i
    when (p && i * i <= n) $ forM_ [i * i, i * i + i .. n] $ \j -> writeArray a j False
  return a
sumST :: [Int] -> Int
sumST xs = runST $ do
  r <- newSTRef 0
  mapM_ (\x -> modifySTRef' r (+ x)) xs
  readSTRef r
main :: IO ()
main = do
  let a = listArray (0, 4) [10, 20, 30, 40, 50] :: Array Int Int
  print (a ! 2, bounds a, a // [(1, 0)], fmap (+ 1) a, sum a)
  print (accumArray (+) 0 ('a', 'e') [(c, 1) | c <- "abracadabra", c <= 'e'] :: Array Char Int)
  let fib = listArray (0, 90) [if i < 2 then toInteger i else fib ! (i - 1) + fib ! (i - 2) | i <- [0 .. 90]] :: Array Int Integer
  print (fib ! 90)
  print (listArray ((0, 0), (1, 2)) "abcdef" ! (1, 1), range ((0, 0), (1, 2)), index (5, 9) (7 :: Int))
  print (length (filter id (U.elems (sieve 10000))), sumST [1 .. 100000])
  print (popCount (255 :: Int), shiftL 1 10 :: Int, (.&.) 12 10 :: Int, xor 5 3 :: Int, complement 0 :: Int, testBit (5 :: Int) 2, shiftR (-8) 1 :: Int)
  print (fromIntegral (300 :: Int) :: Word8, fromIntegral (200 :: Int) :: Int8, maxBound :: Word64, (maxBound :: Int32) + 1, rotate (0x81 :: Word8) 1, (minBound :: Int16) `div` 3)
  print (shiftL 1 100 .|. 5 :: Integer, popCount (2 ^ 100 - 1 :: Integer), (-5) .&. 0xff :: Integer, shiftR (-1000) 3 :: Integer)
  printf "%d %5d|%-5d|%05d %s %c %.3f %8.2f %x %e\n" (1 :: Int) (42 :: Int) (42 :: Int) (42 :: Int) "str" 'c' (3.14159 :: Double) (2.5 :: Double) (255 :: Int) (1234.5 :: Double)
  putStrLn (showHex (255 :: Int) "" ++ " " ++ showFFloat (Just 2) (3.14159 :: Double) "" ++ " " ++ showEFloat (Just 3) (12345.678 :: Double) "" ++ " " ++ show (fst (head (readHex "ff" :: [(Int, String)]))))
  r <- try (evaluate (a ! 7)) :: IO (Either SomeException Int)
  putStrLn (either (const "index error") show r)
  r <- newIORef (0 :: Int)
  forM_ [1 .. 10] $ \i -> modifyIORef r (+ i)
  readIORef r >>= print
  writeFile "/tmp/shsc-arrays.txt" "line one\nline two\nünï\n"
  s <- readFile "/tmp/shsc-arrays.txt"
  putStr s
  h <- openFile "/tmp/shsc-arrays.txt" ReadMode
  l <- hGetLine h
  e <- hIsEOF h
  hClose h
  print (l, e, length s)
  r <- try (openFile "/nonexistent/x" ReadMode)
  case r of
    Left e -> print (e :: IOException)
    Right _ -> putStrLn "opened"
  hSetBuffering stdout NoBuffering
  r <- try (when True (throwIO (AssertionFailed "af"))) 
  print (either (\e -> show (e :: AssertionFailed)) (const "none") r)
