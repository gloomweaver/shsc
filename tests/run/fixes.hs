-- Small programs that once went wrong.
import Control.Exception
import Control.Monad.ST
import Data.Array
import Data.Array.ST
import Data.Int
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.Monoid as M
import qualified Data.Semigroup as S

newtype Sym = Sym String deriving (Eq, Show)
instance Num Sym where
  Sym a + Sym b = Sym (a ++ "+" ++ b)
  Sym a * Sym b = Sym (a ++ "*" ++ b)
  negate (Sym a) = Sym ("-" ++ a)
  abs = id
  signum = id
  fromInteger n = Sym (show n)

two :: Sym -> Bool
two (-2) = True
two _ = False

sumST :: [Int] -> Int
sumST xs = runST (do
  a <- newListArray (0, length xs - 1) xs :: ST s (STArray s Int Int)
  es <- getElems a
  writeArray a 0 (sum es)
  readArray a 0)

try' :: a -> IO ()
try' x = do
  r <- try (evaluate x)
  putStrLn (either (\e -> "threw " ++ show (e :: ArithException)) (const "ok") r)

main :: IO ()
main = do
  print (runSTArray (newArray (0, 2 :: Int) 'z' >>= \a -> writeArray a 1 'x' >> return a))
  print (sumST [1 .. 10])
  print (two (Sym "-2"), two (Sym "2"))
  print (read "(-1)" :: Int, read "Just (-2.5)" :: Maybe Double)
  print (reads "Just -1" :: [(Maybe Int, String)])
  try' (minBound `quot` (-1) :: Int8)
  try' (minBound `div` (-1) :: Int64)
  print (minBound `rem` (-1) :: Int16)
  print (snd (properFraction (-0.0) :: (Int, Double)))
  print ((undefined `seq2`) `seq` "section")
  print (S.sconcat (S.First 1 :| undefined))
  print (M.getFirst (S.sconcat (M.First (Just 'a') :| undefined)))
  r <- try (putStrLn ("lost" ++ error "boom")) :: IO (Either ErrorCall ())
  putStrLn (either (const "caught") (const "none") r)
  where seq2 a b = a `seq` b `seq` ()
