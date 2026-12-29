-- Smaller library modules.
import Control.Arrow hiding ((<+>))
import qualified Control.Category as C
import Control.Exception
import qualified Control.Monad.ST.Lazy as L
import Data.Bits
import Data.Functor.Classes
import qualified Data.STRef.Lazy as L
import Data.Tree
import Data.Word
import Numeric.Natural
import System.Mem.StableName
import Text.PrettyPrint hiding ((<>))

under :: a -> IO ()
under x = try (evaluate x) >>= putStrLn . either (\e -> show (e :: ArithException)) (const "ok")

nats :: [Integer]
nats = L.runST (do { r <- L.newSTRef 0; let { go = do { n <- L.readSTRef r; L.writeSTRef r (n + 1); fmap (n :) go } }; go })

main :: IO ()
main = do
  let n = 2 ^ (70 :: Int) :: Natural
  print (n, n `div` 3, fromIntegral n + (1 :: Integer), popCount (n - 1), minusNaturalMaybe 3 5, [5, 3 ..] :: [Natural])
  under (3 - 5 :: Natural)
  under (fromInteger (-1) :: Natural)
  under (n `div` 0)
  under (2 ^ (70 :: Int) `quot` (0 :: Integer))
  under (2 ^ (70 :: Int) `rem` (0 :: Integer))
  under (2 ^ (70 :: Int) `mod` (0 :: Integer))
  let t = Node 1 [Node 2 [Node 4 []], Node 3 []] :: Tree Int
  putStr (drawTree (fmap show t))
  print (levels t, flatten t, sum t, foldTree (\_ xs -> 1 + sum xs) t :: Int)
  print t
  print (take 5 nats)
  print (first (+ 1) (1, 2), (succ &&& pred) 5, ((+ 1) *** (* 2)) (3, 4), (show ||| id) (Left 3 :: Either Int String))
  runKleisli (Kleisli print >>> arr (const "k") >>> Kleisli putStrLn) 'x'
  print ((C.id C.. (+ 1)) 2)
  print (compare1 (Just 1) (Just 2), eq1 [1, 2] [1, 2], showsPrec1 11 (Just 'x') "")
  print (bitReverse8 1, bitReverse16 1, bitReverse32 6, bitReverse64 1)
  let x = [1 .. 10] :: [Int]
  a <- evaluate x >> makeStableName x
  b <- makeStableName x
  print (a == b)
  let block k d = hang (text k <+> char '{') 4 d $$ char '}'
      call f as = text f <> parens (fsep (punctuate comma (map int as)))
  putStrLn (render (block "main" (vcat [call "short" [1 .. 3], call "long" [1000 .. 1040], block "in" empty])))
  putStrLn (renderStyle style { lineLength = 30 } (sep [text "alpha", nest 2 (text "beta gamma"), text "delta epsilon zeta"]))
  putStrLn (renderStyle style { mode = OneLineMode } (vcat [text "a", text "b"]))
  putStrLn (renderStyle style { mode = LeftMode } (text "a" $$ nest 5 (text "b")))
  print (text "hi" $$ nest 5 (text "there") $+$ cat [text "x", text "y"])
  print (isEmpty empty, brackets (quotes (double 1.5)))
  under (5 `divMod` (0 :: Int))
  under (5 `quotRem` (0 :: Word8))
  under ((minBound :: Int) `quotRem` (-1))
