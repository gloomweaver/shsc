-- Also with -O.
-- Arrays whose bounds are far too wide are refused.
import Control.Exception
import Control.Monad.ST
import Data.Array.ST
import Data.Array.Unboxed

refused :: a -> IO ()
refused x = (evaluate x >> putStrLn "made") `catch` \e -> const (putStrLn "refused") (e :: ErrorCall)

main :: IO ()
main = do
  refused (listArray (0, 2 ^ 61) [1, 2, 3] :: UArray Int Int)
  refused (accumArray (+) 0 (0, 2 ^ 61) [(1, 1)] :: UArray Int Int)
  refused (runSTUArray (newArray (0, 2 ^ 61 + 5) 0) :: UArray Int Int)
  refused (listArray (5, 4) [] :: UArray Int Int)
  print ((listArray (0, 2) [1, 2, 3] :: UArray Int Int) ! 2)
