import qualified Prelude as P
import Prelude
data T a = L | N { l :: T a, v :: !a, r :: T a } deriving (Eq, Show, Ord)
infixl 6 :+
data E = E :+ E | Lit Int deriving (Read, Show)
main :: IO ()
main = do
  let xs = [x * 2 | x <- [1 .. 10], odd x]
      even' 0 = True
      even' n = odd' (n - 1)
      odd' 0 = False
      odd' n = even' (n - 1)
  Just y <- return (Just 3)
  print $ P.sum xs + y - 2 * 3 ^ 2
  where t = N { l = L, v = 1, r = L } { v = 2 }
