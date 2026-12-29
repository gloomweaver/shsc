{-# LANGUAGE BangPatterns, ExistentialQuantification, GADTs, RankNTypes, ScopedTypeVariables, TypeFamilies, TupleSections #-}
-- Strict fields that hold a number itself, UNPACK, INLINE, and results that are
-- taken apart where they are made.
import Control.Exception
import Data.Int
import Data.IORef
import Data.List (foldl')
import Data.Word

data P = P {-# UNPACK #-} !Int !Double deriving (Eq, Ord, Show, Read)
newtype Size = Size Int deriving (Eq, Show)
data R a = R { size :: !Size, label :: !Char, rest :: a, small :: !Word8 } deriving (Eq, Show)
data Q = Q {-# UNPACK #-} !P {-#UNPACK#-} !P !(Maybe Int) | E deriving (Eq, Show)
data T = Leaf | Node {-# UNPACK #-} !T2 !Int deriving Show
data T2 = T2 T !Int deriving Show
data Loop = Loop {-# UNPACK #-} !Loop | Stop
data X = forall a. Show a => X !Int a !Int64
data G a where
  GI :: !Int -> G Int
  GB :: !Bool -> !Int -> G Bool
data Poly a = Poly !a !Int deriving Show
type family F a
type instance F Int = Int
data Fam a = Fam !(F a) !Int

get :: G a -> a
get (GI n) = n + 1
get (GB b n) = b && n > 2

class Step s where
  step :: s -> s
  {-# INLINE step #-}
  step = id
  (<+>) :: s -> s -> s
instance Step P where
  {-# INLINE step #-}
  step (P a b) = P (a + 1) (b * 2)
  {-# INLINE (<+>) #-}
  P a b <+> P c d = P (a + c) (b + d)
instance Step Int where
  (<+>) = (*)

{-# INLINE [1] compose #-}
compose :: (b -> c) -> (a -> b) -> a -> c
compose f g = \x -> f (g x)

{-# INLINE chosen #-}
chosen :: Int -> (Int, Int)
chosen n | n > 10 = (n, 0)
          | even n = (0, n)
          | otherwise = (n * 2, n)

{-# NOINLINE pick #-}
pick :: Int -> Int -> Int
pick a b = case (if a > b then Just (a - b) else if a == b then Nothing else Just (b - a)) of
  Just n | (x, y) <- chosen n -> x * 100 + y
  Nothing -> case chosen a of (x, y) -> x - y

walk :: Int -> Int -> Int
walk = even' 0
  where
    even' !acc n m | n == 0 = acc
                   | otherwise = odd' (acc + n) (n - 1) m
    odd' acc n m | n <= 0 = acc + m
                 | otherwise = even' (acc * 2 `mod` 1000003) (n - 1) (m + 1)

-- Lazy in the last argument, through two functions that call each other.
lazyIn :: Int -> Int -> Int -> Int
lazyIn = f
  where
    f 0 _ _ = 0
    f n a b = g (n - 1) a b
    g 0 a _ = a
    g n a b = f (n - 1) (a + 1) b

poly :: (forall a. a -> a) -> (Int, Char)
poly f = (f 1, f 'c')

main :: IO ()
main = do
  let p = foldl' (\q i -> step q <+> P i 0.5) (P 0 1) [1 .. 10]
  print p
  print (read (show p) == p, compare p (P 3 1), maximum [P 1 2, P 1 3, P 0 9])
  let r = R { size = Size 3, label = 'x', rest = "abc", small = 255 }
  print r { small = small r + 2, rest = [p] }
  print (r == r { size = Size 3 }, size r, label r)
  print [Q p (P 1 1) (Just 2), E]
  print (Node (T2 (Node (T2 Leaf 1) 2) 3) 4)
  print (case Q p p Nothing of { Q a@(P n _) b _ -> (a, n, b); E -> (p, 0, p) })
  mapM_ (\(X a b c) -> putStrLn (show a ++ show b ++ show c)) [X 1 "s" 2, X 3 (Just 'c') 4]
  print (get (GI 4), get (GB True 3))
  print (Poly 'a' 1, Poly (P 1 1) 2)
  print (case Fam 3 4 :: Fam Int of Fam a b -> a + b)
  print (map (pick 7) [1 .. 25])
  print (walk 1001 5, lazyIn 9 1 undefined, step (4 :: Int) <+> 5)
  print (map (compose (+ 1) (* 2)) [1, 2, 3], poly id, poly (compose id id))
  a <- try (evaluate (P (error "strict") 1))
  putStrLn (either (\(ErrorCall m) -> m) show a)
  b <- try (evaluate (Q p (P 1 (error "inner")) Nothing))
  putStrLn (either (\(ErrorCall m) -> m) show b)
  c <- try (evaluate (case T2 undefined 5 of T2 _ n -> n))
  putStrLn (either (\(ErrorCall m) -> "no: " ++ m) show c)
  d <- newIORef (P 0 0)
  mapM_ (\i -> modifyIORef' d (<+> P i (fromIntegral i))) [1 .. 1000]
  readIORef d >>= print
