{-# LANGUAGE MultiWayIf, LambdaCase #-}
{-# LANGUAGE GADTs #-}
-- | About it.
module Main (main
  -- * Shapes
  , Shape(..), area) where
import Prelude hiding (lookup)
import qualified Data.Map as M
import C "math.h" as Math
import Data.List (sortBy, foldl')
import Data.List (nub)
import {-# SOURCE #-} Other
import {-# SOURCE #-} Other
import Data.Function ((&), on)
{-# INLINE area #-}
area :: Shape
  -> Double -- ^ the size
area = \case { Circle r -> r; _ -> case 1 of { 1 -> 2; _ -> 3 } }
data T a where
  A :: Int -> T Int
  deriving Show
data R = R { one :: Int, two :: Maybe Int -- ^ or not
  } deriving (Eq, Show)
instance Bounded R where { minBound = case 1 of { 1 -> R 1 Nothing; _ -> maxBound }; maxBound = R 2 Nothing }
long = foo $ bar baz
   + quux * 2 + 3
chain xs = xs & map (+1)
  & filter even
  & sum
m = do
  x <- if | a -> if | b -> 1
                    | c -> 2
          | otherwise -> 3
  let y = 1
      z = 2
  when (x > y) $ do
    print x
  print y
  `catch` \e -> print e
r = R { one = 1
  , two = Nothing }
f (Just x) [a, b] = [x
  , a, b]
s = "a\
    \b"
g a b | a, b = 1 | otherwise = 2
