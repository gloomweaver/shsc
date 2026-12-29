{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE NoImplicitPrelude #-}

module GHC.Exts
  ( module GHC.Prim,
    module GHC.Types,
    module GHC.Magic,
    module GHC.CString,
    module GHC.IsList,
    Ptr (..),
    FunPtr (..),
    Ratio (..),
    maxTupleSize,
    build,
    augment,
    IsString (..),
    breakpoint,
    breakpointCond,
    traceEvent,
    SpecConstrAnnotation (..),
    currentCallStack,
    considerAccessible,
    Down (..),
    groupWith,
    sortWith,
    the,
    resizeSmallMutableArray#,
    atomicModifyMutVar#,
    unsafePtrEquality#,
    reallyUnsafePtrEquality,
    toList,
    WithDict (..),
    seq,
    coerce,
  )
where

import Data.List (groupBy, sortBy)
import Data.Ord (Down (..))
import Data.String (IsString (..))
import GHC.CString
import GHC.IsList
import GHC.Magic
import GHC.Prim
import GHC.Types
import Shsc.Foreign (FunPtr (..), Ptr (..))
import Shsc.Std hiding (toList)

maxTupleSize :: Int
maxTupleSize = 64

build :: (forall b. (a -> b -> b) -> b -> b) -> [a]
build g = g (:) []

augment :: (forall b. (a -> b -> b) -> b -> b) -> [a] -> [a]
augment g xs = g (:) xs

breakpoint :: a -> a
breakpoint r = r

breakpointCond :: Bool -> a -> a
breakpointCond _ r = r

traceEvent :: String -> IO ()
traceEvent _ = return ()

data SpecConstrAnnotation = NoSpecConstr | ForceSpecConstr deriving (Eq)

currentCallStack :: IO [String]
currentCallStack = return []

considerAccessible :: Bool
considerAccessible = True

sortWith :: (Ord b) => (a -> b) -> [a] -> [a]
sortWith f = sortBy (\x y -> f x `compare` f y)

groupWith :: (Ord b) => (a -> b) -> [a] -> [[a]]
groupWith f xs = groupBy (\x y -> f x == f y) (sortWith f xs)

the :: (Eq a) => [a] -> a
the (x : xs)
  | all (x ==) xs = x
  | otherwise = errorWithoutStackTrace "GHC.Exts.the: non-identical list"
the [] = errorWithoutStackTrace "GHC.Exts.the: empty list"

resizeSmallMutableArray# :: SmallMutableArray# s a -> Int# -> a -> State# s -> (# State# s, SmallMutableArray# s a #)
resizeSmallMutableArray# a n x s = case getSizeofSmallMutableArray# a s of
  (# t, m #) -> case n <=# m of
    0# -> case newSmallArray# n x t of (# u, b #) -> case copySmallMutableArray# a 0# b 0# m u of v -> (# v, b #)
    _ -> case shrinkSmallMutableArray# a n t of u -> (# u, a #)

atomicModifyMutVar# :: MutVar# s a -> (a -> b) -> State# s -> (# State# s, c #)
atomicModifyMutVar# v f s = case atomicModifyMutVar2# v (unsafeCoerce# f) s of (# t, _, ~(_, r) #) -> (# t, r #)

unsafePtrEquality# :: a -> b -> Int#
unsafePtrEquality# = reallyUnsafePtrEquality#

reallyUnsafePtrEquality :: a -> a -> Int#
reallyUnsafePtrEquality = reallyUnsafePtrEquality#

-- | Without instances for now: the compiler does not make any.
class WithDict cls meth where withDict :: forall r. meth -> ((cls) => r) -> r
