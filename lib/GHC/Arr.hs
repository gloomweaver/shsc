{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE NoImplicitPrelude #-}

module GHC.Arr
  ( Ix (..),
    Array (..),
    STArray (..),
    arrEleBottom,
    array,
    listArray,
    (!),
    safeRangeSize,
    negRange,
    safeIndex,
    unsafeAt,
    bounds,
    numElements,
    numElementsSTArray,
    indices,
    elems,
    accumArray,
    (//),
    accum,
    amap,
    ixmap,
    eqArray,
    cmpArray,
    assocs,
    foldlElems,
    foldlElems',
    foldl1Elems,
    foldrElems,
    foldrElems',
    foldr1Elems,
    unsafeArray,
    unsafeReplace,
    unsafeAccumArray,
    unsafeAccum,
    newSTArray,
    boundsSTArray,
    readSTArray,
    writeSTArray,
    freezeSTArray,
    thawSTArray,
    unsafeFreezeSTArray,
    unsafeThawSTArray,
    unsafeReadSTArray,
    unsafeWriteSTArray,
  )
where

import GHC.Prim
import Shsc.Array (Array (..), STArray (..), accum, accumArray, arrEleBottom, array, assocs, bounds, elems, indices, ixmap, listArray, numElements, safeIndex, safeRangeSize, unsafeAt, (!), (//))
import Shsc.Std

amap :: (a -> b) -> Array i a -> Array i b
amap f (Array l u n@(I# n#) a) =
  runST
    ( ST
        ( \s -> case newArray# n# arrEleBottom s of
            (# t, m #) ->
              let go i u' = case i ==# n# of
                    0# -> case indexArray# a i of (# x #) -> go (i +# 1#) (writeArray# m i (f x) u')
                    _ -> u'
               in case unsafeFreezeArray# m (go 0# t) of (# v, b #) -> (# v, Array l u n b #)
        )
    )

negRange :: Int
negRange = errorWithoutStackTrace "Negative range"

eqArray :: (Ix i, Eq e) => Array i e -> Array i e -> Bool
eqArray = (==)

cmpArray :: (Ix i, Ord e) => Array i e -> Array i e -> Ordering
cmpArray = compare

foldlElems, foldlElems' :: (b -> a -> b) -> b -> Array i a -> b
foldlElems f z a = foldl f z (elems a)
foldlElems' f z a = foldl' f z (elems a)

foldrElems, foldrElems' :: (a -> b -> b) -> b -> Array i a -> b
foldrElems f z a = foldr f z (elems a)
foldrElems' f z a = foldr' f z (elems a)

foldl1Elems, foldr1Elems :: (a -> a -> a) -> Array i a -> a
foldl1Elems f a = foldl1 f (elems a)
foldr1Elems f a = foldr1 f (elems a)

edit :: STArray s i e -> (Int -> ST s ()) -> [Int] -> ST s (Array i e)
edit m f is = foldr (\i r -> f i >> r) (return ()) is >> unsafeFreezeSTArray m

unsafeArray :: (Ix i) => (i, i) -> [(Int, e)] -> Array i e
unsafeArray b xs = runST (newSTArray b arrEleBottom >>= \m -> foldr (\(i, x) r -> unsafeWriteSTArray m i x >> r) (return ()) xs >> unsafeFreezeSTArray m)

unsafeReplace :: Array i e -> [(Int, e)] -> Array i e
unsafeReplace a xs = runST (thawSTArray a >>= \m -> foldr (\(i, x) r -> unsafeWriteSTArray m i x >> r) (return ()) xs >> unsafeFreezeSTArray m)

unsafeAccumArray :: (Ix i) => (e -> a -> e) -> e -> (i, i) -> [(Int, a)] -> Array i e
unsafeAccumArray f z b xs = runST (newSTArray b z >>= \m -> accumTo f m xs >> unsafeFreezeSTArray m)

unsafeAccum :: (e -> a -> e) -> Array i e -> [(Int, a)] -> Array i e
unsafeAccum f a xs = runST (thawSTArray a >>= \m -> accumTo f m xs >> unsafeFreezeSTArray m)

accumTo :: (e -> a -> e) -> STArray s i e -> [(Int, a)] -> ST s ()
accumTo f m xs = foldr (\(i, x) r -> unsafeReadSTArray m i >>= \old -> let !new = f old x in unsafeWriteSTArray m i new >> r) (return ()) xs

newSTArray :: (Ix i) => (i, i) -> e -> ST s (STArray s i e)
newSTArray (l, u) x = case safeRangeSize (l, u) of
  n@(I# n#) -> ST (\s -> case newArray# n# x s of (# t, m #) -> (# t, STArray l u n m #))

boundsSTArray :: STArray s i e -> (i, i)
boundsSTArray (STArray l u _ _) = (l, u)

numElementsSTArray :: STArray s i e -> Int
numElementsSTArray (STArray _ _ n _) = n

readSTArray :: (Ix i) => STArray s i e -> i -> ST s e
readSTArray m@(STArray l u n _) i = unsafeReadSTArray m (safeIndex (l, u) n i)

writeSTArray :: (Ix i) => STArray s i e -> i -> e -> ST s ()
writeSTArray m@(STArray l u n _) i x = unsafeWriteSTArray m (safeIndex (l, u) n i) x

unsafeReadSTArray :: STArray s i e -> Int -> ST s e
unsafeReadSTArray (STArray _ _ _ m) (I# i) = ST (readArray# m i)

unsafeWriteSTArray :: STArray s i e -> Int -> e -> ST s ()
unsafeWriteSTArray (STArray _ _ _ m) (I# i) x = ST (\s -> (# writeArray# m i x s, () #))

freezeSTArray, unsafeFreezeSTArray :: STArray s i e -> ST s (Array i e)
freezeSTArray (STArray l u n@(I# n#) m) = ST (\s -> case freezeArray# m 0# n# s of (# t, a #) -> (# t, Array l u n a #))
unsafeFreezeSTArray (STArray l u n m) = ST (\s -> case unsafeFreezeArray# m s of (# t, a #) -> (# t, Array l u n a #))

thawSTArray, unsafeThawSTArray :: Array i e -> ST s (STArray s i e)
thawSTArray (Array l u n@(I# n#) a) = ST (\s -> case thawArray# a 0# n# s of (# t, m #) -> (# t, STArray l u n m #))
unsafeThawSTArray (Array l u n a) = ST (\s -> case unsafeThawArray# a s of (# t, m #) -> (# t, STArray l u n m #))
