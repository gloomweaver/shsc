{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | Boxed and unboxed arrays, immutable and mutable. Other modules re-export from here.
module Shsc.Array where

import Shsc.Base
import Shsc.Sized

infixl 9 !, //

-- Lower and upper bound, number of elements, elements.
data Array i e = Array !i !i !Int (Array# e)

data STArray s i e = STArray !i !i !Int (MutArray# e)

-- | An array of plain numbers or characters. It is smaller and faster than an 'Array', and
-- all of its elements are evaluated.
data UArray i e = UArray !i !i !Int ByteArray#

-- | A 'UArray' that can be changed in 'ST'.
data STUArray s i e = STUArray !i !i !Int MutByteArray#

-- | An array that can be changed in 'IO'.
newtype IOArray i e = IOArray (STArray RealWorld i e)

-- | A 'UArray' that can be changed in 'IO'.
newtype IOUArray i e = IOUArray (STUArray RealWorld i e)

instance Eq (STArray s i e) where STArray _ _ _ a == STArray _ _ _ b = isTrue# (sameMutArray# a b)

safeIndex :: (Ix i) => (i, i) -> Int -> i -> Int
safeIndex b n i = let k = index b i in if 0 <= k && k < n then k else errorWithoutStackTrace "Error in array index"

safeRangeSize :: (Ix i) => (i, i) -> Int
safeRangeSize b = let r = rangeSize b in if r < 0 then errorWithoutStackTrace "Negative range size" else r

-- | The same for elements that take a word each: their size in bytes must be a number too.
safeWords :: (Ix i) => (i, i) -> Int
safeWords b = let r = safeRangeSize b in if r > 0x0FFFFFFFFFFFFFFF then errorWithoutStackTrace "Data.Array.Base.safe_scale: Overflow" else r

arrEleBottom :: a
arrEleBottom = errorWithoutStackTrace "(Array.!): undefined array element"

-- | Runs a filling loop over a new array and freezes it.
create :: (Ix i) => (i, i) -> e -> (Int -> MutArray# e -> World# -> Ret# ()) -> Array i e
create (l, u) x fill = case safeRangeSize (l, u) of
  n@(I# n#) -> case newArray# n# x world# of
    Ret# m -> case fill n m world# of
      Ret# _ -> Array l u n (unsafeFreeze# m)

-- | Makes an array from its bounds and a list of positions with values. A position that is
-- missing fails when it is read.
--
-- >>> array (1, 3) [(i, i * i) | i <- [1 .. 3]] ! 2
-- 4
array :: (Ix i) => (i, i) -> [(i, e)] -> Array i e
array b ies =
  create
    b
    arrEleBottom
    ( \n m w ->
        let go [] _ = Ret# ()
            go ((i, e) : r) w = case safeIndex b n i of I# k -> case writeArray# m k e w of Ret# _ -> go r w
         in go ies w
    )

-- | Makes an array from its bounds and its elements in order.
--
-- >>> listArray ('a', 'c') [10, 20, 30] ! 'b'
-- 20
listArray :: (Ix i) => (i, i) -> [e] -> Array i e
listArray b es =
  create
    b
    arrEleBottom
    ( \(I# n) m w ->
        let go _ [] _ = Ret# ()
            go k (e : r) w = case k <# n of
              0# -> Ret# ()
              _ -> case writeArray# m k e w of Ret# _ -> go (k +# 1#) r w
         in go 0# es w
    )

-- | The element at a position. It fails outside of the bounds. The time does not depend on
-- the size.
(!) :: (Ix i) => Array i e -> i -> e
(!) arr@(Array l u n _) i = unsafeAt arr (safeIndex (l, u) n i)

unsafeAt :: Array i e -> Int -> e
unsafeAt (Array _ _ _ a) (I# k) = case indexArray# a k of Ret# e -> e

-- | The lowest and the highest position.
bounds :: Array i e -> (i, i)
bounds (Array l u _ _) = (l, u)

numElements :: Array i e -> Int
numElements (Array _ _ n _) = n

-- | All positions in order.
indices :: (Ix i) => Array i e -> [i]
indices (Array l u _ _) = range (l, u)

-- | All elements in order.
elems :: Array i e -> [e]
elems arr@(Array _ _ n _) = go 0
  where
    go k = if k >= n then [] else unsafeAt arr k : go (k + 1)

-- | All positions with their elements.
assocs :: (Ix i) => Array i e -> [(i, e)]
assocs arr = zip (indices arr) (elems arr)

copyOf :: (Ix i) => Array i e -> (Int -> MutArray# e -> World# -> Ret# ()) -> Array i e
copyOf arr@(Array l u n@(I# n#) a) fill = case newArray# n# arrEleBottom world# of
  Ret# m ->
    let copy k w = case k <# n# of
          0# -> Ret# ()
          _ -> case indexArray# a k of Ret# e -> case writeArray# m k e w of Ret# _ -> copy (k +# 1#) w
     in case copy 0# world# of
          Ret# _ -> case fill n m world# of Ret# _ -> Array l u n (unsafeFreeze# m)

-- | A copy with some elements replaced. The whole array is copied, so make many changes at
-- once, or in 'ST'.
--
-- >>> elems (listArray (0, 2) "abc" // [(1, 'x')])
-- "axc"
(//) :: (Ix i) => Array i e -> [(i, e)] -> Array i e
arr@(Array l u _ _) // ies =
  copyOf
    arr
    ( \n m w ->
        let go [] _ = Ret# ()
            go ((i, e) : r) w = case safeIndex (l, u) n i of I# k -> case writeArray# m k e w of Ret# _ -> go r w
         in go ies w
    )

accumInto :: (Ix i) => (e -> a -> e) -> (i, i) -> [(i, a)] -> Int -> MutArray# e -> World# -> Ret# ()
accumInto f b ies n m w = go ies w
  where
    go [] _ = Ret# ()
    go ((i, a) : r) w = case safeIndex b n i of
      I# k -> case readArray# m k w of
        Ret# old -> case f old a of !new -> case writeArray# m k new w of Ret# _ -> go r w

-- | Makes an array by adding up what falls on each position, from a first value.
--
-- >>> elems (accumArray (+) 0 (0, 3) [(1, 1), (3, 1), (1, 1)])
-- [0,2,0,1]
accumArray :: (Ix i) => (e -> a -> e) -> e -> (i, i) -> [(i, a)] -> Array i e
accumArray f z b ies = create b z (accumInto f b ies)

-- | A copy with values added to some elements.
accum :: (Ix i) => (e -> a -> e) -> Array i e -> [(i, a)] -> Array i e
accum f arr@(Array l u _ _) ies = copyOf arr (accumInto f (l, u) ies)

-- | An array that takes its elements from other positions of the first one.
ixmap :: (Ix i, Ix j) => (i, i) -> (i -> j) -> Array j e -> Array i e
ixmap b f arr = array b [(i, arr ! f i) | i <- range b]

instance Functor (Array i) where
  fmap f arr@(Array l u n@(I# n#) _) = case newArray# n# arrEleBottom world# of
    Ret# m ->
      let go k w = case k <# n# of
            0# -> Ret# ()
            _ -> case writeArray# m k (f (unsafeAt arr (I# k))) w of Ret# _ -> go (k +# 1#) w
       in case go 0# world# of Ret# _ -> Array l u n (unsafeFreeze# m)

instance Foldable (Array i) where
  foldr f z = foldr f z . elems
  length = numElements
  null a = numElements a == 0
  toList = elems

instance (Ix i) => Traversable (Array i) where
  traverse f arr = fmap (listArray (bounds arr)) (traverse f (elems arr))

instance (Ix i, Eq e) => Eq (Array i e) where
  a == b = bounds a == bounds b && elems a == elems b

instance (Ix i, Ord e) => Ord (Array i e) where
  compare a b = compare (assocs a) (assocs b)

instance (Ix a, Show a, Show b) => Show (Array a b) where
  showsPrec p a = showParen (p > 9) (showString "array " . showsPrec 11 (bounds a) . showChar ' ' . showsPrec 11 (assocs a))

instance (Ix a, Read a, Read b) => Read (Array a b) where
  readsPrec p = readParen (p > 9) (\r -> [(array b as, u) | ("array", s) <- lex r, (b, t) <- readsPrec 11 s, (as, u) <- readsPrec 11 t])

-- | Element types with a flat representation; every element takes a word.
class Unboxed e where
  uread# :: MutByteArray# -> Int# -> World# -> Ret# e
  uwrite# :: MutByteArray# -> Int# -> e -> World# -> Ret# ()
  uzero :: e
  uread# _ _ _ = Ret# uzero

instance Unboxed Int where
  uread# m k w = case readInt# m k w of Ret# x -> Ret# (I# x)
  uwrite# m k (I# x) w = writeInt# m k x w
  uzero = 0

instance Unboxed Word where
  uread# m k w = case readInt# m k w of Ret# x -> Ret# (W# (int2Word# x))
  uwrite# m k (W# x) w = writeInt# m k (word2Int# x) w
  uzero = 0

instance Unboxed Char where
  uread# m k w = case readInt# m k w of Ret# x -> Ret# (C# (chr# x))
  uwrite# m k (C# x) w = writeInt# m k (ord# x) w
  uzero = '\0'

instance Unboxed Bool where
  uread# m k w = case readInt# m k w of Ret# x -> Ret# (isTrue# x)
  uwrite# m k x w = case x of False -> writeInt# m k 0# w; True -> writeInt# m k 1# w
  uzero = False

instance Unboxed Double where
  uread# m k w = case readDoubleArr# m k w of Ret# x -> Ret# (D# x)
  uwrite# m k (D# x) w = writeDoubleArr# m k x w
  uzero = 0

instance Unboxed Float where
  uread# m k w = case readDoubleArr# m k w of Ret# x -> Ret# (F# (double2Float# x))
  uwrite# m k (F# x) w = writeDoubleArr# m k (float2Double# x) w
  uzero = 0

instance Unboxed Int8 where uread# m k w = case readInt# m k w of { Ret# x -> Ret# (I8# x) }; uwrite# m k (I8# x) w = writeInt# m k x w; uzero = 0

instance Unboxed Int16 where uread# m k w = case readInt# m k w of { Ret# x -> Ret# (I16# x) }; uwrite# m k (I16# x) w = writeInt# m k x w; uzero = 0

instance Unboxed Int32 where uread# m k w = case readInt# m k w of { Ret# x -> Ret# (I32# x) }; uwrite# m k (I32# x) w = writeInt# m k x w; uzero = 0

instance Unboxed Int64 where uread# m k w = case readInt# m k w of { Ret# x -> Ret# (I64# x) }; uwrite# m k (I64# x) w = writeInt# m k x w; uzero = 0

instance Unboxed Word8 where uread# m k w = case readInt# m k w of { Ret# x -> Ret# (W8# (int2Word# x)) }; uwrite# m k (W8# x) w = writeInt# m k (word2Int# x) w; uzero = 0

instance Unboxed Word16 where uread# m k w = case readInt# m k w of { Ret# x -> Ret# (W16# (int2Word# x)) }; uwrite# m k (W16# x) w = writeInt# m k (word2Int# x) w; uzero = 0

instance Unboxed Word32 where uread# m k w = case readInt# m k w of { Ret# x -> Ret# (W32# (int2Word# x)) }; uwrite# m k (W32# x) w = writeInt# m k (word2Int# x) w; uzero = 0

instance Unboxed Word64 where uread# m k w = case readInt# m k w of { Ret# x -> Ret# (W64# (int2Word# x)) }; uwrite# m k (W64# x) w = writeInt# m k (word2Int# x) w; uzero = 0

class IArray a e where
  iaBounds :: (Ix i) => a i e -> (i, i)
  iaSize :: (Ix i) => a i e -> Int
  iaAt :: (Ix i) => a i e -> Int -> e
  iaBuild :: (Ix i) => (i, i) -> [(Int, e)] -> a i e

  -- | Starts from the given element or copies the given array.
  iaAccum :: (Ix i) => (e -> x -> e) -> Either ((i, i), e) (a i e) -> [(Int, x)] -> a i e

instance IArray Array e where
  iaBounds = bounds
  iaSize = numElements
  iaAt = unsafeAt
  iaBuild b ies =
    create
      b
      arrEleBottom
      ( \_ m w ->
          let go [] _ = Ret# ()
              go ((I# k, e) : r) w = case writeArray# m k e w of Ret# _ -> go r w
           in go ies w
      )
  iaAccum f from ies = case from of Left (b, z) -> create b z fill; Right arr -> copyOf arr fill
    where
      fill _ m w = go ies w
        where
          go [] _ = Ret# ()
          go ((I# k, x) : r) w = case readArray# m k w of
            Ret# old -> case f old x of !new -> case writeArray# m k new w of Ret# _ -> go r w

instance (Unboxed e) => IArray UArray e where
  iaBounds (UArray l u _ _) = (l, u)
  iaSize (UArray _ _ n _) = n
  iaAt (UArray _ _ _ a) (I# k) = case uread# (unsafeThawBytes# a) k world# of Ret# e -> e
  iaBuild (l, u) ies = case safeWords (l, u) of
    n@(I# n#) -> case newBytes# (n# *# 8#) world# of
      Ret# m ->
        let go [] _ = Ret# ()
            go ((I# k, e) : r) w = case uwrite# m k e w of Ret# _ -> go r w
         in case go ies world# of Ret# _ -> UArray l u n (unsafeFreezeBytes# m)
  iaAccum f from ies = case from of
    Left ((l, u), z) -> go l u (safeWords (l, u)) (\_ _ -> Ret# z)
    Right (UArray l u n a) -> go l u n (\k w -> uread# (unsafeThawBytes# a) k w)
    where
      go l u n@(I# n#) first = case newBytes# (n# *# 8#) world# of
        Ret# m ->
          let start k w = case k <# n# of
                0# -> Ret# ()
                _ -> case first k w of Ret# e -> case uwrite# m k (argOf f e) w of Ret# _ -> start (k +# 1#) w
              fill [] _ = Ret# ()
              fill ((I# k, x) : r) w = case uread# m k w of
                Ret# old -> case uwrite# m k (f old x) w of Ret# _ -> fill r w
           in case start 0# world# of Ret# _ -> case fill ies world# of Ret# _ -> UArray l u n (unsafeFreezeBytes# m)

-- | Ties the type of an element to the function that combines elements.
argOf :: (e -> x -> e) -> e -> e
argOf _ e = e

iArray :: (IArray a e, Ix i) => (i, i) -> [(i, e)] -> a i e
iArray b ies = let n = safeRangeSize b in iaBuild b [(safeIndex b n i, e) | (i, e) <- ies]

iListArray :: (IArray a e, Ix i) => (i, i) -> [e] -> a i e
iListArray b es = iaBuild b (zip (enumFromTo 0 (safeRangeSize b - 1)) es)

iAt :: (IArray a e, Ix i) => a i e -> i -> e
iAt arr i = iaAt arr (safeIndex (iaBounds arr) (iaSize arr) i)

iIndices :: (IArray a e, Ix i) => a i e -> [i]
iIndices = range . iaBounds

iElems :: (IArray a e, Ix i) => a i e -> [e]
iElems arr = [iaAt arr k | k <- enumFromTo 0 (iaSize arr - 1)]

iAssocs :: (IArray a e, Ix i) => a i e -> [(i, e)]
iAssocs arr = zip (iIndices arr) (iElems arr)

iUpdate :: (IArray a e, Ix i) => a i e -> [(i, e)] -> a i e
iUpdate arr ies = iAccum (\_ x -> x) arr ies

iAccum :: (IArray a e, Ix i) => (e -> x -> e) -> a i e -> [(i, x)] -> a i e
iAccum f arr ies = iaAccum f (Right arr) [(safeIndex (iaBounds arr) (iaSize arr) i, x) | (i, x) <- ies]

iAccumArray :: (IArray a e, Ix i) => (e -> x -> e) -> e -> (i, i) -> [(i, x)] -> a i e
iAccumArray f z b ies = let n = safeRangeSize b in iaAccum f (Left (b, z)) [(safeIndex b n i, x) | (i, x) <- ies]

amap :: (IArray a e', IArray a e, Ix i) => (e' -> e) -> a i e' -> a i e
amap f arr = iListArray (iaBounds arr) (map f (iElems arr))

iIxmap :: (IArray a e, Ix i, Ix j) => (i, i) -> (i -> j) -> a j e -> a i e
iIxmap b f arr = iArray b [(i, iAt arr (f i)) | i <- range b]

instance (Ix i, Eq e, IArray UArray e) => Eq (UArray i e) where
  a == b = iaBounds a == iaBounds b && iElems a == iElems b

instance (Ix i, Ord e, IArray UArray e) => Ord (UArray i e) where
  compare a b = compare (iAssocs a) (iAssocs b)

instance (Ix i, Show i, Show e, IArray UArray e) => Show (UArray i e) where
  showsPrec p a = showParen (p > 9) (showString "array " . showsPrec 11 (iaBounds a) . showChar ' ' . showsPrec 11 (iAssocs a))

-- | Arrays that can be changed, with the monad where that happens.
class (Monad m) => MArray a e m where
  -- | The lowest and the highest position.
  getBounds :: (Ix i) => a i e -> m (i, i)

  getNumElements :: (Ix i) => a i e -> m Int

  -- | Makes an array with the same value everywhere.
  newArray :: (Ix i) => (i, i) -> e -> m (a i e)

  -- | Makes an array without values of its own; zeros for plain numbers.
  newArray_ :: (Ix i) => (i, i) -> m (a i e)

  unsafeRead :: (Ix i) => a i e -> Int -> m e
  unsafeWrite :: (Ix i) => a i e -> Int -> e -> m ()
  newArray_ b = newArray b arrEleBottom

instance MArray (STArray s) e (ST s) where
  getBounds (STArray l u _ _) = return (l, u)
  getNumElements (STArray _ _ n _) = return n
  newArray (l, u) x = ST (\w -> case safeRangeSize (l, u) of n@(I# n#) -> case newArray# n# x w of Ret# m -> Ret# (STArray l u n m))
  unsafeRead (STArray _ _ _ m) (I# k) = ST (\w -> readArray# m k w)
  unsafeWrite (STArray _ _ _ m) (I# k) x = ST (\w -> writeArray# m k x w)

instance (Unboxed e) => MArray (STUArray s) e (ST s) where
  getBounds (STUArray l u _ _) = return (l, u)
  getNumElements (STUArray _ _ n _) = return n
  newArray (l, u) x =
    ST
      ( \w -> case safeWords (l, u) of
          n@(I# n#) -> case newBytes# (n# *# 8#) w of
            Ret# m ->
              let go k w = case k <# n# of
                    0# -> Ret# ()
                    _ -> case uwrite# m k x w of Ret# _ -> go (k +# 1#) w
               in case go 0# w of Ret# _ -> Ret# (STUArray l u n m)
      )
  newArray_ b = newArray b uzero
  unsafeRead (STUArray _ _ _ m) (I# k) = ST (\w -> uread# m k w)
  unsafeWrite (STUArray _ _ _ m) (I# k) x = ST (\w -> uwrite# m k x w)

stToIO' :: ST RealWorld a -> IO a
stToIO' = unsafeSTToIO

instance MArray IOArray e IO where
  getBounds (IOArray a) = stToIO' (getBounds a)
  getNumElements (IOArray a) = stToIO' (getNumElements a)
  newArray b x = fmap IOArray (stToIO' (newArray b x))
  unsafeRead (IOArray a) k = stToIO' (unsafeRead a k)
  unsafeWrite (IOArray a) k x = stToIO' (unsafeWrite a k x)

instance (Unboxed e) => MArray IOUArray e IO where
  getBounds (IOUArray a) = stToIO' (getBounds a)
  getNumElements (IOUArray a) = stToIO' (getNumElements a)
  newArray b x = fmap IOUArray (stToIO' (newArray b x))
  newArray_ b = fmap IOUArray (stToIO' (newArray_ b))
  unsafeRead (IOUArray a) k = stToIO' (unsafeRead a k)
  unsafeWrite (IOUArray a) k x = stToIO' (unsafeWrite a k x)

-- | The element at a position. It fails outside of the bounds.
readArray :: (MArray a e m, Ix i) => a i e -> i -> m e
readArray m i = getBounds m >>= \b -> getNumElements m >>= \n -> unsafeRead m (safeIndex b n i)

-- | Replaces the element at a position. It fails outside of the bounds.
writeArray :: (MArray a e m, Ix i) => a i e -> i -> e -> m ()
writeArray m i x = getBounds m >>= \b -> getNumElements m >>= \n -> unsafeWrite m (safeIndex b n i) x

-- | Changes the element at a position and evaluates it.
modifyArray' :: (MArray a e m, Ix i) => a i e -> i -> (e -> e) -> m ()
-- | Changes the element at a position. The result is not evaluated.
modifyArray :: (MArray a e m, Ix i) => a i e -> i -> (e -> e) -> m ()
modifyArray m i f = readArray m i >>= \x -> writeArray m i (f x)
modifyArray' m i f = readArray m i >>= \x -> let x' = f x in x' `seq` writeArray m i x'

-- | Makes an array from its elements in order.
newListArray :: (MArray a e m, Ix i) => (i, i) -> [e] -> m (a i e)
newListArray b es =
  newArray_ b >>= \m ->
    let n = safeRangeSize b
        go _ [] = return ()
        go k (x : r)
          | k == n = return ()
          | otherwise = unsafeWrite m k x >> go (k + 1) r
     in go 0 es >> return m

-- | Makes an array with an action that gives each element.
newGenArray :: (MArray a e m, Ix i) => (i, i) -> (i -> m e) -> m (a i e)
newGenArray b f = newArray_ b >>= \m -> mapM_ (\(k, i) -> f i >>= unsafeWrite m k) (zip (enumFrom 0) (range b)) >> return m

-- | All elements in order, read now.
getElems :: (MArray a e m, Ix i) => a i e -> m [e]
getElems m = getNumElements m >>= \n -> mapM (unsafeRead m) (enumFromTo 0 (n - 1))

-- | All positions with their elements, read now.
getAssocs :: (MArray a e m, Ix i) => a i e -> m [(i, e)]
getAssocs m = getBounds m >>= \b -> getElems m >>= \es -> return (zip (range b) es)

mapArray :: (MArray a e' m, MArray a e m, Ix i) => (e' -> e) -> a i e' -> m (a i e)
mapArray f m =
  getBounds m >>= \b ->
    getNumElements m >>= \n ->
      newArray_ b >>= \r ->
        mapM_ (\k -> unsafeRead m k >>= \x -> unsafeWrite r k (f x)) (enumFromTo 0 (n - 1)) >> return r

-- | The same array as one that does not change, without a copy. The old one must not be
-- changed after that.
unsafeFreeze :: (Ix i, MArray a e m, IArray b e) => a i e -> m (b i e)
-- | A copy that does not change.
freeze :: (Ix i, MArray a e m, IArray b e) => a i e -> m (b i e)
freeze m = getBounds m >>= \b -> getElems m >>= \es -> return $! iListArray b es
unsafeFreeze = freeze

-- | The same array as one that can be changed, without a copy. The old one must not be used
-- after that.
unsafeThaw :: (Ix i, IArray a e, MArray b e m) => a i e -> m (b i e)
-- | A copy that can be changed.
thaw :: (Ix i, IArray a e, MArray b e m) => a i e -> m (b i e)
thaw arr = newListArray (iaBounds arr) (iElems arr)
unsafeThaw = thaw

-- | Fills an array in 'ST' and gives it without a copy.
runSTArray :: (forall s. ST s (STArray s i e)) -> Array i e
runSTArray st = runST (st >>= \(STArray l u n m) -> return (Array l u n (unsafeFreeze# m)))

-- | Like 'runSTArray', for plain numbers and characters.
runSTUArray :: (forall s. ST s (STUArray s i e)) -> UArray i e
runSTUArray st = runST (st >>= \(STUArray l u n m) -> return (UArray l u n (unsafeFreezeBytes# m)))
