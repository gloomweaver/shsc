{-# LANGUAGE MagicHash #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | Pointers, memory outside of the heap, and what C calls need. The modules
-- under `Foreign` re-export from here.
module Shsc.Foreign where

import Data.Bits
import Numeric (showHex)
import Shsc.Base
import Shsc.Conc (childHandler)
import Shsc.Sized

foreign import prim "int_add" plusAddr# :: Addr# -> Int# -> Addr#

foreign import prim "int_sub" minusAddr# :: Addr# -> Addr# -> Int#

foreign import prim "int_eq" eqAddr# :: Addr# -> Addr# -> Int#

foreign import prim "word_lt" ltAddr# :: Addr# -> Addr# -> Int#

foreign import prim "word_le" leAddr# :: Addr# -> Addr# -> Int#

foreign import prim "cast" addr2Int# :: Addr# -> Int#

foreign import prim "cast" int2Addr# :: Int# -> Addr#

foreign import prim "unsafe_coerce" bytesAddr# :: MutByteArray# -> Addr#

foreign import prim "addr_read_i8" readI8# :: Addr# -> Int# -> World# -> Ret# Int#

foreign import prim "addr_read_u8" readU8# :: Addr# -> Int# -> World# -> Ret# Int#

foreign import prim "addr_read_i16" readI16# :: Addr# -> Int# -> World# -> Ret# Int#

foreign import prim "addr_read_u16" readU16# :: Addr# -> Int# -> World# -> Ret# Int#

foreign import prim "addr_read_i32" readI32# :: Addr# -> Int# -> World# -> Ret# Int#

foreign import prim "addr_read_u32" readU32# :: Addr# -> Int# -> World# -> Ret# Int#

foreign import prim "addr_read_64" readI64# :: Addr# -> Int# -> World# -> Ret# Int#

foreign import prim "addr_read_64" readF64# :: Addr# -> Int# -> World# -> Ret# Double#

foreign import prim "addr_read_f32" readF32# :: Addr# -> Int# -> World# -> Ret# Float#

foreign import prim "addr_write_8" write8# :: Addr# -> Int# -> Int# -> World# -> Ret# ()

foreign import prim "addr_write_16" write16# :: Addr# -> Int# -> Int# -> World# -> Ret# ()

foreign import prim "addr_write_32" write32# :: Addr# -> Int# -> Int# -> World# -> Ret# ()

foreign import prim "addr_write_64" write64# :: Addr# -> Int# -> Int# -> World# -> Ret# ()

foreign import prim "addr_write_64" writeF64# :: Addr# -> Int# -> Double# -> World# -> Ret# ()

foreign import prim "addr_write_f32" writeF32# :: Addr# -> Int# -> Float# -> World# -> Ret# ()

foreign import prim "touch" touch# :: MutByteArray# -> World# -> Ret# ()

foreign import prim "c:hs_set_errno" setErrno# :: Int# -> World# -> Ret# Int#

foreign import prim "c:hs_new_stable_ptr" newStablePtr# :: a -> World# -> Ret# Addr#

foreign import prim "c:hs_deref_stable_ptr" deRefStablePtr# :: Addr# -> World# -> Ret# a

foreign import prim "c:hs_free_stable_ptr" freeStablePtr# :: Addr# -> World# -> Ret# Int#

foreign import prim "c:hs_free_fun_ptr" freeFunPtr# :: Addr# -> World# -> Ret# Int#

foreign import prim "c:hs_add_finalizer" addFinalizer# :: MutByteArray# -> Addr# -> Addr# -> Addr# -> Int# -> (World# -> Ret# ()) -> World# -> Ret# Int#

foreign import prim "c:hs_finalize" finalize# :: MutByteArray# -> World# -> Ret# Int#

foreign import prim "c:hs_new_pinned" newPinned# :: Int# -> Int# -> World# -> Ret# MutByteArray#

unit# :: Ret# Int# -> Ret# ()
unit# r = case r of Ret# _ -> Ret# ()

------------------------------------------------------------------------------
-- Pointers

-- | An address in memory of a value of this type. Nothing checks that it is one.
data Ptr a = Ptr Addr#

-- | The address of a C function.
data FunPtr a = FunPtr Addr#

instance Eq (Ptr a) where Ptr a == Ptr b = isTrue# (eqAddr# a b)

instance Ord (Ptr a) where
  compare (Ptr a) (Ptr b) = if isTrue# (ltAddr# a b) then LT else if isTrue# (eqAddr# a b) then EQ else GT

instance Show (Ptr a) where showsPrec _ (Ptr a) = showAddr (I# (addr2Int# a))

instance Eq (FunPtr a) where FunPtr a == FunPtr b = isTrue# (eqAddr# a b)

instance Ord (FunPtr a) where compare a b = compare (castFunPtrToPtr a) (castFunPtrToPtr b)

instance Show (FunPtr a) where showsPrec p f = showsPrec p (castFunPtrToPtr f)

showAddr :: Int -> ShowS
showAddr (I# n) = let s = showHex (W# (int2Word# n)) "" in showString "0x" . showString (replicate (16 - length s) '0') . showString s

-- | The address that stands for nothing, @NULL@ in C.
nullPtr :: Ptr a
nullPtr = Ptr (int2Addr# 0#)

-- | The same address, for another type.
castPtr :: Ptr a -> Ptr b
castPtr (Ptr a) = Ptr a

-- | The address this many /bytes/ further. For elements use 'advancePtr'.
plusPtr :: Ptr a -> Int -> Ptr b
plusPtr (Ptr a) (I# n) = Ptr (plusAddr# a n)

-- | The distance of two addresses in bytes.
minusPtr :: Ptr a -> Ptr b -> Int
minusPtr (Ptr a) (Ptr b) = I# (minusAddr# a b)

-- | The next address that is a multiple of the number.
alignPtr :: Ptr a -> Int -> Ptr a
alignPtr p@(Ptr a) n = case I# (addr2Int# a) `mod` n of
  0 -> p
  r -> p `plusPtr` (n - r)

-- | The function address that stands for nothing.
nullFunPtr :: FunPtr a
nullFunPtr = FunPtr (int2Addr# 0#)

-- | The same function address, for another type.
castFunPtr :: FunPtr a -> FunPtr b
castFunPtr (FunPtr a) = FunPtr a

-- | A function address as a plain one.
castFunPtrToPtr :: FunPtr a -> Ptr b
castFunPtrToPtr (FunPtr a) = Ptr a

-- | A plain address as that of a function.
castPtrToFunPtr :: Ptr a -> FunPtr b
castPtrToFunPtr (Ptr a) = FunPtr a

-- | Frees a function that was made for C with a @"wrapper"@ import.
freeHaskellFunPtr :: FunPtr a -> IO ()
freeHaskellFunPtr (FunPtr a) = IO (\w -> unit# (freeFunPtr# a w))

-- | A Haskell value in a form that C can keep and hand back.
data StablePtr a = StablePtr Addr#

instance Eq (StablePtr a) where StablePtr a == StablePtr b = isTrue# (eqAddr# a b)

-- | Makes one. The value stays alive until 'freeStablePtr'.
newStablePtr :: a -> IO (StablePtr a)
newStablePtr x = IO (\w -> case newStablePtr# x w of Ret# a -> Ret# (StablePtr a))

-- | The value it stands for.
deRefStablePtr :: StablePtr a -> IO a
deRefStablePtr (StablePtr a) = IO (\w -> deRefStablePtr# a w)

-- | Gives it up. It must not be used after that.
freeStablePtr :: StablePtr a -> IO ()
freeStablePtr (StablePtr a) = IO (\w -> unit# (freeStablePtr# a w))

castStablePtrToPtr :: StablePtr a -> Ptr ()
castStablePtrToPtr (StablePtr a) = Ptr a

castPtrToStablePtr :: Ptr () -> StablePtr a
castPtrToStablePtr (Ptr a) = StablePtr a

------------------------------------------------------------------------------
-- Values in memory

-- | Types with a fixed layout in memory, as C sees them.
class Storable a where
  {-# MINIMAL sizeOf, alignment, (peek | peekElemOff | peekByteOff), (poke | pokeElemOff | pokeByteOff) #-}

  -- | The size in bytes. The argument is not evaluated.
  --
  -- >>> sizeOf (0 :: CInt)
  -- 4
  sizeOf :: a -> Int

  -- | What the address has to be a multiple of. The argument is not evaluated.
  alignment :: a -> Int

  -- | Reads the element at a position, counted from 0.
  peekElemOff :: Ptr a -> Int -> IO a

  -- | Writes the element at a position, counted from 0.
  pokeElemOff :: Ptr a -> Int -> a -> IO ()

  -- | Reads a value this many bytes further.
  peekByteOff :: Ptr b -> Int -> IO a

  -- | Writes a value this many bytes further.
  pokeByteOff :: Ptr b -> Int -> a -> IO ()

  -- | Reads a value from memory.
  peek :: Ptr a -> IO a

  -- | Writes a value to memory.
  poke :: Ptr a -> a -> IO ()

  peekElemOff p i = r
    where
      r = peekByteOff p (i * sizeOf (result r))
      result :: IO x -> x
      result _ = undefined
  pokeElemOff p i x = pokeByteOff p (i * sizeOf x) x
  peekByteOff p i = peek (p `plusPtr` i)
  pokeByteOff p i = poke (p `plusPtr` i)
  peek p = peekElemOff p 0
  poke p = pokeElemOff p 0

instance Storable Int where
  sizeOf _ = 8
  alignment _ = 8
  peek (Ptr p) = IO (\w -> case readI64# p 0# w of Ret# x -> Ret# (I# x))
  poke (Ptr p) (I# x) = IO (write64# p 0# x)

instance Storable Word where
  sizeOf _ = 8
  alignment _ = 8
  peek (Ptr p) = IO (\w -> case readI64# p 0# w of Ret# x -> Ret# (W# (int2Word# x)))
  poke (Ptr p) (W# x) = IO (write64# p 0# (word2Int# x))

instance Storable Int8 where
  sizeOf _ = 1
  alignment _ = 1
  peek (Ptr p) = IO (\w -> case readI8# p 0# w of Ret# x -> Ret# (I8# x))
  poke (Ptr p) (I8# x) = IO (write8# p 0# x)

instance Storable Int16 where
  sizeOf _ = 2
  alignment _ = 2
  peek (Ptr p) = IO (\w -> case readI16# p 0# w of Ret# x -> Ret# (I16# x))
  poke (Ptr p) (I16# x) = IO (write16# p 0# x)

instance Storable Int32 where
  sizeOf _ = 4
  alignment _ = 4
  peek (Ptr p) = IO (\w -> case readI32# p 0# w of Ret# x -> Ret# (I32# x))
  poke (Ptr p) (I32# x) = IO (write32# p 0# x)

instance Storable Int64 where
  sizeOf _ = 8
  alignment _ = 8
  peek (Ptr p) = IO (\w -> case readI64# p 0# w of Ret# x -> Ret# (I64# x))
  poke (Ptr p) (I64# x) = IO (write64# p 0# x)

instance Storable Word8 where
  sizeOf _ = 1
  alignment _ = 1
  peek (Ptr p) = IO (\w -> case readU8# p 0# w of Ret# x -> Ret# (W8# (int2Word# x)))
  poke (Ptr p) (W8# x) = IO (write8# p 0# (word2Int# x))

instance Storable Word16 where
  sizeOf _ = 2
  alignment _ = 2
  peek (Ptr p) = IO (\w -> case readU16# p 0# w of Ret# x -> Ret# (W16# (int2Word# x)))
  poke (Ptr p) (W16# x) = IO (write16# p 0# (word2Int# x))

instance Storable Word32 where
  sizeOf _ = 4
  alignment _ = 4
  peek (Ptr p) = IO (\w -> case readU32# p 0# w of Ret# x -> Ret# (W32# (int2Word# x)))
  poke (Ptr p) (W32# x) = IO (write32# p 0# (word2Int# x))

instance Storable Word64 where
  sizeOf _ = 8
  alignment _ = 8
  peek (Ptr p) = IO (\w -> case readI64# p 0# w of Ret# x -> Ret# (W64# (int2Word# x)))
  poke (Ptr p) (W64# x) = IO (write64# p 0# (word2Int# x))

instance Storable Double where
  sizeOf _ = 8
  alignment _ = 8
  peek (Ptr p) = IO (\w -> case readF64# p 0# w of Ret# x -> Ret# (D# x))
  poke (Ptr p) (D# x) = IO (writeF64# p 0# x)

instance Storable Float where
  sizeOf _ = 4
  alignment _ = 4
  peek (Ptr p) = IO (\w -> case readF32# p 0# w of Ret# x -> Ret# (F# x))
  poke (Ptr p) (F# x) = IO (writeF32# p 0# x)

instance Storable Char where
  sizeOf _ = 4
  alignment _ = 4
  peek (Ptr p) = IO (\w -> case readI32# p 0# w of Ret# x -> Ret# (C# (chr# x)))
  poke (Ptr p) (C# x) = IO (write32# p 0# (ord# x))

instance Storable Bool where
  sizeOf _ = 4
  alignment _ = 4
  peek p = fmap (/= (0 :: Int32)) (peek (castPtr p))
  poke p x = poke (castPtr p) (if x then 1 else 0 :: Int32)

instance Storable () where
  sizeOf _ = 0
  alignment _ = 1
  peek _ = return ()
  poke _ _ = return ()

instance Storable (Ptr a) where
  sizeOf _ = 8
  alignment _ = 8
  peek (Ptr p) = IO (\w -> case readI64# p 0# w of Ret# x -> Ret# (Ptr (int2Addr# x)))
  poke (Ptr p) (Ptr x) = IO (write64# p 0# (addr2Int# x))

instance Storable (FunPtr a) where
  sizeOf _ = 8
  alignment _ = 8
  peek p = fmap castPtrToFunPtr (peek (castPtr p))
  poke p x = poke (castPtr p) (castFunPtrToPtr x)

instance Storable (StablePtr a) where
  sizeOf _ = 8
  alignment _ = 8
  peek p = fmap castPtrToStablePtr (peek (castPtr p))
  poke p x = poke (castPtr p) (castStablePtrToPtr x)

instance (Storable a, Integral a) => Storable (Ratio a) where
  sizeOf x = 2 * sizeOf (part x)
  alignment x = alignment (part x)
  peek p = let q = castPtr p :: Ptr a in peek q >>= \r -> peekElemOff q 1 >>= \i -> return (r % i)
  poke p x = let q = castPtr p :: Ptr a in poke q (numerator x) >> pokeElemOff q 1 (denominator x)

part :: Ratio a -> a
part _ = undefined

------------------------------------------------------------------------------
-- Allocation

foreign import ccall "malloc" c_malloc :: Word -> IO (Ptr a)

foreign import ccall "calloc" c_calloc :: Word -> Word -> IO (Ptr a)

foreign import ccall "realloc" c_realloc :: Ptr a -> Word -> IO (Ptr b)

-- | Frees memory from 'malloc' and its relatives. Memory from 'alloca' frees itself.
foreign import ccall "free" free :: Ptr a -> IO ()

-- | 'free' as a finalizer for 'newForeignPtr'.
foreign import ccall "&free" finalizerFree :: FinalizerPtr a

foreign import ccall "memcpy" c_memcpy :: Ptr a -> Ptr a -> Word -> IO (Ptr ())

foreign import ccall "memmove" c_memmove :: Ptr a -> Ptr a -> Word -> IO (Ptr ())

foreign import ccall "memset" c_memset :: Ptr a -> Int32 -> Word -> IO (Ptr ())

outOfMemory :: String -> IO a
outOfMemory f = ioError (IOError Nothing ResourceExhausted f "out of memory" Nothing Nothing)

failIfNull :: String -> IO (Ptr a) -> IO (Ptr a)
failIfNull name f = f >>= \p -> if p == nullPtr then outOfMemory name else return p

-- | Memory of this many bytes, filled with zeros. It has to be freed with 'free'.
callocBytes :: Int -> IO (Ptr a)
-- | Memory of this many bytes, with anything in it. It has to be freed with 'free'.
mallocBytes :: Int -> IO (Ptr a)
mallocBytes n = failIfNull "malloc" (c_malloc (fromIntegral (max 1 n)))
callocBytes n = failIfNull "calloc" (c_calloc 1 (fromIntegral (max 1 n)))

-- | Changes the size of memory from 'malloc', which may move it.
reallocBytes :: Ptr a -> Int -> IO (Ptr a)
reallocBytes p 0 = free p >> return nullPtr
reallocBytes p n = failIfNull "realloc" (c_realloc p (fromIntegral n))

-- | Memory for one value, filled with zeros. It has to be freed with 'free'.
calloc :: forall a. (Storable a) => IO (Ptr a)
-- | Memory for one value, with anything in it. It has to be freed with 'free'.
malloc :: forall a. (Storable a) => IO (Ptr a)
malloc = mallocBytes (sizeOf (undefined :: a))
calloc = callocBytes (sizeOf (undefined :: a))

realloc :: forall a b. (Storable b) => Ptr a -> IO (Ptr b)
realloc p = failIfNull "realloc" (c_realloc p (fromIntegral (sizeOf (undefined :: b))))

-- | A byte array of the heap. It cannot move while this function runs, because
-- the array is on the stack until `touch#`.
allocaBytesAligned :: Int -> Int -> (Ptr a -> IO b) -> IO b
allocaBytesAligned n align f =
  IO
    ( \w -> case n + align of
        I# size -> case newBytes# size w of
          Ret# arr -> case unIO (f (alignPtr (Ptr (plusAddr# (bytesAddr# arr) 16#)) align)) w of
            Ret# r -> case touch# arr w of Ret# _ -> Ret# r
    )
{-# NOINLINE allocaBytesAligned #-}

-- | Memory of this many bytes that lasts only as long as the function runs.
allocaBytes :: Int -> (Ptr a -> IO b) -> IO b
allocaBytes n = allocaBytesAligned n 16

-- | Memory for one value that lasts only as long as the function runs. This is the usual way
-- to get a result that C writes to an address.
--
-- >>> alloca (\p -> do { poke p (5 :: Int); peek p })
-- 5
alloca :: forall a b. (Storable a) => (Ptr a -> IO b) -> IO b
alloca = allocaBytesAligned (sizeOf (undefined :: a)) (alignment (undefined :: a))

------------------------------------------------------------------------------
-- Foreign pointers

-- | A C function that cleans up when the memory is no longer used.
type FinalizerPtr a = FunPtr (Ptr a -> IO ())

type FinalizerEnvPtr env a = FunPtr (Ptr env -> Ptr a -> IO ())

-- | An address with functions that clean up when nothing refers to it any more.
data ForeignPtr a = ForeignPtr Addr# ForeignPtrContents

-- | The byte array is ours, or it is a key, which holds the number of the
-- runtime's entry for the finalizers. Those run when the key is gone.
data ForeignPtrContents
  = PlainForeignPtr MutByteArray#
  | FinalPtr
  | MallocPtr MutByteArray# MutByteArray#
  | PlainPtr MutByteArray#

instance Eq (ForeignPtr a) where a == b = unsafeForeignPtrToPtr a == unsafeForeignPtrToPtr b

instance Ord (ForeignPtr a) where compare a b = compare (unsafeForeignPtrToPtr a) (unsafeForeignPtrToPtr b)

instance Show (ForeignPtr a) where showsPrec p f = showsPrec p (unsafeForeignPtrToPtr f)

-- | A 'ForeignPtr' without a finalizer.
newForeignPtr_ :: Ptr a -> IO (ForeignPtr a)
newForeignPtr_ (Ptr a) = IO (\w -> case newBytes# 8# w of Ret# k -> Ret# (ForeignPtr a (PlainForeignPtr k)))

-- | Attaches a function that cleans up to an address.
newForeignPtr :: FinalizerPtr a -> Ptr a -> IO (ForeignPtr a)
newForeignPtr f p = newForeignPtr_ p >>= \fp -> addForeignPtrFinalizer f fp >> return fp

newForeignPtrEnv :: FinalizerEnvPtr env a -> Ptr env -> Ptr a -> IO (ForeignPtr a)
newForeignPtrEnv f e p = newForeignPtr_ p >>= \fp -> addForeignPtrFinalizerEnv f e fp >> return fp

withKey :: ForeignPtrContents -> (MutByteArray# -> World# -> Ret# Int#) -> IO ()
withKey c f = case c of
  PlainForeignPtr k -> IO (\w -> unit# (f k w))
  MallocPtr _ k -> IO (\w -> unit# (f k w))
  _ -> errorWithoutStackTrace "GHC.ForeignPtr: attempt to add a finalizer to a plain pointer or a final pointer"

-- | Attaches one more function, which runs before those that are there.
addForeignPtrFinalizer :: FinalizerPtr a -> ForeignPtr a -> IO ()
addForeignPtrFinalizer (FunPtr f) (ForeignPtr a c) = withKey c (\k -> addFinalizer# k f (int2Addr# 0#) a 0# (\_ -> Ret# ()))

addForeignPtrFinalizerEnv :: FinalizerEnvPtr env a -> Ptr env -> ForeignPtr a -> IO ()
addForeignPtrFinalizerEnv (FunPtr f) (Ptr e) (ForeignPtr a c) = withKey c (\k -> addFinalizer# k f e a 1# (\_ -> Ret# ()))

-- | For finalizers in Haskell. They run in a thread of their own.
addForeignPtrConcFinalizer :: ForeignPtr a -> IO () -> IO ()
addForeignPtrConcFinalizer (ForeignPtr a c) m =
  withKey c (\k -> addFinalizer# k (int2Addr# 0#) (int2Addr# 0#) a 0# (unIO (catchAny m childHandler)))

-- | Cleans up now. It must not be used after that.
finalizeForeignPtr :: ForeignPtr a -> IO ()
finalizeForeignPtr (ForeignPtr _ c) = case c of
  PlainForeignPtr k -> IO (\w -> unit# (finalize# k w))
  MallocPtr _ k -> IO (\w -> unit# (finalize# k w))
  _ -> return ()

-- | Keeps it alive up to this point.
touchForeignPtr :: ForeignPtr a -> IO ()
touchForeignPtr (ForeignPtr _ c) = touchContents c

touchContents :: ForeignPtrContents -> IO ()
touchContents c = case c of
  PlainPtr m -> IO (\w -> touch# m w)
  FinalPtr -> return ()
  PlainForeignPtr k -> IO (\w -> touch# k w)
  MallocPtr m k -> IO (\w -> case touch# m w of Ret# _ -> touch# k w)

unsafeWithForeignPtr :: ForeignPtr a -> (Ptr a -> IO b) -> IO b
-- | Uses the address, and keeps it alive until the function ends. The address must not be
-- used after that.
withForeignPtr :: ForeignPtr a -> (Ptr a -> IO b) -> IO b
withForeignPtr (ForeignPtr a c) f = f (Ptr a) >>= \r -> touchContents c >> return r
unsafeWithForeignPtr = withForeignPtr

unsafeForeignPtrToPtr :: ForeignPtr a -> Ptr a
unsafeForeignPtrToPtr (ForeignPtr a _) = Ptr a

-- | The same, for another type.
castForeignPtr :: ForeignPtr a -> ForeignPtr b
castForeignPtr (ForeignPtr a k) = ForeignPtr a k

plusForeignPtr :: ForeignPtr a -> Int -> ForeignPtr b
plusForeignPtr (ForeignPtr a k) (I# n) = ForeignPtr (plusAddr# a n) k

-- | Memory of the heap that does not move. The plain ones cannot have
-- finalizers.
mallocForeignPtrBytes, mallocPlainForeignPtrBytes :: Int -> IO (ForeignPtr a)
mallocForeignPtrBytes n = mallocForeignPtrAlignedBytes n 16
mallocPlainForeignPtrBytes n = mallocPlainForeignPtrAlignedBytes n 16

mallocForeignPtrAlignedBytes, mallocPlainForeignPtrAlignedBytes :: Int -> Int -> IO (ForeignPtr a)
mallocForeignPtrAlignedBytes n (I# align)
  | n < 0 = errorWithoutStackTrace "mallocForeignPtrBytes: size must be >= 0"
  | otherwise =
      IO
        ( \w -> case n of
            I# n# -> case newPinned# n# align w of
              Ret# m -> case newBytes# 8# w of Ret# k -> Ret# (ForeignPtr (plusAddr# (bytesAddr# m) 16#) (MallocPtr m k))
        )
mallocPlainForeignPtrAlignedBytes n (I# align)
  | n < 0 = errorWithoutStackTrace "mallocPlainForeignPtrBytes: size must be >= 0"
  | otherwise =
      IO (\w -> case n of I# n# -> case newPinned# n# align w of Ret# m -> Ret# (ForeignPtr (plusAddr# (bytesAddr# m) 16#) (PlainPtr m)))

mallocPlainForeignPtr :: forall a. (Storable a) => IO (ForeignPtr a)
mallocPlainForeignPtr = mallocPlainForeignPtrBytes (sizeOf (undefined :: a))

-- | Memory for one value that is freed by itself.
mallocForeignPtr :: forall a. (Storable a) => IO (ForeignPtr a)
mallocForeignPtr = mallocForeignPtrBytes (sizeOf (undefined :: a))

mallocForeignPtrArray0 :: forall a. (Storable a) => Int -> IO (ForeignPtr a)
-- | Memory for this many values that is freed by itself.
mallocForeignPtrArray :: forall a. (Storable a) => Int -> IO (ForeignPtr a)
mallocForeignPtrArray n = mallocForeignPtrBytes (n * sizeOf (undefined :: a))
mallocForeignPtrArray0 n = mallocForeignPtrArray (n + 1)

------------------------------------------------------------------------------
-- Arrays

mallocArray0, callocArray0 :: forall a. (Storable a) => Int -> IO (Ptr a)
-- | Memory for this many values, with anything in it. It has to be freed with 'free'.
mallocArray :: forall a. (Storable a) => Int -> IO (Ptr a)
mallocArray n = mallocBytes (n * sizeOf (undefined :: a))
mallocArray0 n = mallocArray (n + 1)

-- | Memory for this many values, filled with zeros. It has to be freed with 'free'.
callocArray :: forall a. (Storable a) => Int -> IO (Ptr a)
callocArray n = callocBytes (n * sizeOf (undefined :: a))

callocArray0 n = callocArray (n + 1)

allocaArray0 :: forall a b. (Storable a) => Int -> (Ptr a -> IO b) -> IO b
-- | Memory for this many values that lasts only as long as the function runs.
allocaArray :: forall a b. (Storable a) => Int -> (Ptr a -> IO b) -> IO b
allocaArray n = allocaBytesAligned (n * sizeOf (undefined :: a)) (alignment (undefined :: a))
allocaArray0 n = allocaArray (n + 1)

reallocArray0 :: forall a. (Storable a) => Ptr a -> Int -> IO (Ptr a)
-- | Changes the size of an array from 'mallocArray', which may move it.
reallocArray :: forall a. (Storable a) => Ptr a -> Int -> IO (Ptr a)
reallocArray p n = reallocBytes p (n * sizeOf (undefined :: a))
reallocArray0 p n = reallocArray p (n + 1)

-- | Reads this many values.
peekArray :: (Storable a) => Int -> Ptr a -> IO [a]
peekArray n p = go (n - 1) []
  where
    go i acc
      | i < 0 = return acc
      | otherwise = peekElemOff p i >>= \x -> go (i - 1) (x : acc)

-- | Reads values up to one that marks the end.
peekArray0 :: (Storable a, Eq a) => a -> Ptr a -> IO [a]
peekArray0 end p = lengthArray0 end p >>= \n -> peekArray n p

-- | Writes all elements of a list.
pokeArray :: (Storable a) => Ptr a -> [a] -> IO ()
pokeArray p = go 0
  where
    go _ [] = return ()
    go i (x : xs) = pokeElemOff p i x >> go (i + 1) xs

pokeArray0 :: (Storable a) => a -> Ptr a -> [a] -> IO ()
pokeArray0 end p xs = pokeArray p (xs ++ [end])

-- | Copies a list to new memory, which has to be freed with 'free'.
newArray :: (Storable a) => [a] -> IO (Ptr a)
newArray xs = mallocArray (length xs) >>= \p -> pokeArray p xs >> return p

newArray0 :: (Storable a) => a -> [a] -> IO (Ptr a)
newArray0 end xs = mallocArray0 (length xs) >>= \p -> pokeArray0 end p xs >> return p

-- | Copies a list to memory that lasts only as long as the function runs.
--
-- >>> withArray [1, 2, 3 :: CInt] (\p -> peekElemOff p 1)
-- 2
withArray :: (Storable a) => [a] -> (Ptr a -> IO b) -> IO b
withArray xs = withArrayLen xs . const

withArray0 :: (Storable a) => a -> [a] -> (Ptr a -> IO b) -> IO b
withArray0 end xs = withArrayLen0 end xs . const

-- | Like 'withArray', and the function also gets the length.
withArrayLen :: (Storable a) => [a] -> (Int -> Ptr a -> IO b) -> IO b
withArrayLen xs f = let n = length xs in allocaArray n (\p -> pokeArray p xs >> f n p)

withArrayLen0 :: (Storable a) => a -> [a] -> (Int -> Ptr a -> IO b) -> IO b
withArrayLen0 end xs f = let n = length xs in allocaArray0 n (\p -> pokeArray0 end p xs >> f n p)

-- | Like 'copyArray', also where they overlap.
moveArray :: forall a. (Storable a) => Ptr a -> Ptr a -> Int -> IO ()
-- | Copies this many values /to/ the first address /from/ the second. They must not overlap.
copyArray :: forall a. (Storable a) => Ptr a -> Ptr a -> Int -> IO ()
copyArray to from n = copyBytes to from (n * sizeOf (undefined :: a))
moveArray to from n = moveBytes to from (n * sizeOf (undefined :: a))

-- | The number of values before the one that marks the end.
lengthArray0 :: (Storable a, Eq a) => a -> Ptr a -> IO Int
lengthArray0 end p = go 0
  where
    go i = peekElemOff p i >>= \x -> if x == end then return i else go (i + 1)

-- | The address this many elements further.
advancePtr :: forall a. (Storable a) => Ptr a -> Int -> Ptr a
advancePtr p n = p `plusPtr` (n * sizeOf (undefined :: a))

------------------------------------------------------------------------------
-- Small helpers

-- | Puts a value into memory that lasts only as long as the function runs, for passing its
-- address to C.
--
-- >>> with (7 :: CInt) peek
-- 7
with :: (Storable a) => a -> (Ptr a -> IO b) -> IO b
with x f = alloca (\p -> poke p x >> f p)

-- | Puts a value into new memory, which has to be freed with 'free'.
new :: (Storable a) => a -> IO (Ptr a)
new x = malloc >>= \p -> poke p x >> return p

-- | 0 or 1.
fromBool :: (Num a) => Bool -> a
fromBool b = if b then 1 else 0

-- | Is the number not 0?
toBool :: (Eq a, Num a) => a -> Bool
toBool = (/= 0)

maybeNew :: (a -> IO (Ptr b)) -> Maybe a -> IO (Ptr b)
maybeNew = maybe (return nullPtr)

-- | Like the function it gets, but passes 'nullPtr' for 'Nothing'.
maybeWith :: (a -> (Ptr b -> IO c) -> IO c) -> Maybe a -> (Ptr b -> IO c) -> IO c
maybeWith = maybe ($ nullPtr)

-- | Uses an address, or gives 'Nothing' for 'nullPtr'.
maybePeek :: (Ptr a -> IO b) -> Ptr a -> IO (Maybe b)
maybePeek f p
  | p == nullPtr = return Nothing
  | otherwise = fmap Just (f p)

withMany :: (a -> (b -> res) -> res) -> [a] -> ([b] -> res) -> res
withMany _ [] f = f []
withMany g (x : xs) f = g x (\x' -> withMany g xs (\xs' -> f (x' : xs')))

-- | Like 'copyBytes', also where they overlap.
moveBytes :: Ptr a -> Ptr a -> Int -> IO ()
-- | Copies this many bytes /to/ the first address /from/ the second. They must not overlap.
copyBytes :: Ptr a -> Ptr a -> Int -> IO ()
copyBytes to from n = void (c_memcpy to from (fromIntegral n))
moveBytes to from n = void (c_memmove to from (fromIntegral n))

-- | Fills this many bytes with the same value.
fillBytes :: Ptr a -> Word8 -> Int -> IO ()
fillBytes p x n = void (c_memset p (fromIntegral x) (fromIntegral n))
