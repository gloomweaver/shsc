{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Foreign.Ptr (Ptr, nullPtr, castPtr, plusPtr, alignPtr, minusPtr, FunPtr, nullFunPtr, castFunPtr, castFunPtrToPtr, castPtrToFunPtr, freeHaskellFunPtr, IntPtr (..), ptrToIntPtr, intPtrToPtr, WordPtr (..), ptrToWordPtr, wordPtrToPtr) where

import Data.Bits
import Shsc.Foreign

newtype IntPtr = IntPtr Int deriving newtype (Storable, Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded)

newtype WordPtr = WordPtr Word deriving newtype (Storable, Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded)

instance Show IntPtr where showsPrec p (IntPtr n) = showParen (p > 10) (showString "IntPtr " . showsPrec 11 n)

instance Show WordPtr where showsPrec p (WordPtr n) = showParen (p > 10) (showString "WordPtr " . showsPrec 11 n)

instance Read IntPtr where readsPrec p s = [(IntPtr n, r) | (n, r) <- readsPrec p s]

instance Read WordPtr where readsPrec p s = [(WordPtr n, r) | (n, r) <- readsPrec p s]

ptrToIntPtr :: Ptr a -> IntPtr
ptrToIntPtr p = IntPtr (p `minusPtr` nullPtr)

intPtrToPtr :: IntPtr -> Ptr a
intPtrToPtr (IntPtr n) = nullPtr `plusPtr` n

ptrToWordPtr :: Ptr a -> WordPtr
ptrToWordPtr p = WordPtr (fromIntegral (p `minusPtr` nullPtr))

wordPtrToPtr :: WordPtr -> Ptr a
wordPtrToPtr (WordPtr n) = nullPtr `plusPtr` fromIntegral n
