{-# LANGUAGE CPP, GeneralizedNewtypeDeriving #-}

-- | The number types of C, as they are on 64-bit Linux and macOS.
module Foreign.C.Types (CChar(..), CSChar(..), CUChar(..), CShort(..), CUShort(..), CInt(..), CUInt(..), CLong(..), CULong(..), CPtrdiff(..), CSize(..), CWchar(..), CSigAtomic(..), CLLong(..), CULLong(..), CBool(..), CIntPtr(..), CUIntPtr(..), CIntMax(..), CUIntMax(..), CClock(..), CTime(..), CUSeconds(..), CSUSeconds(..), CFloat(..), CDouble(..), CFile, CFpos, CJmpBuf) where
import Data.Bits
import Data.Int
import Data.Word
import Shsc.Base (Ix)
import Shsc.Foreign (Storable)

#if defined(aarch64_HOST_ARCH) && defined(linux_HOST_OS)
newtype CChar = CChar Word8 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
#else
newtype CChar = CChar Int8 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
#endif
newtype CSChar = CSChar Int8 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)

-- | @unsigned char@
newtype CUChar = CUChar Word8 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)

-- | @short@
newtype CShort = CShort Int16 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)

-- | @unsigned short@
newtype CUShort = CUShort Word16 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)

-- | @int@
newtype CInt = CInt Int32 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)

-- | @unsigned int@
newtype CUInt = CUInt Word32 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)

-- | @long@
newtype CLong = CLong Int64 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)

-- | @unsigned long@
newtype CULong = CULong Word64 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype CPtrdiff = CPtrdiff Int64 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)

-- | @size_t@
newtype CSize = CSize Word64 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
#if defined(aarch64_HOST_ARCH) && defined(linux_HOST_OS)
newtype CWchar = CWchar Word32 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
#else
newtype CWchar = CWchar Int32 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
#endif
newtype CSigAtomic = CSigAtomic Int32 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)

-- | @long long@
newtype CLLong = CLLong Int64 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)

-- | @unsigned long long@
newtype CULLong = CULLong Word64 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)

-- | @bool@
newtype CBool = CBool Word8 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype CIntPtr = CIntPtr Int64 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype CUIntPtr = CUIntPtr Word64 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype CIntMax = CIntMax Int64 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype CUIntMax = CUIntMax Word64 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype CClock = CClock Int64 deriving newtype (Eq, Ord, Num, Enum, Real, Storable, Show, Read)
newtype CTime = CTime Int64 deriving newtype (Eq, Ord, Num, Enum, Real, Storable, Show, Read)
newtype CUSeconds = CUSeconds Word32 deriving newtype (Eq, Ord, Num, Enum, Real, Storable, Show, Read)
newtype CSUSeconds = CSUSeconds Int64 deriving newtype (Eq, Ord, Num, Enum, Real, Storable, Show, Read)

-- | @float@
newtype CFloat = CFloat Float deriving newtype (Eq, Ord, Num, Enum, Real, Fractional, Floating, RealFrac, RealFloat, Storable, Show, Read)

-- | @double@
newtype CDouble = CDouble Double deriving newtype (Eq, Ord, Num, Enum, Real, Fractional, Floating, RealFrac, RealFloat, Storable, Show, Read)
data CFile = CFile
data CFpos = CFpos
data CJmpBuf = CJmpBuf
