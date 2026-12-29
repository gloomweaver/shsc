{-# LANGUAGE CPP, GeneralizedNewtypeDeriving #-}
module System.Posix.Types (CDev(..), CIno(..), CMode(..), COff(..), CPid(..), CSsize(..), CGid(..), CNlink(..), CUid(..), CTcflag(..), CRLim(..), CBlkSize(..), CBlkCnt(..), CClockId(..), CFsBlkCnt(..), CFsFilCnt(..), CId(..), CKey(..), CSocklen(..), CNfds(..), Fd(..), CCc(..), CSpeed(..), ByteCount, ClockTick, EpochTime, DeviceID, FileID, FileMode, ProcessID, UserID, GroupID, FileOffset, LinkCount, ProcessGroupID, Limit) where
import Data.Bits
import Data.Int
import Data.Word
import Foreign.C.Types
import Shsc.Base (Ix)
import Shsc.Foreign (Storable)

newtype CDev = CDev Word64 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype CIno = CIno Word64 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype CMode = CMode Word32 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype COff = COff Int64 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype CPid = CPid Int32 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype CSsize = CSsize Int64 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype CGid = CGid Word32 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
#if defined(x86_64_HOST_ARCH)
newtype CNlink = CNlink Word64 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
#else
newtype CNlink = CNlink Word32 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
#endif
newtype CUid = CUid Word32 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype CTcflag = CTcflag Word32 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype CRLim = CRLim Word64 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
#if defined(x86_64_HOST_ARCH)
newtype CBlkSize = CBlkSize Int64 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
#else
newtype CBlkSize = CBlkSize Int32 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
#endif
newtype CBlkCnt = CBlkCnt Int64 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype CClockId = CClockId Int32 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype CFsBlkCnt = CFsBlkCnt Word64 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype CFsFilCnt = CFsFilCnt Word64 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype CId = CId Word32 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype CKey = CKey Int32 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype CSocklen = CSocklen Word32 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype CNfds = CNfds Word64 deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype Fd = Fd CInt deriving newtype (Eq, Ord, Num, Enum, Real, Integral, Bits, FiniteBits, Bounded, Storable, Show, Read, Ix)
newtype CCc = CCc Word8 deriving newtype (Eq, Ord, Num, Enum, Real, Storable, Show, Read)
newtype CSpeed = CSpeed Word32 deriving newtype (Eq, Ord, Num, Enum, Real, Storable, Show, Read)
type ByteCount = CSize
type ClockTick = CClock
type EpochTime = CTime
type DeviceID = CDev
type FileID = CIno
type FileMode = CMode
type ProcessID = CPid
type UserID = CUid
type GroupID = CGid
type FileOffset = COff
type LinkCount = CNlink
type ProcessGroupID = CPid
type Limit = CLong
