{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | GHC's primitive operations. Written by tools/gen-prim.py.
--
-- `(# State# s, a #)` is the same as our `Ret# a`, so most operations with an
-- effect are ours with another type. Arguments that only tell types apart, such
-- as the `s` of `State# s`, are dropped.
module GHC.Prim
  ( Int#,
    Word#,
    Char#,
    Double#,
    Float#,
    Addr#,
    Array#,
    ByteArray#,
    State#,
    RealWorld,
    MutVar#,
    MutableArray#,
    MutableByteArray#,
    SmallArray#,
    SmallMutableArray#,
    MVar#,
    TVar#,
    IOPort#,
    PromptTag#,
    ThreadId#,
    StablePtr#,
    StableName#,
    Weak#,
    Proxy#,
    Int8#,
    Int16#,
    Int32#,
    Int64#,
    Word8#,
    Word16#,
    Word32#,
    Word64#,
    BCO,
    Compact#,
    StackSnapshot#,
    TYPE,
    CONSTRAINT,
    FUN,
    (+#),
    (-#),
    (*#),
    quotInt#,
    remInt#,
    negateInt#,
    (==#),
    (/=#),
    (<#),
    (<=#),
    (>#),
    (>=#),
    andI#,
    orI#,
    xorI#,
    notI#,
    int2Word#,
    word2Int#,
    ord#,
    chr#,
    timesWord#,
    plusWord#,
    minusWord#,
    quotWord#,
    remWord#,
    eqWord#,
    ltWord#,
    leWord#,
    eqChar#,
    neChar#,
    ltChar#,
    leChar#,
    gtChar#,
    geChar#,
    (+##),
    (-##),
    (*##),
    (/##),
    negateDouble#,
    fabsDouble#,
    sqrtDouble#,
    (==##),
    (/=##),
    (<##),
    (<=##),
    (>##),
    (>=##),
    int2Double#,
    double2Int#,
    float2Double#,
    double2Float#,
    expDouble#,
    expm1Double#,
    logDouble#,
    log1pDouble#,
    sinDouble#,
    cosDouble#,
    tanDouble#,
    asinDouble#,
    acosDouble#,
    atanDouble#,
    sinhDouble#,
    coshDouble#,
    tanhDouble#,
    asinhDouble#,
    acoshDouble#,
    atanhDouble#,
    indexCharOffAddr#,
    raise#,
    dataToTag#,
    tagToEnum#,
    unsafeCoerce#,
    seq,
    coerce,
    plusAddr#,
    minusAddr#,
    eqAddr#,
    ltAddr#,
    leAddr#,
    addr2Int#,
    int2Addr#,
    and#,
    or#,
    xor#,
    not#,
    uncheckedShiftL#,
    uncheckedShiftRL#,
    shiftL#,
    shiftRL#,
    iShiftL#,
    iShiftRL#,
    iShiftRA#,
    uncheckedIShiftL#,
    uncheckedIShiftRA#,
    uncheckedIShiftRL#,
    gtWord#,
    geWord#,
    neWord#,
    addIntC#,
    subIntC#,
    mulIntMayOflo#,
    addWordC#,
    subWordC#,
    plusWord2#,
    timesWord2#,
    timesInt2#,
    quotRemInt#,
    quotRemWord#,
    quotRemWord2#,
    popCnt#,
    popCnt64#,
    popCnt8#,
    popCnt16#,
    popCnt32#,
    clz#,
    clz64#,
    clz8#,
    clz16#,
    clz32#,
    ctz#,
    ctz64#,
    ctz8#,
    ctz16#,
    ctz32#,
    byteSwap#,
    byteSwap64#,
    byteSwap16#,
    byteSwap32#,
    bitReverse#,
    bitReverse64#,
    bitReverse8#,
    bitReverse16#,
    bitReverse32#,
    pdep#,
    pdep64#,
    pdep8#,
    pdep16#,
    pdep32#,
    pext#,
    pext64#,
    pext8#,
    pext16#,
    pext32#,
    narrow8Int#,
    narrow8Word#,
    narrow16Int#,
    narrow16Word#,
    narrow32Int#,
    narrow32Word#,
    intToInt8#,
    int8ToInt#,
    wordToWord8#,
    word8ToWord#,
    int8ToWord8#,
    word8ToInt8#,
    negateInt8#,
    plusInt8#,
    subInt8#,
    timesInt8#,
    plusWord8#,
    subWord8#,
    timesWord8#,
    quotInt8#,
    remInt8#,
    quotWord8#,
    remWord8#,
    quotRemInt8#,
    quotRemWord8#,
    eqInt8#,
    eqWord8#,
    neInt8#,
    neWord8#,
    ltInt8#,
    ltWord8#,
    leInt8#,
    leWord8#,
    gtInt8#,
    gtWord8#,
    geInt8#,
    geWord8#,
    andWord8#,
    orWord8#,
    xorWord8#,
    notWord8#,
    uncheckedShiftLInt8#,
    uncheckedShiftRAInt8#,
    uncheckedShiftRLInt8#,
    uncheckedShiftLWord8#,
    uncheckedShiftRLWord8#,
    intToInt16#,
    int16ToInt#,
    wordToWord16#,
    word16ToWord#,
    int16ToWord16#,
    word16ToInt16#,
    negateInt16#,
    plusInt16#,
    subInt16#,
    timesInt16#,
    plusWord16#,
    subWord16#,
    timesWord16#,
    quotInt16#,
    remInt16#,
    quotWord16#,
    remWord16#,
    quotRemInt16#,
    quotRemWord16#,
    eqInt16#,
    eqWord16#,
    neInt16#,
    neWord16#,
    ltInt16#,
    ltWord16#,
    leInt16#,
    leWord16#,
    gtInt16#,
    gtWord16#,
    geInt16#,
    geWord16#,
    andWord16#,
    orWord16#,
    xorWord16#,
    notWord16#,
    uncheckedShiftLInt16#,
    uncheckedShiftRAInt16#,
    uncheckedShiftRLInt16#,
    uncheckedShiftLWord16#,
    uncheckedShiftRLWord16#,
    intToInt32#,
    int32ToInt#,
    wordToWord32#,
    word32ToWord#,
    int32ToWord32#,
    word32ToInt32#,
    negateInt32#,
    plusInt32#,
    subInt32#,
    timesInt32#,
    plusWord32#,
    subWord32#,
    timesWord32#,
    quotInt32#,
    remInt32#,
    quotWord32#,
    remWord32#,
    quotRemInt32#,
    quotRemWord32#,
    eqInt32#,
    eqWord32#,
    neInt32#,
    neWord32#,
    ltInt32#,
    ltWord32#,
    leInt32#,
    leWord32#,
    gtInt32#,
    gtWord32#,
    geInt32#,
    geWord32#,
    andWord32#,
    orWord32#,
    xorWord32#,
    notWord32#,
    uncheckedShiftLInt32#,
    uncheckedShiftRAInt32#,
    uncheckedShiftRLInt32#,
    uncheckedShiftLWord32#,
    uncheckedShiftRLWord32#,
    intToInt64#,
    int64ToInt#,
    wordToWord64#,
    word64ToWord#,
    int64ToWord64#,
    word64ToInt64#,
    negateInt64#,
    plusInt64#,
    subInt64#,
    timesInt64#,
    plusWord64#,
    subWord64#,
    timesWord64#,
    quotInt64#,
    remInt64#,
    quotWord64#,
    remWord64#,
    eqInt64#,
    eqWord64#,
    neInt64#,
    neWord64#,
    ltInt64#,
    ltWord64#,
    leInt64#,
    leWord64#,
    gtInt64#,
    gtWord64#,
    geInt64#,
    geWord64#,
    and64#,
    or64#,
    xor64#,
    not64#,
    uncheckedIShiftL64#,
    uncheckedIShiftRA64#,
    uncheckedIShiftRL64#,
    uncheckedShiftL64#,
    uncheckedShiftRL64#,
    plusFloat#,
    minusFloat#,
    timesFloat#,
    divideFloat#,
    eqFloat#,
    neFloat#,
    ltFloat#,
    leFloat#,
    gtFloat#,
    geFloat#,
    powerFloat#,
    expFloat#,
    expm1Float#,
    logFloat#,
    log1pFloat#,
    sinFloat#,
    cosFloat#,
    tanFloat#,
    asinFloat#,
    acosFloat#,
    atanFloat#,
    sinhFloat#,
    coshFloat#,
    tanhFloat#,
    asinhFloat#,
    acoshFloat#,
    atanhFloat#,
    sqrtFloat#,
    negateFloat#,
    fabsFloat#,
    int2Float#,
    float2Int#,
    word2Double#,
    word2Float#,
    (**##),
    fmaddDouble#,
    fmaddFloat#,
    fmsubDouble#,
    fmsubFloat#,
    fnmaddDouble#,
    fnmaddFloat#,
    fnmsubDouble#,
    fnmsubFloat#,
    castDoubleToWord64#,
    castWord64ToDouble#,
    castFloatToWord32#,
    castWord32ToFloat#,
    decodeDouble_Int64#,
    decodeFloat_Int#,
    decodeDouble_2Int#,
    nullAddr#,
    neAddr#,
    gtAddr#,
    geAddr#,
    remAddr#,
    cstringLength#,
    byteArrayContents#,
    mutableByteArrayContents#,
    readCharOffAddr#,
    writeCharOffAddr#,
    indexWord8OffAddrAsChar#,
    readWord8OffAddrAsChar#,
    writeWord8OffAddrAsChar#,
    indexCharArray#,
    readCharArray#,
    writeCharArray#,
    indexWord8ArrayAsChar#,
    readWord8ArrayAsChar#,
    writeWord8ArrayAsChar#,
    indexWideCharOffAddr#,
    readWideCharOffAddr#,
    writeWideCharOffAddr#,
    indexWord8OffAddrAsWideChar#,
    readWord8OffAddrAsWideChar#,
    writeWord8OffAddrAsWideChar#,
    indexWideCharArray#,
    readWideCharArray#,
    writeWideCharArray#,
    indexWord8ArrayAsWideChar#,
    readWord8ArrayAsWideChar#,
    writeWord8ArrayAsWideChar#,
    indexIntOffAddr#,
    readIntOffAddr#,
    writeIntOffAddr#,
    indexWord8OffAddrAsInt#,
    readWord8OffAddrAsInt#,
    writeWord8OffAddrAsInt#,
    indexIntArray#,
    readIntArray#,
    writeIntArray#,
    indexWord8ArrayAsInt#,
    readWord8ArrayAsInt#,
    writeWord8ArrayAsInt#,
    indexWordOffAddr#,
    readWordOffAddr#,
    writeWordOffAddr#,
    indexWord8OffAddrAsWord#,
    readWord8OffAddrAsWord#,
    writeWord8OffAddrAsWord#,
    indexWordArray#,
    readWordArray#,
    writeWordArray#,
    indexWord8ArrayAsWord#,
    readWord8ArrayAsWord#,
    writeWord8ArrayAsWord#,
    indexAddrOffAddr#,
    readAddrOffAddr#,
    writeAddrOffAddr#,
    indexWord8OffAddrAsAddr#,
    readWord8OffAddrAsAddr#,
    writeWord8OffAddrAsAddr#,
    indexAddrArray#,
    readAddrArray#,
    writeAddrArray#,
    indexWord8ArrayAsAddr#,
    readWord8ArrayAsAddr#,
    writeWord8ArrayAsAddr#,
    indexDoubleOffAddr#,
    readDoubleOffAddr#,
    writeDoubleOffAddr#,
    indexWord8OffAddrAsDouble#,
    readWord8OffAddrAsDouble#,
    writeWord8OffAddrAsDouble#,
    indexDoubleArray#,
    readDoubleArray#,
    writeDoubleArray#,
    indexWord8ArrayAsDouble#,
    readWord8ArrayAsDouble#,
    writeWord8ArrayAsDouble#,
    indexFloatOffAddr#,
    readFloatOffAddr#,
    writeFloatOffAddr#,
    indexWord8OffAddrAsFloat#,
    readWord8OffAddrAsFloat#,
    writeWord8OffAddrAsFloat#,
    indexFloatArray#,
    readFloatArray#,
    writeFloatArray#,
    indexWord8ArrayAsFloat#,
    readWord8ArrayAsFloat#,
    writeWord8ArrayAsFloat#,
    indexStablePtrOffAddr#,
    readStablePtrOffAddr#,
    writeStablePtrOffAddr#,
    indexWord8OffAddrAsStablePtr#,
    readWord8OffAddrAsStablePtr#,
    writeWord8OffAddrAsStablePtr#,
    indexStablePtrArray#,
    readStablePtrArray#,
    writeStablePtrArray#,
    indexWord8ArrayAsStablePtr#,
    readWord8ArrayAsStablePtr#,
    writeWord8ArrayAsStablePtr#,
    indexInt8OffAddr#,
    readInt8OffAddr#,
    writeInt8OffAddr#,
    indexWord8OffAddrAsInt8#,
    readWord8OffAddrAsInt8#,
    writeWord8OffAddrAsInt8#,
    indexInt8Array#,
    readInt8Array#,
    writeInt8Array#,
    indexWord8ArrayAsInt8#,
    readWord8ArrayAsInt8#,
    writeWord8ArrayAsInt8#,
    indexInt16OffAddr#,
    readInt16OffAddr#,
    writeInt16OffAddr#,
    indexWord8OffAddrAsInt16#,
    readWord8OffAddrAsInt16#,
    writeWord8OffAddrAsInt16#,
    indexInt16Array#,
    readInt16Array#,
    writeInt16Array#,
    indexWord8ArrayAsInt16#,
    readWord8ArrayAsInt16#,
    writeWord8ArrayAsInt16#,
    indexInt32OffAddr#,
    readInt32OffAddr#,
    writeInt32OffAddr#,
    indexWord8OffAddrAsInt32#,
    readWord8OffAddrAsInt32#,
    writeWord8OffAddrAsInt32#,
    indexInt32Array#,
    readInt32Array#,
    writeInt32Array#,
    indexWord8ArrayAsInt32#,
    readWord8ArrayAsInt32#,
    writeWord8ArrayAsInt32#,
    indexInt64OffAddr#,
    readInt64OffAddr#,
    writeInt64OffAddr#,
    indexWord8OffAddrAsInt64#,
    readWord8OffAddrAsInt64#,
    writeWord8OffAddrAsInt64#,
    indexInt64Array#,
    readInt64Array#,
    writeInt64Array#,
    indexWord8ArrayAsInt64#,
    readWord8ArrayAsInt64#,
    writeWord8ArrayAsInt64#,
    indexWord8OffAddr#,
    readWord8OffAddr#,
    writeWord8OffAddr#,
    indexWord8Array#,
    readWord8Array#,
    writeWord8Array#,
    indexWord16OffAddr#,
    readWord16OffAddr#,
    writeWord16OffAddr#,
    indexWord8OffAddrAsWord16#,
    readWord8OffAddrAsWord16#,
    writeWord8OffAddrAsWord16#,
    indexWord16Array#,
    readWord16Array#,
    writeWord16Array#,
    indexWord8ArrayAsWord16#,
    readWord8ArrayAsWord16#,
    writeWord8ArrayAsWord16#,
    indexWord32OffAddr#,
    readWord32OffAddr#,
    writeWord32OffAddr#,
    indexWord8OffAddrAsWord32#,
    readWord8OffAddrAsWord32#,
    writeWord8OffAddrAsWord32#,
    indexWord32Array#,
    readWord32Array#,
    writeWord32Array#,
    indexWord8ArrayAsWord32#,
    readWord8ArrayAsWord32#,
    writeWord8ArrayAsWord32#,
    indexWord64OffAddr#,
    readWord64OffAddr#,
    writeWord64OffAddr#,
    indexWord8OffAddrAsWord64#,
    readWord8OffAddrAsWord64#,
    writeWord8OffAddrAsWord64#,
    indexWord64Array#,
    readWord64Array#,
    writeWord64Array#,
    indexWord8ArrayAsWord64#,
    readWord8ArrayAsWord64#,
    writeWord8ArrayAsWord64#,
    newByteArray#,
    newAlignedPinnedByteArray#,
    newPinnedByteArray#,
    isByteArrayPinned#,
    isMutableByteArrayPinned#,
    sizeofByteArray#,
    sizeofMutableByteArray#,
    getSizeofMutableByteArray#,
    shrinkMutableByteArray#,
    resizeMutableByteArray#,
    unsafeFreezeByteArray#,
    unsafeThawByteArray#,
    copyByteArray#,
    copyMutableByteArray#,
    copyMutableByteArrayNonOverlapping#,
    copyByteArrayToAddr#,
    copyMutableByteArrayToAddr#,
    copyAddrToByteArray#,
    copyAddrToAddr#,
    copyAddrToAddrNonOverlapping#,
    setByteArray#,
    setAddrRange#,
    compareByteArrays#,
    fetchAddIntArray#,
    fetchAddWordAddr#,
    fetchSubIntArray#,
    fetchSubWordAddr#,
    fetchAndIntArray#,
    fetchAndWordAddr#,
    fetchNandIntArray#,
    fetchNandWordAddr#,
    fetchOrIntArray#,
    fetchOrWordAddr#,
    fetchXorIntArray#,
    fetchXorWordAddr#,
    atomicReadIntArray#,
    atomicWriteIntArray#,
    atomicReadWordAddr#,
    atomicWriteWordAddr#,
    casIntArray#,
    casInt8Array#,
    casInt16Array#,
    casInt32Array#,
    casInt64Array#,
    atomicCasAddrAddr#,
    atomicCasWordAddr#,
    atomicCasWord8Addr#,
    atomicCasWord16Addr#,
    atomicCasWord32Addr#,
    atomicCasWord64Addr#,
    atomicExchangeAddrAddr#,
    atomicExchangeWordAddr#,
    newArray#,
    readArray#,
    writeArray#,
    indexArray#,
    sizeofArray#,
    sizeofMutableArray#,
    unsafeFreezeArray#,
    unsafeThawArray#,
    copyArray#,
    copyMutableArray#,
    cloneArray#,
    cloneMutableArray#,
    freezeArray#,
    thawArray#,
    casArray#,
    newSmallArray#,
    readSmallArray#,
    writeSmallArray#,
    indexSmallArray#,
    sizeofSmallArray#,
    sizeofSmallMutableArray#,
    unsafeFreezeSmallArray#,
    unsafeThawSmallArray#,
    copySmallArray#,
    copySmallMutableArray#,
    cloneSmallArray#,
    cloneSmallMutableArray#,
    freezeSmallArray#,
    thawSmallArray#,
    casSmallArray#,
    getSizeofSmallMutableArray#,
    shrinkSmallMutableArray#,
    newMutVar#,
    readMutVar#,
    writeMutVar#,
    atomicSwapMutVar#,
    atomicModifyMutVar2#,
    atomicModifyMutVar_#,
    casMutVar#,
    reallyUnsafePtrEquality#,
    sameByteArray#,
    sameMutableByteArray#,
    sameArray#,
    sameMutableArray#,
    sameSmallArray#,
    sameSmallMutableArray#,
    sameMutVar#,
    sameTVar#,
    sameMVar#,
    samePromptTag#,
    sameIOPort#,
    catch#,
    raiseIO#,
    raiseDivZero#,
    raiseOverflow#,
    raiseUnderflow#,
    unmaskAsyncExceptions#,
    maskAsyncExceptions#,
    maskUninterruptible#,
    getMaskingState#,
    fork#,
    forkOn#,
    killThread#,
    myThreadId#,
    yield#,
    delay#,
    labelThread#,
    isCurrentThreadBound#,
    noDuplicate#,
    newMVar#,
    takeMVar#,
    readMVar#,
    putMVar#,
    tryPutMVar#,
    tryTakeMVar#,
    tryReadMVar#,
    isEmptyMVar#,
    atomically#,
    retry#,
    catchRetry#,
    catchSTM#,
    newTVar#,
    readTVar#,
    readTVarIO#,
    writeTVar#,
    touch#,
    keepAlive#,
    seq#,
    spark#,
    par#,
    getSpark#,
    numSparks#,
    traceEvent#,
    traceMarker#,
    traceBinaryEvent#,
    getCCSOf#,
    unpackClosure#,
    closureSize#,
    getCurrentCCS#,
    clearCCS#,
    prefetchAddr0#,
    prefetchAddr1#,
    prefetchAddr2#,
    prefetchAddr3#,
    prefetchByteArray0#,
    prefetchByteArray1#,
    prefetchByteArray2#,
    prefetchByteArray3#,
    prefetchMutableByteArray0#,
    prefetchMutableByteArray1#,
    prefetchMutableByteArray2#,
    prefetchMutableByteArray3#,
    prefetchValue0#,
    prefetchValue1#,
    prefetchValue2#,
    prefetchValue3#,
    makeStablePtr#,
    deRefStablePtr#,
    freeStablePtr#,
    eqStablePtr#,
    makeStableName#,
    stableNameToInt#,
    eqStableName#,
    mkWeak#,
    mkWeakNoFinalizer#,
    deRefWeak#,
    finalizeWeak#,
    proxy#,
    void#,
    realWorld#,
    dataToTagSmall#,
    dataToTagLarge#,
    leftSection,
    rightSection,
  )
where

import Shsc.Base (Array#, World#)
import Shsc.Base hiding (Array#, MVar#, MutVar#, StableName#, World#, atomically, catch#, clz#, ctz#, indexArray#, newArray#, newMutVar#, popCnt#, readArray#, readMutVar#, sameMutVar#, sizeofArray#, writeArray#, writeMutVar#)
import qualified Shsc.Base as B
import qualified Shsc.Conc as C
import Shsc.Foreign (addr2Int#, bytesAddr#, eqAddr#, int2Addr#, leAddr#, ltAddr#, minusAddr#, plusAddr#)

infixl 7 **##

type State# s = World#

type MutVar# s a = B.MutVar# a

type TVar# s a = B.MutVar# a

type MVar# s a = B.MVar# a

type IOPort# s a = B.MVar# a

type MutableArray# s a = MutArray# a

type SmallArray# a = Array# a

type SmallMutableArray# s a = MutArray# a

type MutableByteArray# s = MutByteArray#

type ThreadId# = Thread#

type StablePtr# a = Addr#

type Int8# = Int#

type Int16# = Int#

type Int32# = Int#

type Int64# = Int#

type Word8# = Word#

type Word16# = Word#

type Word32# = Word#

type Word64# = Word#

data StableName# a = StableName# Int# a

data WeakState v = Alive v (State# RealWorld -> (# State# RealWorld, () #)) | Dead

type Weak# v = B.MutVar# (WeakState v)

data Proxy# a = Proxy#

data PromptTag# a

data BCO

data Compact#

data StackSnapshot#

data TYPE r

data CONSTRAINT r

data FUN m a b

and# :: Word# -> Word# -> Word#
and# a b = int2Word# (andI# (word2Int# a) (word2Int# b))

or# :: Word# -> Word# -> Word#
or# a b = int2Word# (orI# (word2Int# a) (word2Int# b))

xor# :: Word# -> Word# -> Word#
xor# a b = int2Word# (xorI# (word2Int# a) (word2Int# b))

not# :: Word# -> Word#
not# a = int2Word# (notI# (word2Int# a))

uncheckedShiftL# :: Word# -> Int# -> Word#
uncheckedShiftL# a n = int2Word# (shlI# (word2Int# a) n)

uncheckedShiftRL# :: Word# -> Int# -> Word#
uncheckedShiftRL# a n = int2Word# (srlI# (word2Int# a) n)

shiftL# :: Word# -> Int# -> Word#
shiftL# a n = case n >=# 64# of 0# -> uncheckedShiftL# a n; _ -> 0##

shiftRL# :: Word# -> Int# -> Word#
shiftRL# a n = case n >=# 64# of 0# -> uncheckedShiftRL# a n; _ -> 0##

iShiftL# :: Int# -> Int# -> Int#
iShiftL# a n = case n >=# 64# of 0# -> shlI# a n; _ -> 0#

iShiftRL# :: Int# -> Int# -> Int#
iShiftRL# a n = case n >=# 64# of 0# -> srlI# a n; _ -> 0#

iShiftRA# :: Int# -> Int# -> Int#
iShiftRA# a n = case n >=# 64# of 0# -> sraI# a n; _ -> sraI# a 63#

uncheckedIShiftL# :: Int# -> Int# -> Int#
uncheckedIShiftL# a n = shlI# a n

uncheckedIShiftRA# :: Int# -> Int# -> Int#
uncheckedIShiftRA# a n = sraI# a n

uncheckedIShiftRL# :: Int# -> Int# -> Int#
uncheckedIShiftRL# a n = srlI# a n

gtWord# :: Word# -> Word# -> Int#
gtWord# a b = ltWord# b a

geWord# :: Word# -> Word# -> Int#
geWord# a b = leWord# b a

neWord# :: Word# -> Word# -> Int#
neWord# a b = word2Int# a /=# word2Int# b

addIntC# :: Int# -> Int# -> (# Int#, Int# #)
addIntC# a b = (# a +# b, addOv# a b #)

subIntC# :: Int# -> Int# -> (# Int#, Int# #)
subIntC# a b = (# a -# b, subOv# a b #)

mulIntMayOflo# :: Int# -> Int# -> Int#
mulIntMayOflo# a b = mulOv# a b

addWordC# :: Word# -> Word# -> (# Word#, Int# #)
addWordC# a b = let r = plusWord# a b in (# r, ltWord# r a #)

subWordC# :: Word# -> Word# -> (# Word#, Int# #)
subWordC# a b = (# minusWord# a b, ltWord# a b #)

plusWord2# :: Word# -> Word# -> (# Word#, Word# #)
plusWord2# a b = let r = plusWord# a b in (# int2Word# (ltWord# r a), r #)

foreign import prim "word_mulhi" mulHiW# :: Word# -> Word# -> Word#

foreign import prim "int_mulhi" mulHiI# :: Int# -> Int# -> Int#

timesWord2# :: Word# -> Word# -> (# Word#, Word# #)
timesWord2# a b = (# mulHiW# a b, timesWord# a b #)

timesInt2# :: Int# -> Int# -> (# Int#, Int#, Int# #)
timesInt2# a b = (# mulOv# a b, mulHiI# a b, a *# b #)

quotRemInt# :: Int# -> Int# -> (# Int#, Int# #)
quotRemInt# a b = (# quotInt# a b, remInt# a b #)

quotRemWord# :: Word# -> Word# -> (# Word#, Word# #)
quotRemWord# a b = (# quotWord# a b, remWord# a b #)

foreign import prim "c:hs_wide_quot" wideQuot# :: Word# -> Word# -> Word# -> Word#

foreign import prim "c:hs_wide_rem" wideRem# :: Word# -> Word# -> Word# -> Word#

quotRemWord2# :: Word# -> Word# -> Word# -> (# Word#, Word# #)
quotRemWord2# a b c = (# wideQuot# a b c, wideRem# a b c #)

foreign import prim "int_bswap" bswap# :: Word# -> Word#

foreign import prim "int_bitrev" bitrev# :: Word# -> Word#

popCnt# :: Word# -> Word#
popCnt# a = int2Word# (B.popCnt# (word2Int# a))

popCnt64# :: Word64# -> Word#
popCnt64# a = int2Word# (B.popCnt# (word2Int# a))

popCnt8# :: Word# -> Word#
popCnt8# a = popCnt# (narrowU8# a)

popCnt16# :: Word# -> Word#
popCnt16# a = popCnt# (narrowU16# a)

popCnt32# :: Word# -> Word#
popCnt32# a = popCnt# (narrowU32# a)

clz# :: Word# -> Word#
clz# a = int2Word# (B.clz# (word2Int# a))

clz64# :: Word64# -> Word#
clz64# a = int2Word# (B.clz# (word2Int# a))

clz8# :: Word# -> Word#
clz8# a = minusWord# (clz# (narrowU8# a)) 56##

clz16# :: Word# -> Word#
clz16# a = minusWord# (clz# (narrowU16# a)) 48##

clz32# :: Word# -> Word#
clz32# a = minusWord# (clz# (narrowU32# a)) 32##

ctz# :: Word# -> Word#
ctz# a = int2Word# (B.ctz# (word2Int# a))

ctz64# :: Word64# -> Word#
ctz64# a = int2Word# (B.ctz# (word2Int# a))

ctz8# :: Word# -> Word#
ctz8# a = ctz# (or# a 256##)

ctz16# :: Word# -> Word#
ctz16# a = ctz# (or# a 65536##)

ctz32# :: Word# -> Word#
ctz32# a = ctz# (or# a 4294967296##)

byteSwap# :: Word# -> Word#
byteSwap# a = bswap# a

byteSwap64# :: Word64# -> Word64#
byteSwap64# a = bswap# a

byteSwap16# :: Word# -> Word#
byteSwap16# a = uncheckedShiftRL# (bswap# a) 48#

byteSwap32# :: Word# -> Word#
byteSwap32# a = uncheckedShiftRL# (bswap# a) 32#

bitReverse# :: Word# -> Word#
bitReverse# a = bitrev# a

bitReverse64# :: Word64# -> Word64#
bitReverse64# a = bitrev# a

bitReverse8# :: Word# -> Word#
bitReverse8# a = uncheckedShiftRL# (bitrev# a) 56#

bitReverse16# :: Word# -> Word#
bitReverse16# a = uncheckedShiftRL# (bitrev# a) 48#

bitReverse32# :: Word# -> Word#
bitReverse32# a = uncheckedShiftRL# (bitrev# a) 32#

foreign import prim "c:hs_pdep" pdep# :: Word# -> Word# -> Word#

pdep64# :: Word64# -> Word64# -> Word64#
pdep64# a b = pdep# a b

pdep8# :: Word# -> Word# -> Word#
pdep8# a b = narrowU8# (pdep# a (narrowU8# b))

pdep16# :: Word# -> Word# -> Word#
pdep16# a b = narrowU16# (pdep# a (narrowU16# b))

pdep32# :: Word# -> Word# -> Word#
pdep32# a b = narrowU32# (pdep# a (narrowU32# b))

foreign import prim "c:hs_pext" pext# :: Word# -> Word# -> Word#

pext64# :: Word64# -> Word64# -> Word64#
pext64# a b = pext# a b

pext8# :: Word# -> Word# -> Word#
pext8# a b = narrowU8# (pext# a (narrowU8# b))

pext16# :: Word# -> Word# -> Word#
pext16# a b = narrowU16# (pext# a (narrowU16# b))

pext32# :: Word# -> Word# -> Word#
pext32# a b = narrowU32# (pext# a (narrowU32# b))

narrow8Int# :: Int# -> Int#
narrow8Int# a = narrowS8# a

narrow8Word# :: Word# -> Word#
narrow8Word# a = narrowU8# a

narrow16Int# :: Int# -> Int#
narrow16Int# a = narrowS16# a

narrow16Word# :: Word# -> Word#
narrow16Word# a = narrowU16# a

narrow32Int# :: Int# -> Int#
narrow32Int# a = narrowS32# a

narrow32Word# :: Word# -> Word#
narrow32Word# a = narrowU32# a

intToInt8# :: Int# -> Int8#
intToInt8# a = narrowS8# (a)

int8ToInt# :: Int8# -> Int#
int8ToInt# a = a

wordToWord8# :: Word# -> Word8#
wordToWord8# a = narrowU8# (a)

word8ToWord# :: Word8# -> Word#
word8ToWord# a = a

int8ToWord8# :: Int8# -> Word8#
int8ToWord8# a = narrowU8# (int2Word# a)

word8ToInt8# :: Word8# -> Int8#
word8ToInt8# a = narrowS8# (word2Int# a)

negateInt8# :: Int8# -> Int8#
negateInt8# a = narrowS8# (negateInt# a)

plusInt8# :: Int8# -> Int8# -> Int8#
plusInt8# a b = narrowS8# (a +# b)

subInt8# :: Int8# -> Int8# -> Int8#
subInt8# a b = narrowS8# (a -# b)

timesInt8# :: Int8# -> Int8# -> Int8#
timesInt8# a b = narrowS8# (a *# b)

plusWord8# :: Word8# -> Word8# -> Word8#
plusWord8# a b = narrowU8# (plusWord# a b)

subWord8# :: Word8# -> Word8# -> Word8#
subWord8# a b = narrowU8# (minusWord# a b)

timesWord8# :: Word8# -> Word8# -> Word8#
timesWord8# a b = narrowU8# (timesWord# a b)

quotInt8# :: Int8# -> Int8# -> Int8#
quotInt8# a b = narrowS8# (quotInt# a b)

remInt8# :: Int8# -> Int8# -> Int8#
remInt8# a b = remInt# a b

quotWord8# :: Word8# -> Word8# -> Word8#
quotWord8# a b = quotWord# a b

remWord8# :: Word8# -> Word8# -> Word8#
remWord8# a b = remWord# a b

quotRemInt8# :: Int8# -> Int8# -> (# Int8#, Int8# #)
quotRemInt8# a b = (# quotInt8# a b, remInt# a b #)

quotRemWord8# :: Word8# -> Word8# -> (# Word8#, Word8# #)
quotRemWord8# a b = (# quotWord# a b, remWord# a b #)

eqInt8# :: Int8# -> Int8# -> Int#
eqInt8# a b = a ==# b

eqWord8# :: Word8# -> Word8# -> Int#
eqWord8# a b = eqWord# a b

neInt8# :: Int8# -> Int8# -> Int#
neInt8# a b = a /=# b

neWord8# :: Word8# -> Word8# -> Int#
neWord8# a b = neWord# a b

ltInt8# :: Int8# -> Int8# -> Int#
ltInt8# a b = a <# b

ltWord8# :: Word8# -> Word8# -> Int#
ltWord8# a b = ltWord# a b

leInt8# :: Int8# -> Int8# -> Int#
leInt8# a b = a <=# b

leWord8# :: Word8# -> Word8# -> Int#
leWord8# a b = leWord# a b

gtInt8# :: Int8# -> Int8# -> Int#
gtInt8# a b = a ># b

gtWord8# :: Word8# -> Word8# -> Int#
gtWord8# a b = gtWord# a b

geInt8# :: Int8# -> Int8# -> Int#
geInt8# a b = a >=# b

geWord8# :: Word8# -> Word8# -> Int#
geWord8# a b = geWord# a b

andWord8# :: Word8# -> Word8# -> Word8#
andWord8# a b = and# a b

orWord8# :: Word8# -> Word8# -> Word8#
orWord8# a b = or# a b

xorWord8# :: Word8# -> Word8# -> Word8#
xorWord8# a b = xor# a b

notWord8# :: Word8# -> Word8#
notWord8# a = narrowU8# (not# a)

uncheckedShiftLInt8# :: Int8# -> Int# -> Int8#
uncheckedShiftLInt8# a n = narrowS8# (shlI# a n)

uncheckedShiftRAInt8# :: Int8# -> Int# -> Int8#
uncheckedShiftRAInt8# a n = sraI# a n

uncheckedShiftRLInt8# :: Int8# -> Int# -> Int8#
uncheckedShiftRLInt8# a n = narrowS8# (word2Int# (uncheckedShiftRL# (narrowU8# (int2Word# a)) n))

uncheckedShiftLWord8# :: Word8# -> Int# -> Word8#
uncheckedShiftLWord8# a n = narrowU8# (uncheckedShiftL# a n)

uncheckedShiftRLWord8# :: Word8# -> Int# -> Word8#
uncheckedShiftRLWord8# a n = uncheckedShiftRL# a n

intToInt16# :: Int# -> Int16#
intToInt16# a = narrowS16# (a)

int16ToInt# :: Int16# -> Int#
int16ToInt# a = a

wordToWord16# :: Word# -> Word16#
wordToWord16# a = narrowU16# (a)

word16ToWord# :: Word16# -> Word#
word16ToWord# a = a

int16ToWord16# :: Int16# -> Word16#
int16ToWord16# a = narrowU16# (int2Word# a)

word16ToInt16# :: Word16# -> Int16#
word16ToInt16# a = narrowS16# (word2Int# a)

negateInt16# :: Int16# -> Int16#
negateInt16# a = narrowS16# (negateInt# a)

plusInt16# :: Int16# -> Int16# -> Int16#
plusInt16# a b = narrowS16# (a +# b)

subInt16# :: Int16# -> Int16# -> Int16#
subInt16# a b = narrowS16# (a -# b)

timesInt16# :: Int16# -> Int16# -> Int16#
timesInt16# a b = narrowS16# (a *# b)

plusWord16# :: Word16# -> Word16# -> Word16#
plusWord16# a b = narrowU16# (plusWord# a b)

subWord16# :: Word16# -> Word16# -> Word16#
subWord16# a b = narrowU16# (minusWord# a b)

timesWord16# :: Word16# -> Word16# -> Word16#
timesWord16# a b = narrowU16# (timesWord# a b)

quotInt16# :: Int16# -> Int16# -> Int16#
quotInt16# a b = narrowS16# (quotInt# a b)

remInt16# :: Int16# -> Int16# -> Int16#
remInt16# a b = remInt# a b

quotWord16# :: Word16# -> Word16# -> Word16#
quotWord16# a b = quotWord# a b

remWord16# :: Word16# -> Word16# -> Word16#
remWord16# a b = remWord# a b

quotRemInt16# :: Int16# -> Int16# -> (# Int16#, Int16# #)
quotRemInt16# a b = (# quotInt16# a b, remInt# a b #)

quotRemWord16# :: Word16# -> Word16# -> (# Word16#, Word16# #)
quotRemWord16# a b = (# quotWord# a b, remWord# a b #)

eqInt16# :: Int16# -> Int16# -> Int#
eqInt16# a b = a ==# b

eqWord16# :: Word16# -> Word16# -> Int#
eqWord16# a b = eqWord# a b

neInt16# :: Int16# -> Int16# -> Int#
neInt16# a b = a /=# b

neWord16# :: Word16# -> Word16# -> Int#
neWord16# a b = neWord# a b

ltInt16# :: Int16# -> Int16# -> Int#
ltInt16# a b = a <# b

ltWord16# :: Word16# -> Word16# -> Int#
ltWord16# a b = ltWord# a b

leInt16# :: Int16# -> Int16# -> Int#
leInt16# a b = a <=# b

leWord16# :: Word16# -> Word16# -> Int#
leWord16# a b = leWord# a b

gtInt16# :: Int16# -> Int16# -> Int#
gtInt16# a b = a ># b

gtWord16# :: Word16# -> Word16# -> Int#
gtWord16# a b = gtWord# a b

geInt16# :: Int16# -> Int16# -> Int#
geInt16# a b = a >=# b

geWord16# :: Word16# -> Word16# -> Int#
geWord16# a b = geWord# a b

andWord16# :: Word16# -> Word16# -> Word16#
andWord16# a b = and# a b

orWord16# :: Word16# -> Word16# -> Word16#
orWord16# a b = or# a b

xorWord16# :: Word16# -> Word16# -> Word16#
xorWord16# a b = xor# a b

notWord16# :: Word16# -> Word16#
notWord16# a = narrowU16# (not# a)

uncheckedShiftLInt16# :: Int16# -> Int# -> Int16#
uncheckedShiftLInt16# a n = narrowS16# (shlI# a n)

uncheckedShiftRAInt16# :: Int16# -> Int# -> Int16#
uncheckedShiftRAInt16# a n = sraI# a n

uncheckedShiftRLInt16# :: Int16# -> Int# -> Int16#
uncheckedShiftRLInt16# a n = narrowS16# (word2Int# (uncheckedShiftRL# (narrowU16# (int2Word# a)) n))

uncheckedShiftLWord16# :: Word16# -> Int# -> Word16#
uncheckedShiftLWord16# a n = narrowU16# (uncheckedShiftL# a n)

uncheckedShiftRLWord16# :: Word16# -> Int# -> Word16#
uncheckedShiftRLWord16# a n = uncheckedShiftRL# a n

intToInt32# :: Int# -> Int32#
intToInt32# a = narrowS32# (a)

int32ToInt# :: Int32# -> Int#
int32ToInt# a = a

wordToWord32# :: Word# -> Word32#
wordToWord32# a = narrowU32# (a)

word32ToWord# :: Word32# -> Word#
word32ToWord# a = a

int32ToWord32# :: Int32# -> Word32#
int32ToWord32# a = narrowU32# (int2Word# a)

word32ToInt32# :: Word32# -> Int32#
word32ToInt32# a = narrowS32# (word2Int# a)

negateInt32# :: Int32# -> Int32#
negateInt32# a = narrowS32# (negateInt# a)

plusInt32# :: Int32# -> Int32# -> Int32#
plusInt32# a b = narrowS32# (a +# b)

subInt32# :: Int32# -> Int32# -> Int32#
subInt32# a b = narrowS32# (a -# b)

timesInt32# :: Int32# -> Int32# -> Int32#
timesInt32# a b = narrowS32# (a *# b)

plusWord32# :: Word32# -> Word32# -> Word32#
plusWord32# a b = narrowU32# (plusWord# a b)

subWord32# :: Word32# -> Word32# -> Word32#
subWord32# a b = narrowU32# (minusWord# a b)

timesWord32# :: Word32# -> Word32# -> Word32#
timesWord32# a b = narrowU32# (timesWord# a b)

quotInt32# :: Int32# -> Int32# -> Int32#
quotInt32# a b = narrowS32# (quotInt# a b)

remInt32# :: Int32# -> Int32# -> Int32#
remInt32# a b = remInt# a b

quotWord32# :: Word32# -> Word32# -> Word32#
quotWord32# a b = quotWord# a b

remWord32# :: Word32# -> Word32# -> Word32#
remWord32# a b = remWord# a b

quotRemInt32# :: Int32# -> Int32# -> (# Int32#, Int32# #)
quotRemInt32# a b = (# quotInt32# a b, remInt# a b #)

quotRemWord32# :: Word32# -> Word32# -> (# Word32#, Word32# #)
quotRemWord32# a b = (# quotWord# a b, remWord# a b #)

eqInt32# :: Int32# -> Int32# -> Int#
eqInt32# a b = a ==# b

eqWord32# :: Word32# -> Word32# -> Int#
eqWord32# a b = eqWord# a b

neInt32# :: Int32# -> Int32# -> Int#
neInt32# a b = a /=# b

neWord32# :: Word32# -> Word32# -> Int#
neWord32# a b = neWord# a b

ltInt32# :: Int32# -> Int32# -> Int#
ltInt32# a b = a <# b

ltWord32# :: Word32# -> Word32# -> Int#
ltWord32# a b = ltWord# a b

leInt32# :: Int32# -> Int32# -> Int#
leInt32# a b = a <=# b

leWord32# :: Word32# -> Word32# -> Int#
leWord32# a b = leWord# a b

gtInt32# :: Int32# -> Int32# -> Int#
gtInt32# a b = a ># b

gtWord32# :: Word32# -> Word32# -> Int#
gtWord32# a b = gtWord# a b

geInt32# :: Int32# -> Int32# -> Int#
geInt32# a b = a >=# b

geWord32# :: Word32# -> Word32# -> Int#
geWord32# a b = geWord# a b

andWord32# :: Word32# -> Word32# -> Word32#
andWord32# a b = and# a b

orWord32# :: Word32# -> Word32# -> Word32#
orWord32# a b = or# a b

xorWord32# :: Word32# -> Word32# -> Word32#
xorWord32# a b = xor# a b

notWord32# :: Word32# -> Word32#
notWord32# a = narrowU32# (not# a)

uncheckedShiftLInt32# :: Int32# -> Int# -> Int32#
uncheckedShiftLInt32# a n = narrowS32# (shlI# a n)

uncheckedShiftRAInt32# :: Int32# -> Int# -> Int32#
uncheckedShiftRAInt32# a n = sraI# a n

uncheckedShiftRLInt32# :: Int32# -> Int# -> Int32#
uncheckedShiftRLInt32# a n = narrowS32# (word2Int# (uncheckedShiftRL# (narrowU32# (int2Word# a)) n))

uncheckedShiftLWord32# :: Word32# -> Int# -> Word32#
uncheckedShiftLWord32# a n = narrowU32# (uncheckedShiftL# a n)

uncheckedShiftRLWord32# :: Word32# -> Int# -> Word32#
uncheckedShiftRLWord32# a n = uncheckedShiftRL# a n

intToInt64# :: Int# -> Int64#
intToInt64# a = a

int64ToInt# :: Int64# -> Int#
int64ToInt# a = a

wordToWord64# :: Word# -> Word64#
wordToWord64# a = a

word64ToWord# :: Word64# -> Word#
word64ToWord# a = a

int64ToWord64# :: Int64# -> Word64#
int64ToWord64# a = int2Word# a

word64ToInt64# :: Word64# -> Int64#
word64ToInt64# a = word2Int# a

negateInt64# :: Int64# -> Int64#
negateInt64# a = negateInt# a

plusInt64# :: Int64# -> Int64# -> Int64#
plusInt64# a b = a +# b

subInt64# :: Int64# -> Int64# -> Int64#
subInt64# a b = a -# b

timesInt64# :: Int64# -> Int64# -> Int64#
timesInt64# a b = a *# b

plusWord64# :: Word64# -> Word64# -> Word64#
plusWord64# a b = plusWord# a b

subWord64# :: Word64# -> Word64# -> Word64#
subWord64# a b = minusWord# a b

timesWord64# :: Word64# -> Word64# -> Word64#
timesWord64# a b = timesWord# a b

quotInt64# :: Int64# -> Int64# -> Int64#
quotInt64# a b = quotInt# a b

remInt64# :: Int64# -> Int64# -> Int64#
remInt64# a b = remInt# a b

quotWord64# :: Word64# -> Word64# -> Word64#
quotWord64# a b = quotWord# a b

remWord64# :: Word64# -> Word64# -> Word64#
remWord64# a b = remWord# a b

eqInt64# :: Int64# -> Int64# -> Int#
eqInt64# a b = a ==# b

eqWord64# :: Word64# -> Word64# -> Int#
eqWord64# a b = eqWord# a b

neInt64# :: Int64# -> Int64# -> Int#
neInt64# a b = a /=# b

neWord64# :: Word64# -> Word64# -> Int#
neWord64# a b = neWord# a b

ltInt64# :: Int64# -> Int64# -> Int#
ltInt64# a b = a <# b

ltWord64# :: Word64# -> Word64# -> Int#
ltWord64# a b = ltWord# a b

leInt64# :: Int64# -> Int64# -> Int#
leInt64# a b = a <=# b

leWord64# :: Word64# -> Word64# -> Int#
leWord64# a b = leWord# a b

gtInt64# :: Int64# -> Int64# -> Int#
gtInt64# a b = a ># b

gtWord64# :: Word64# -> Word64# -> Int#
gtWord64# a b = gtWord# a b

geInt64# :: Int64# -> Int64# -> Int#
geInt64# a b = a >=# b

geWord64# :: Word64# -> Word64# -> Int#
geWord64# a b = geWord# a b

and64# :: Word64# -> Word64# -> Word64#
and64# a b = and# a b

or64# :: Word64# -> Word64# -> Word64#
or64# a b = or# a b

xor64# :: Word64# -> Word64# -> Word64#
xor64# a b = xor# a b

not64# :: Word64# -> Word64#
not64# a = not# a

uncheckedIShiftL64# :: Int64# -> Int# -> Int64#
uncheckedIShiftL64# a n = shlI# a n

uncheckedIShiftRA64# :: Int64# -> Int# -> Int64#
uncheckedIShiftRA64# a n = sraI# a n

uncheckedIShiftRL64# :: Int64# -> Int# -> Int64#
uncheckedIShiftRL64# a n = srlI# a n

uncheckedShiftL64# :: Word64# -> Int# -> Word64#
uncheckedShiftL64# a n = uncheckedShiftL# a n

uncheckedShiftRL64# :: Word64# -> Int# -> Word64#
uncheckedShiftRL64# a n = uncheckedShiftRL# a n

plusFloat# :: Float# -> Float# -> Float#
plusFloat# a b = double2Float# (float2Double# a +## float2Double# b)

minusFloat# :: Float# -> Float# -> Float#
minusFloat# a b = double2Float# (float2Double# a -## float2Double# b)

timesFloat# :: Float# -> Float# -> Float#
timesFloat# a b = double2Float# (float2Double# a *## float2Double# b)

divideFloat# :: Float# -> Float# -> Float#
divideFloat# a b = double2Float# (float2Double# a /## float2Double# b)

eqFloat# :: Float# -> Float# -> Int#
eqFloat# a b = float2Double# a ==## float2Double# b

neFloat# :: Float# -> Float# -> Int#
neFloat# a b = float2Double# a /=## float2Double# b

ltFloat# :: Float# -> Float# -> Int#
ltFloat# a b = float2Double# a <## float2Double# b

leFloat# :: Float# -> Float# -> Int#
leFloat# a b = float2Double# a <=## float2Double# b

gtFloat# :: Float# -> Float# -> Int#
gtFloat# a b = float2Double# a >## float2Double# b

geFloat# :: Float# -> Float# -> Int#
geFloat# a b = float2Double# a >=## float2Double# b

powerFloat# :: Float# -> Float# -> Float#
powerFloat# a b = double2Float# (powDouble# (float2Double# a) (float2Double# b))

expFloat# :: Float# -> Float#
expFloat# a = double2Float# (expDouble# (float2Double# a))

expm1Float# :: Float# -> Float#
expm1Float# a = double2Float# (expm1Double# (float2Double# a))

logFloat# :: Float# -> Float#
logFloat# a = double2Float# (logDouble# (float2Double# a))

log1pFloat# :: Float# -> Float#
log1pFloat# a = double2Float# (log1pDouble# (float2Double# a))

sinFloat# :: Float# -> Float#
sinFloat# a = double2Float# (sinDouble# (float2Double# a))

cosFloat# :: Float# -> Float#
cosFloat# a = double2Float# (cosDouble# (float2Double# a))

tanFloat# :: Float# -> Float#
tanFloat# a = double2Float# (tanDouble# (float2Double# a))

asinFloat# :: Float# -> Float#
asinFloat# a = double2Float# (asinDouble# (float2Double# a))

acosFloat# :: Float# -> Float#
acosFloat# a = double2Float# (acosDouble# (float2Double# a))

atanFloat# :: Float# -> Float#
atanFloat# a = double2Float# (atanDouble# (float2Double# a))

sinhFloat# :: Float# -> Float#
sinhFloat# a = double2Float# (sinhDouble# (float2Double# a))

coshFloat# :: Float# -> Float#
coshFloat# a = double2Float# (coshDouble# (float2Double# a))

tanhFloat# :: Float# -> Float#
tanhFloat# a = double2Float# (tanhDouble# (float2Double# a))

asinhFloat# :: Float# -> Float#
asinhFloat# a = double2Float# (asinhDouble# (float2Double# a))

acoshFloat# :: Float# -> Float#
acoshFloat# a = double2Float# (acoshDouble# (float2Double# a))

atanhFloat# :: Float# -> Float#
atanhFloat# a = double2Float# (atanhDouble# (float2Double# a))

sqrtFloat# :: Float# -> Float#
sqrtFloat# a = double2Float# (sqrtDouble# (float2Double# a))

negateFloat# :: Float# -> Float#
negateFloat# a = double2Float# (negateDouble# (float2Double# a))

fabsFloat# :: Float# -> Float#
fabsFloat# a = double2Float# (fabsDouble# (float2Double# a))

int2Float# :: Int# -> Float#
int2Float# a = double2Float# (int2Double# a)

float2Int# :: Float# -> Int#
float2Int# a = double2Int# (float2Double# a)

foreign import prim "word_to_double" word2Double# :: Word# -> Double#

word2Float# :: Word# -> Float#
word2Float# a = double2Float# (word2Double# a)

(**##) :: Double# -> Double# -> Double#
a **## b = powDouble# a b

foreign import prim "c:fma" fma# :: Double# -> Double# -> Double# -> Double#

fmaddDouble# :: Double# -> Double# -> Double# -> Double#
fmaddDouble# a b c = fma# a b c

fmaddFloat# :: Float# -> Float# -> Float# -> Float#
fmaddFloat# x y z = double2Float# (fmaddDouble# (float2Double# x) (float2Double# y) (float2Double# z))

fmsubDouble# :: Double# -> Double# -> Double# -> Double#
fmsubDouble# a b c = fma# a b (negateDouble# c)

fmsubFloat# :: Float# -> Float# -> Float# -> Float#
fmsubFloat# x y z = double2Float# (fmsubDouble# (float2Double# x) (float2Double# y) (float2Double# z))

fnmaddDouble# :: Double# -> Double# -> Double# -> Double#
fnmaddDouble# a b c = fma# (negateDouble# a) b c

fnmaddFloat# :: Float# -> Float# -> Float# -> Float#
fnmaddFloat# x y z = double2Float# (fnmaddDouble# (float2Double# x) (float2Double# y) (float2Double# z))

fnmsubDouble# :: Double# -> Double# -> Double# -> Double#
fnmsubDouble# a b c = fma# (negateDouble# a) b (negateDouble# c)

fnmsubFloat# :: Float# -> Float# -> Float# -> Float#
fnmsubFloat# x y z = double2Float# (fnmsubDouble# (float2Double# x) (float2Double# y) (float2Double# z))

castDoubleToWord64# :: Double# -> Word64#
castDoubleToWord64# a = int2Word# (doubleBits# a)

castWord64ToDouble# :: Word64# -> Double#
castWord64ToDouble# a = doubleFromBits# (word2Int# a)

foreign import prim "c:hs_float_bits" castFloatToWord32# :: Float# -> Word32#

foreign import prim "c:hs_float_from_bits" castWord32ToFloat# :: Word32# -> Float#

decodeDouble_Int64# :: Double# -> (# Int64#, Int# #)
decodeDouble_Int64# a = case decodeFloat (D# a) of (m, I# e) -> case integerToInt m of I# i -> (# i, e #)

decodeFloat_Int# :: Float# -> (# Int#, Int# #)
decodeFloat_Int# a = case decodeFloat (F# a) of (m, I# e) -> case integerToInt m of I# i -> (# i, e #)

decodeDouble_2Int# :: Double# -> (# Int#, Word#, Word#, Int# #)
decodeDouble_2Int# a = case decodeDouble_Int64# a of
  (# m, e #) -> case m <# 0# of
    0# -> (# 1#, uncheckedShiftRL# (int2Word# m) 32#, narrowU32# (int2Word# m), e #)
    _ -> let n = int2Word# (negateInt# m) in (# -1#, uncheckedShiftRL# n 32#, narrowU32# n, e #)

nullAddr# :: Addr#
nullAddr# = int2Addr# 0#

neAddr# :: Addr# -> Addr# -> Int#
neAddr# a b = addr2Int# a /=# addr2Int# b

gtAddr# :: Addr# -> Addr# -> Int#
gtAddr# a b = ltAddr# b a

geAddr# :: Addr# -> Addr# -> Int#
geAddr# a b = leAddr# b a

remAddr# :: Addr# -> Int# -> Int#
remAddr# a n = remInt# (addr2Int# a) n

foreign import prim "c:hs_c_length" cstringLength# :: Addr# -> Int#

foreign import prim "unsafe_coerce" data# :: ByteArray# -> Addr#

byteArrayContents# :: ByteArray# -> Addr#
byteArrayContents# b = plusAddr# (data# b) 16#

mutableByteArrayContents# :: MutableByteArray# s -> Addr#
mutableByteArrayContents# b = plusAddr# (bytesAddr# b) 16#

foreign import prim "addr_read_u8" getChar# :: Addr# -> Int# -> State# s -> (# State# s, Char# #)

foreign import prim "addr_write_8" putChar# :: Addr# -> Int# -> Char# -> State# s -> (# State# s, () #)

readCharOffAddr# :: Addr# -> Int# -> State# s -> (# State# s, Char# #)
readCharOffAddr# p i s = getChar# p i s

writeCharOffAddr# :: Addr# -> Int# -> Char# -> State# s -> State# s
writeCharOffAddr# p i x s = case putChar# p i x s of (# t, _ #) -> t

indexWord8OffAddrAsChar# :: Addr# -> Int# -> Char#
indexWord8OffAddrAsChar# p i = case getChar# p i world# of (# _, x #) -> x

readWord8OffAddrAsChar# :: Addr# -> Int# -> State# s -> (# State# s, Char# #)
readWord8OffAddrAsChar# p i s = getChar# p i s

writeWord8OffAddrAsChar# :: Addr# -> Int# -> Char# -> State# s -> State# s
writeWord8OffAddrAsChar# p i x s = case putChar# p i x s of (# t, _ #) -> t

indexCharArray# :: ByteArray# -> Int# -> Char#
indexCharArray# p i = case getChar# (byteArrayContents# p) i world# of (# _, x #) -> x

readCharArray# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Char# #)
readCharArray# p i s = getChar# (mutableByteArrayContents# p) i s

writeCharArray# :: MutableByteArray# s -> Int# -> Char# -> State# s -> State# s
writeCharArray# p i x s = case putChar# (mutableByteArrayContents# p) i x s of (# t, _ #) -> t

indexWord8ArrayAsChar# :: ByteArray# -> Int# -> Char#
indexWord8ArrayAsChar# p i = case getChar# (byteArrayContents# p) i world# of (# _, x #) -> x

readWord8ArrayAsChar# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Char# #)
readWord8ArrayAsChar# p i s = getChar# (mutableByteArrayContents# p) i s

writeWord8ArrayAsChar# :: MutableByteArray# s -> Int# -> Char# -> State# s -> State# s
writeWord8ArrayAsChar# p i x s = case putChar# (mutableByteArrayContents# p) i x s of (# t, _ #) -> t

foreign import prim "addr_read_u32" getWideChar# :: Addr# -> Int# -> State# s -> (# State# s, Char# #)

foreign import prim "addr_write_32" putWideChar# :: Addr# -> Int# -> Char# -> State# s -> (# State# s, () #)

indexWideCharOffAddr# :: Addr# -> Int# -> Char#
indexWideCharOffAddr# p i = case getWideChar# p (shlI# i 2#) world# of (# _, x #) -> x

readWideCharOffAddr# :: Addr# -> Int# -> State# s -> (# State# s, Char# #)
readWideCharOffAddr# p i s = getWideChar# p (shlI# i 2#) s

writeWideCharOffAddr# :: Addr# -> Int# -> Char# -> State# s -> State# s
writeWideCharOffAddr# p i x s = case putWideChar# p (shlI# i 2#) x s of (# t, _ #) -> t

indexWord8OffAddrAsWideChar# :: Addr# -> Int# -> Char#
indexWord8OffAddrAsWideChar# p i = case getWideChar# p i world# of (# _, x #) -> x

readWord8OffAddrAsWideChar# :: Addr# -> Int# -> State# s -> (# State# s, Char# #)
readWord8OffAddrAsWideChar# p i s = getWideChar# p i s

writeWord8OffAddrAsWideChar# :: Addr# -> Int# -> Char# -> State# s -> State# s
writeWord8OffAddrAsWideChar# p i x s = case putWideChar# p i x s of (# t, _ #) -> t

indexWideCharArray# :: ByteArray# -> Int# -> Char#
indexWideCharArray# p i = case getWideChar# (byteArrayContents# p) (shlI# i 2#) world# of (# _, x #) -> x

readWideCharArray# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Char# #)
readWideCharArray# p i s = getWideChar# (mutableByteArrayContents# p) (shlI# i 2#) s

writeWideCharArray# :: MutableByteArray# s -> Int# -> Char# -> State# s -> State# s
writeWideCharArray# p i x s = case putWideChar# (mutableByteArrayContents# p) (shlI# i 2#) x s of (# t, _ #) -> t

indexWord8ArrayAsWideChar# :: ByteArray# -> Int# -> Char#
indexWord8ArrayAsWideChar# p i = case getWideChar# (byteArrayContents# p) i world# of (# _, x #) -> x

readWord8ArrayAsWideChar# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Char# #)
readWord8ArrayAsWideChar# p i s = getWideChar# (mutableByteArrayContents# p) i s

writeWord8ArrayAsWideChar# :: MutableByteArray# s -> Int# -> Char# -> State# s -> State# s
writeWord8ArrayAsWideChar# p i x s = case putWideChar# (mutableByteArrayContents# p) i x s of (# t, _ #) -> t

foreign import prim "addr_read_64" getInt# :: Addr# -> Int# -> State# s -> (# State# s, Int# #)

foreign import prim "addr_write_64" putInt# :: Addr# -> Int# -> Int# -> State# s -> (# State# s, () #)

indexIntOffAddr# :: Addr# -> Int# -> Int#
indexIntOffAddr# p i = case getInt# p (shlI# i 3#) world# of (# _, x #) -> x

readIntOffAddr# :: Addr# -> Int# -> State# s -> (# State# s, Int# #)
readIntOffAddr# p i s = getInt# p (shlI# i 3#) s

writeIntOffAddr# :: Addr# -> Int# -> Int# -> State# s -> State# s
writeIntOffAddr# p i x s = case putInt# p (shlI# i 3#) x s of (# t, _ #) -> t

indexWord8OffAddrAsInt# :: Addr# -> Int# -> Int#
indexWord8OffAddrAsInt# p i = case getInt# p i world# of (# _, x #) -> x

readWord8OffAddrAsInt# :: Addr# -> Int# -> State# s -> (# State# s, Int# #)
readWord8OffAddrAsInt# p i s = getInt# p i s

writeWord8OffAddrAsInt# :: Addr# -> Int# -> Int# -> State# s -> State# s
writeWord8OffAddrAsInt# p i x s = case putInt# p i x s of (# t, _ #) -> t

indexIntArray# :: ByteArray# -> Int# -> Int#
indexIntArray# p i = case getInt# (byteArrayContents# p) (shlI# i 3#) world# of (# _, x #) -> x

readIntArray# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Int# #)
readIntArray# p i s = getInt# (mutableByteArrayContents# p) (shlI# i 3#) s

writeIntArray# :: MutableByteArray# s -> Int# -> Int# -> State# s -> State# s
writeIntArray# p i x s = case putInt# (mutableByteArrayContents# p) (shlI# i 3#) x s of (# t, _ #) -> t

indexWord8ArrayAsInt# :: ByteArray# -> Int# -> Int#
indexWord8ArrayAsInt# p i = case getInt# (byteArrayContents# p) i world# of (# _, x #) -> x

readWord8ArrayAsInt# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Int# #)
readWord8ArrayAsInt# p i s = getInt# (mutableByteArrayContents# p) i s

writeWord8ArrayAsInt# :: MutableByteArray# s -> Int# -> Int# -> State# s -> State# s
writeWord8ArrayAsInt# p i x s = case putInt# (mutableByteArrayContents# p) i x s of (# t, _ #) -> t

foreign import prim "addr_read_64" getWord# :: Addr# -> Int# -> State# s -> (# State# s, Word# #)

foreign import prim "addr_write_64" putWord# :: Addr# -> Int# -> Word# -> State# s -> (# State# s, () #)

indexWordOffAddr# :: Addr# -> Int# -> Word#
indexWordOffAddr# p i = case getWord# p (shlI# i 3#) world# of (# _, x #) -> x

readWordOffAddr# :: Addr# -> Int# -> State# s -> (# State# s, Word# #)
readWordOffAddr# p i s = getWord# p (shlI# i 3#) s

writeWordOffAddr# :: Addr# -> Int# -> Word# -> State# s -> State# s
writeWordOffAddr# p i x s = case putWord# p (shlI# i 3#) x s of (# t, _ #) -> t

indexWord8OffAddrAsWord# :: Addr# -> Int# -> Word#
indexWord8OffAddrAsWord# p i = case getWord# p i world# of (# _, x #) -> x

readWord8OffAddrAsWord# :: Addr# -> Int# -> State# s -> (# State# s, Word# #)
readWord8OffAddrAsWord# p i s = getWord# p i s

writeWord8OffAddrAsWord# :: Addr# -> Int# -> Word# -> State# s -> State# s
writeWord8OffAddrAsWord# p i x s = case putWord# p i x s of (# t, _ #) -> t

indexWordArray# :: ByteArray# -> Int# -> Word#
indexWordArray# p i = case getWord# (byteArrayContents# p) (shlI# i 3#) world# of (# _, x #) -> x

readWordArray# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Word# #)
readWordArray# p i s = getWord# (mutableByteArrayContents# p) (shlI# i 3#) s

writeWordArray# :: MutableByteArray# s -> Int# -> Word# -> State# s -> State# s
writeWordArray# p i x s = case putWord# (mutableByteArrayContents# p) (shlI# i 3#) x s of (# t, _ #) -> t

indexWord8ArrayAsWord# :: ByteArray# -> Int# -> Word#
indexWord8ArrayAsWord# p i = case getWord# (byteArrayContents# p) i world# of (# _, x #) -> x

readWord8ArrayAsWord# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Word# #)
readWord8ArrayAsWord# p i s = getWord# (mutableByteArrayContents# p) i s

writeWord8ArrayAsWord# :: MutableByteArray# s -> Int# -> Word# -> State# s -> State# s
writeWord8ArrayAsWord# p i x s = case putWord# (mutableByteArrayContents# p) i x s of (# t, _ #) -> t

foreign import prim "addr_read_64" getAddr# :: Addr# -> Int# -> State# s -> (# State# s, Addr# #)

foreign import prim "addr_write_64" putAddr# :: Addr# -> Int# -> Addr# -> State# s -> (# State# s, () #)

indexAddrOffAddr# :: Addr# -> Int# -> Addr#
indexAddrOffAddr# p i = case getAddr# p (shlI# i 3#) world# of (# _, x #) -> x

readAddrOffAddr# :: Addr# -> Int# -> State# s -> (# State# s, Addr# #)
readAddrOffAddr# p i s = getAddr# p (shlI# i 3#) s

writeAddrOffAddr# :: Addr# -> Int# -> Addr# -> State# s -> State# s
writeAddrOffAddr# p i x s = case putAddr# p (shlI# i 3#) x s of (# t, _ #) -> t

indexWord8OffAddrAsAddr# :: Addr# -> Int# -> Addr#
indexWord8OffAddrAsAddr# p i = case getAddr# p i world# of (# _, x #) -> x

readWord8OffAddrAsAddr# :: Addr# -> Int# -> State# s -> (# State# s, Addr# #)
readWord8OffAddrAsAddr# p i s = getAddr# p i s

writeWord8OffAddrAsAddr# :: Addr# -> Int# -> Addr# -> State# s -> State# s
writeWord8OffAddrAsAddr# p i x s = case putAddr# p i x s of (# t, _ #) -> t

indexAddrArray# :: ByteArray# -> Int# -> Addr#
indexAddrArray# p i = case getAddr# (byteArrayContents# p) (shlI# i 3#) world# of (# _, x #) -> x

readAddrArray# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Addr# #)
readAddrArray# p i s = getAddr# (mutableByteArrayContents# p) (shlI# i 3#) s

writeAddrArray# :: MutableByteArray# s -> Int# -> Addr# -> State# s -> State# s
writeAddrArray# p i x s = case putAddr# (mutableByteArrayContents# p) (shlI# i 3#) x s of (# t, _ #) -> t

indexWord8ArrayAsAddr# :: ByteArray# -> Int# -> Addr#
indexWord8ArrayAsAddr# p i = case getAddr# (byteArrayContents# p) i world# of (# _, x #) -> x

readWord8ArrayAsAddr# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Addr# #)
readWord8ArrayAsAddr# p i s = getAddr# (mutableByteArrayContents# p) i s

writeWord8ArrayAsAddr# :: MutableByteArray# s -> Int# -> Addr# -> State# s -> State# s
writeWord8ArrayAsAddr# p i x s = case putAddr# (mutableByteArrayContents# p) i x s of (# t, _ #) -> t

foreign import prim "addr_read_64" getDouble# :: Addr# -> Int# -> State# s -> (# State# s, Double# #)

foreign import prim "addr_write_64" putDouble# :: Addr# -> Int# -> Double# -> State# s -> (# State# s, () #)

indexDoubleOffAddr# :: Addr# -> Int# -> Double#
indexDoubleOffAddr# p i = case getDouble# p (shlI# i 3#) world# of (# _, x #) -> x

readDoubleOffAddr# :: Addr# -> Int# -> State# s -> (# State# s, Double# #)
readDoubleOffAddr# p i s = getDouble# p (shlI# i 3#) s

writeDoubleOffAddr# :: Addr# -> Int# -> Double# -> State# s -> State# s
writeDoubleOffAddr# p i x s = case putDouble# p (shlI# i 3#) x s of (# t, _ #) -> t

indexWord8OffAddrAsDouble# :: Addr# -> Int# -> Double#
indexWord8OffAddrAsDouble# p i = case getDouble# p i world# of (# _, x #) -> x

readWord8OffAddrAsDouble# :: Addr# -> Int# -> State# s -> (# State# s, Double# #)
readWord8OffAddrAsDouble# p i s = getDouble# p i s

writeWord8OffAddrAsDouble# :: Addr# -> Int# -> Double# -> State# s -> State# s
writeWord8OffAddrAsDouble# p i x s = case putDouble# p i x s of (# t, _ #) -> t

indexDoubleArray# :: ByteArray# -> Int# -> Double#
indexDoubleArray# p i = case getDouble# (byteArrayContents# p) (shlI# i 3#) world# of (# _, x #) -> x

readDoubleArray# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Double# #)
readDoubleArray# p i s = getDouble# (mutableByteArrayContents# p) (shlI# i 3#) s

writeDoubleArray# :: MutableByteArray# s -> Int# -> Double# -> State# s -> State# s
writeDoubleArray# p i x s = case putDouble# (mutableByteArrayContents# p) (shlI# i 3#) x s of (# t, _ #) -> t

indexWord8ArrayAsDouble# :: ByteArray# -> Int# -> Double#
indexWord8ArrayAsDouble# p i = case getDouble# (byteArrayContents# p) i world# of (# _, x #) -> x

readWord8ArrayAsDouble# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Double# #)
readWord8ArrayAsDouble# p i s = getDouble# (mutableByteArrayContents# p) i s

writeWord8ArrayAsDouble# :: MutableByteArray# s -> Int# -> Double# -> State# s -> State# s
writeWord8ArrayAsDouble# p i x s = case putDouble# (mutableByteArrayContents# p) i x s of (# t, _ #) -> t

foreign import prim "addr_read_f32" getFloat# :: Addr# -> Int# -> State# s -> (# State# s, Float# #)

foreign import prim "addr_write_f32" putFloat# :: Addr# -> Int# -> Float# -> State# s -> (# State# s, () #)

indexFloatOffAddr# :: Addr# -> Int# -> Float#
indexFloatOffAddr# p i = case getFloat# p (shlI# i 2#) world# of (# _, x #) -> x

readFloatOffAddr# :: Addr# -> Int# -> State# s -> (# State# s, Float# #)
readFloatOffAddr# p i s = getFloat# p (shlI# i 2#) s

writeFloatOffAddr# :: Addr# -> Int# -> Float# -> State# s -> State# s
writeFloatOffAddr# p i x s = case putFloat# p (shlI# i 2#) x s of (# t, _ #) -> t

indexWord8OffAddrAsFloat# :: Addr# -> Int# -> Float#
indexWord8OffAddrAsFloat# p i = case getFloat# p i world# of (# _, x #) -> x

readWord8OffAddrAsFloat# :: Addr# -> Int# -> State# s -> (# State# s, Float# #)
readWord8OffAddrAsFloat# p i s = getFloat# p i s

writeWord8OffAddrAsFloat# :: Addr# -> Int# -> Float# -> State# s -> State# s
writeWord8OffAddrAsFloat# p i x s = case putFloat# p i x s of (# t, _ #) -> t

indexFloatArray# :: ByteArray# -> Int# -> Float#
indexFloatArray# p i = case getFloat# (byteArrayContents# p) (shlI# i 2#) world# of (# _, x #) -> x

readFloatArray# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Float# #)
readFloatArray# p i s = getFloat# (mutableByteArrayContents# p) (shlI# i 2#) s

writeFloatArray# :: MutableByteArray# s -> Int# -> Float# -> State# s -> State# s
writeFloatArray# p i x s = case putFloat# (mutableByteArrayContents# p) (shlI# i 2#) x s of (# t, _ #) -> t

indexWord8ArrayAsFloat# :: ByteArray# -> Int# -> Float#
indexWord8ArrayAsFloat# p i = case getFloat# (byteArrayContents# p) i world# of (# _, x #) -> x

readWord8ArrayAsFloat# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Float# #)
readWord8ArrayAsFloat# p i s = getFloat# (mutableByteArrayContents# p) i s

writeWord8ArrayAsFloat# :: MutableByteArray# s -> Int# -> Float# -> State# s -> State# s
writeWord8ArrayAsFloat# p i x s = case putFloat# (mutableByteArrayContents# p) i x s of (# t, _ #) -> t

foreign import prim "addr_read_64" getStablePtr# :: Addr# -> Int# -> State# s -> (# State# s, StablePtr# a #)

foreign import prim "addr_write_64" putStablePtr# :: Addr# -> Int# -> StablePtr# a -> State# s -> (# State# s, () #)

indexStablePtrOffAddr# :: Addr# -> Int# -> StablePtr# a
indexStablePtrOffAddr# p i = case getStablePtr# p (shlI# i 3#) world# of (# _, x #) -> x

readStablePtrOffAddr# :: Addr# -> Int# -> State# s -> (# State# s, StablePtr# a #)
readStablePtrOffAddr# p i s = getStablePtr# p (shlI# i 3#) s

writeStablePtrOffAddr# :: Addr# -> Int# -> StablePtr# a -> State# s -> State# s
writeStablePtrOffAddr# p i x s = case putStablePtr# p (shlI# i 3#) x s of (# t, _ #) -> t

indexWord8OffAddrAsStablePtr# :: Addr# -> Int# -> StablePtr# a
indexWord8OffAddrAsStablePtr# p i = case getStablePtr# p i world# of (# _, x #) -> x

readWord8OffAddrAsStablePtr# :: Addr# -> Int# -> State# s -> (# State# s, StablePtr# a #)
readWord8OffAddrAsStablePtr# p i s = getStablePtr# p i s

writeWord8OffAddrAsStablePtr# :: Addr# -> Int# -> StablePtr# a -> State# s -> State# s
writeWord8OffAddrAsStablePtr# p i x s = case putStablePtr# p i x s of (# t, _ #) -> t

indexStablePtrArray# :: ByteArray# -> Int# -> StablePtr# a
indexStablePtrArray# p i = case getStablePtr# (byteArrayContents# p) (shlI# i 3#) world# of (# _, x #) -> x

readStablePtrArray# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, StablePtr# a #)
readStablePtrArray# p i s = getStablePtr# (mutableByteArrayContents# p) (shlI# i 3#) s

writeStablePtrArray# :: MutableByteArray# s -> Int# -> StablePtr# a -> State# s -> State# s
writeStablePtrArray# p i x s = case putStablePtr# (mutableByteArrayContents# p) (shlI# i 3#) x s of (# t, _ #) -> t

indexWord8ArrayAsStablePtr# :: ByteArray# -> Int# -> StablePtr# a
indexWord8ArrayAsStablePtr# p i = case getStablePtr# (byteArrayContents# p) i world# of (# _, x #) -> x

readWord8ArrayAsStablePtr# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, StablePtr# a #)
readWord8ArrayAsStablePtr# p i s = getStablePtr# (mutableByteArrayContents# p) i s

writeWord8ArrayAsStablePtr# :: MutableByteArray# s -> Int# -> StablePtr# a -> State# s -> State# s
writeWord8ArrayAsStablePtr# p i x s = case putStablePtr# (mutableByteArrayContents# p) i x s of (# t, _ #) -> t

foreign import prim "addr_read_i8" getInt8# :: Addr# -> Int# -> State# s -> (# State# s, Int8# #)

foreign import prim "addr_write_8" putInt8# :: Addr# -> Int# -> Int8# -> State# s -> (# State# s, () #)

indexInt8OffAddr# :: Addr# -> Int# -> Int8#
indexInt8OffAddr# p i = case getInt8# p i world# of (# _, x #) -> x

readInt8OffAddr# :: Addr# -> Int# -> State# s -> (# State# s, Int8# #)
readInt8OffAddr# p i s = getInt8# p i s

writeInt8OffAddr# :: Addr# -> Int# -> Int8# -> State# s -> State# s
writeInt8OffAddr# p i x s = case putInt8# p i x s of (# t, _ #) -> t

indexWord8OffAddrAsInt8# :: Addr# -> Int# -> Int8#
indexWord8OffAddrAsInt8# p i = case getInt8# p i world# of (# _, x #) -> x

readWord8OffAddrAsInt8# :: Addr# -> Int# -> State# s -> (# State# s, Int8# #)
readWord8OffAddrAsInt8# p i s = getInt8# p i s

writeWord8OffAddrAsInt8# :: Addr# -> Int# -> Int8# -> State# s -> State# s
writeWord8OffAddrAsInt8# p i x s = case putInt8# p i x s of (# t, _ #) -> t

indexInt8Array# :: ByteArray# -> Int# -> Int8#
indexInt8Array# p i = case getInt8# (byteArrayContents# p) i world# of (# _, x #) -> x

readInt8Array# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Int8# #)
readInt8Array# p i s = getInt8# (mutableByteArrayContents# p) i s

writeInt8Array# :: MutableByteArray# s -> Int# -> Int8# -> State# s -> State# s
writeInt8Array# p i x s = case putInt8# (mutableByteArrayContents# p) i x s of (# t, _ #) -> t

indexWord8ArrayAsInt8# :: ByteArray# -> Int# -> Int8#
indexWord8ArrayAsInt8# p i = case getInt8# (byteArrayContents# p) i world# of (# _, x #) -> x

readWord8ArrayAsInt8# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Int8# #)
readWord8ArrayAsInt8# p i s = getInt8# (mutableByteArrayContents# p) i s

writeWord8ArrayAsInt8# :: MutableByteArray# s -> Int# -> Int8# -> State# s -> State# s
writeWord8ArrayAsInt8# p i x s = case putInt8# (mutableByteArrayContents# p) i x s of (# t, _ #) -> t

foreign import prim "addr_read_i16" getInt16# :: Addr# -> Int# -> State# s -> (# State# s, Int16# #)

foreign import prim "addr_write_16" putInt16# :: Addr# -> Int# -> Int16# -> State# s -> (# State# s, () #)

indexInt16OffAddr# :: Addr# -> Int# -> Int16#
indexInt16OffAddr# p i = case getInt16# p (shlI# i 1#) world# of (# _, x #) -> x

readInt16OffAddr# :: Addr# -> Int# -> State# s -> (# State# s, Int16# #)
readInt16OffAddr# p i s = getInt16# p (shlI# i 1#) s

writeInt16OffAddr# :: Addr# -> Int# -> Int16# -> State# s -> State# s
writeInt16OffAddr# p i x s = case putInt16# p (shlI# i 1#) x s of (# t, _ #) -> t

indexWord8OffAddrAsInt16# :: Addr# -> Int# -> Int16#
indexWord8OffAddrAsInt16# p i = case getInt16# p i world# of (# _, x #) -> x

readWord8OffAddrAsInt16# :: Addr# -> Int# -> State# s -> (# State# s, Int16# #)
readWord8OffAddrAsInt16# p i s = getInt16# p i s

writeWord8OffAddrAsInt16# :: Addr# -> Int# -> Int16# -> State# s -> State# s
writeWord8OffAddrAsInt16# p i x s = case putInt16# p i x s of (# t, _ #) -> t

indexInt16Array# :: ByteArray# -> Int# -> Int16#
indexInt16Array# p i = case getInt16# (byteArrayContents# p) (shlI# i 1#) world# of (# _, x #) -> x

readInt16Array# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Int16# #)
readInt16Array# p i s = getInt16# (mutableByteArrayContents# p) (shlI# i 1#) s

writeInt16Array# :: MutableByteArray# s -> Int# -> Int16# -> State# s -> State# s
writeInt16Array# p i x s = case putInt16# (mutableByteArrayContents# p) (shlI# i 1#) x s of (# t, _ #) -> t

indexWord8ArrayAsInt16# :: ByteArray# -> Int# -> Int16#
indexWord8ArrayAsInt16# p i = case getInt16# (byteArrayContents# p) i world# of (# _, x #) -> x

readWord8ArrayAsInt16# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Int16# #)
readWord8ArrayAsInt16# p i s = getInt16# (mutableByteArrayContents# p) i s

writeWord8ArrayAsInt16# :: MutableByteArray# s -> Int# -> Int16# -> State# s -> State# s
writeWord8ArrayAsInt16# p i x s = case putInt16# (mutableByteArrayContents# p) i x s of (# t, _ #) -> t

foreign import prim "addr_read_i32" getInt32# :: Addr# -> Int# -> State# s -> (# State# s, Int32# #)

foreign import prim "addr_write_32" putInt32# :: Addr# -> Int# -> Int32# -> State# s -> (# State# s, () #)

indexInt32OffAddr# :: Addr# -> Int# -> Int32#
indexInt32OffAddr# p i = case getInt32# p (shlI# i 2#) world# of (# _, x #) -> x

readInt32OffAddr# :: Addr# -> Int# -> State# s -> (# State# s, Int32# #)
readInt32OffAddr# p i s = getInt32# p (shlI# i 2#) s

writeInt32OffAddr# :: Addr# -> Int# -> Int32# -> State# s -> State# s
writeInt32OffAddr# p i x s = case putInt32# p (shlI# i 2#) x s of (# t, _ #) -> t

indexWord8OffAddrAsInt32# :: Addr# -> Int# -> Int32#
indexWord8OffAddrAsInt32# p i = case getInt32# p i world# of (# _, x #) -> x

readWord8OffAddrAsInt32# :: Addr# -> Int# -> State# s -> (# State# s, Int32# #)
readWord8OffAddrAsInt32# p i s = getInt32# p i s

writeWord8OffAddrAsInt32# :: Addr# -> Int# -> Int32# -> State# s -> State# s
writeWord8OffAddrAsInt32# p i x s = case putInt32# p i x s of (# t, _ #) -> t

indexInt32Array# :: ByteArray# -> Int# -> Int32#
indexInt32Array# p i = case getInt32# (byteArrayContents# p) (shlI# i 2#) world# of (# _, x #) -> x

readInt32Array# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Int32# #)
readInt32Array# p i s = getInt32# (mutableByteArrayContents# p) (shlI# i 2#) s

writeInt32Array# :: MutableByteArray# s -> Int# -> Int32# -> State# s -> State# s
writeInt32Array# p i x s = case putInt32# (mutableByteArrayContents# p) (shlI# i 2#) x s of (# t, _ #) -> t

indexWord8ArrayAsInt32# :: ByteArray# -> Int# -> Int32#
indexWord8ArrayAsInt32# p i = case getInt32# (byteArrayContents# p) i world# of (# _, x #) -> x

readWord8ArrayAsInt32# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Int32# #)
readWord8ArrayAsInt32# p i s = getInt32# (mutableByteArrayContents# p) i s

writeWord8ArrayAsInt32# :: MutableByteArray# s -> Int# -> Int32# -> State# s -> State# s
writeWord8ArrayAsInt32# p i x s = case putInt32# (mutableByteArrayContents# p) i x s of (# t, _ #) -> t

foreign import prim "addr_read_64" getInt64# :: Addr# -> Int# -> State# s -> (# State# s, Int64# #)

foreign import prim "addr_write_64" putInt64# :: Addr# -> Int# -> Int64# -> State# s -> (# State# s, () #)

indexInt64OffAddr# :: Addr# -> Int# -> Int64#
indexInt64OffAddr# p i = case getInt64# p (shlI# i 3#) world# of (# _, x #) -> x

readInt64OffAddr# :: Addr# -> Int# -> State# s -> (# State# s, Int64# #)
readInt64OffAddr# p i s = getInt64# p (shlI# i 3#) s

writeInt64OffAddr# :: Addr# -> Int# -> Int64# -> State# s -> State# s
writeInt64OffAddr# p i x s = case putInt64# p (shlI# i 3#) x s of (# t, _ #) -> t

indexWord8OffAddrAsInt64# :: Addr# -> Int# -> Int64#
indexWord8OffAddrAsInt64# p i = case getInt64# p i world# of (# _, x #) -> x

readWord8OffAddrAsInt64# :: Addr# -> Int# -> State# s -> (# State# s, Int64# #)
readWord8OffAddrAsInt64# p i s = getInt64# p i s

writeWord8OffAddrAsInt64# :: Addr# -> Int# -> Int64# -> State# s -> State# s
writeWord8OffAddrAsInt64# p i x s = case putInt64# p i x s of (# t, _ #) -> t

indexInt64Array# :: ByteArray# -> Int# -> Int64#
indexInt64Array# p i = case getInt64# (byteArrayContents# p) (shlI# i 3#) world# of (# _, x #) -> x

readInt64Array# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Int64# #)
readInt64Array# p i s = getInt64# (mutableByteArrayContents# p) (shlI# i 3#) s

writeInt64Array# :: MutableByteArray# s -> Int# -> Int64# -> State# s -> State# s
writeInt64Array# p i x s = case putInt64# (mutableByteArrayContents# p) (shlI# i 3#) x s of (# t, _ #) -> t

indexWord8ArrayAsInt64# :: ByteArray# -> Int# -> Int64#
indexWord8ArrayAsInt64# p i = case getInt64# (byteArrayContents# p) i world# of (# _, x #) -> x

readWord8ArrayAsInt64# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Int64# #)
readWord8ArrayAsInt64# p i s = getInt64# (mutableByteArrayContents# p) i s

writeWord8ArrayAsInt64# :: MutableByteArray# s -> Int# -> Int64# -> State# s -> State# s
writeWord8ArrayAsInt64# p i x s = case putInt64# (mutableByteArrayContents# p) i x s of (# t, _ #) -> t

foreign import prim "addr_read_u8" getWord8# :: Addr# -> Int# -> State# s -> (# State# s, Word8# #)

foreign import prim "addr_write_8" putWord8# :: Addr# -> Int# -> Word8# -> State# s -> (# State# s, () #)

indexWord8OffAddr# :: Addr# -> Int# -> Word8#
indexWord8OffAddr# p i = case getWord8# p i world# of (# _, x #) -> x

readWord8OffAddr# :: Addr# -> Int# -> State# s -> (# State# s, Word8# #)
readWord8OffAddr# p i s = getWord8# p i s

writeWord8OffAddr# :: Addr# -> Int# -> Word8# -> State# s -> State# s
writeWord8OffAddr# p i x s = case putWord8# p i x s of (# t, _ #) -> t

indexWord8Array# :: ByteArray# -> Int# -> Word8#
indexWord8Array# p i = case getWord8# (byteArrayContents# p) i world# of (# _, x #) -> x

readWord8Array# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Word8# #)
readWord8Array# p i s = getWord8# (mutableByteArrayContents# p) i s

writeWord8Array# :: MutableByteArray# s -> Int# -> Word8# -> State# s -> State# s
writeWord8Array# p i x s = case putWord8# (mutableByteArrayContents# p) i x s of (# t, _ #) -> t

foreign import prim "addr_read_u16" getWord16# :: Addr# -> Int# -> State# s -> (# State# s, Word16# #)

foreign import prim "addr_write_16" putWord16# :: Addr# -> Int# -> Word16# -> State# s -> (# State# s, () #)

indexWord16OffAddr# :: Addr# -> Int# -> Word16#
indexWord16OffAddr# p i = case getWord16# p (shlI# i 1#) world# of (# _, x #) -> x

readWord16OffAddr# :: Addr# -> Int# -> State# s -> (# State# s, Word16# #)
readWord16OffAddr# p i s = getWord16# p (shlI# i 1#) s

writeWord16OffAddr# :: Addr# -> Int# -> Word16# -> State# s -> State# s
writeWord16OffAddr# p i x s = case putWord16# p (shlI# i 1#) x s of (# t, _ #) -> t

indexWord8OffAddrAsWord16# :: Addr# -> Int# -> Word16#
indexWord8OffAddrAsWord16# p i = case getWord16# p i world# of (# _, x #) -> x

readWord8OffAddrAsWord16# :: Addr# -> Int# -> State# s -> (# State# s, Word16# #)
readWord8OffAddrAsWord16# p i s = getWord16# p i s

writeWord8OffAddrAsWord16# :: Addr# -> Int# -> Word16# -> State# s -> State# s
writeWord8OffAddrAsWord16# p i x s = case putWord16# p i x s of (# t, _ #) -> t

indexWord16Array# :: ByteArray# -> Int# -> Word16#
indexWord16Array# p i = case getWord16# (byteArrayContents# p) (shlI# i 1#) world# of (# _, x #) -> x

readWord16Array# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Word16# #)
readWord16Array# p i s = getWord16# (mutableByteArrayContents# p) (shlI# i 1#) s

writeWord16Array# :: MutableByteArray# s -> Int# -> Word16# -> State# s -> State# s
writeWord16Array# p i x s = case putWord16# (mutableByteArrayContents# p) (shlI# i 1#) x s of (# t, _ #) -> t

indexWord8ArrayAsWord16# :: ByteArray# -> Int# -> Word16#
indexWord8ArrayAsWord16# p i = case getWord16# (byteArrayContents# p) i world# of (# _, x #) -> x

readWord8ArrayAsWord16# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Word16# #)
readWord8ArrayAsWord16# p i s = getWord16# (mutableByteArrayContents# p) i s

writeWord8ArrayAsWord16# :: MutableByteArray# s -> Int# -> Word16# -> State# s -> State# s
writeWord8ArrayAsWord16# p i x s = case putWord16# (mutableByteArrayContents# p) i x s of (# t, _ #) -> t

foreign import prim "addr_read_u32" getWord32# :: Addr# -> Int# -> State# s -> (# State# s, Word32# #)

foreign import prim "addr_write_32" putWord32# :: Addr# -> Int# -> Word32# -> State# s -> (# State# s, () #)

indexWord32OffAddr# :: Addr# -> Int# -> Word32#
indexWord32OffAddr# p i = case getWord32# p (shlI# i 2#) world# of (# _, x #) -> x

readWord32OffAddr# :: Addr# -> Int# -> State# s -> (# State# s, Word32# #)
readWord32OffAddr# p i s = getWord32# p (shlI# i 2#) s

writeWord32OffAddr# :: Addr# -> Int# -> Word32# -> State# s -> State# s
writeWord32OffAddr# p i x s = case putWord32# p (shlI# i 2#) x s of (# t, _ #) -> t

indexWord8OffAddrAsWord32# :: Addr# -> Int# -> Word32#
indexWord8OffAddrAsWord32# p i = case getWord32# p i world# of (# _, x #) -> x

readWord8OffAddrAsWord32# :: Addr# -> Int# -> State# s -> (# State# s, Word32# #)
readWord8OffAddrAsWord32# p i s = getWord32# p i s

writeWord8OffAddrAsWord32# :: Addr# -> Int# -> Word32# -> State# s -> State# s
writeWord8OffAddrAsWord32# p i x s = case putWord32# p i x s of (# t, _ #) -> t

indexWord32Array# :: ByteArray# -> Int# -> Word32#
indexWord32Array# p i = case getWord32# (byteArrayContents# p) (shlI# i 2#) world# of (# _, x #) -> x

readWord32Array# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Word32# #)
readWord32Array# p i s = getWord32# (mutableByteArrayContents# p) (shlI# i 2#) s

writeWord32Array# :: MutableByteArray# s -> Int# -> Word32# -> State# s -> State# s
writeWord32Array# p i x s = case putWord32# (mutableByteArrayContents# p) (shlI# i 2#) x s of (# t, _ #) -> t

indexWord8ArrayAsWord32# :: ByteArray# -> Int# -> Word32#
indexWord8ArrayAsWord32# p i = case getWord32# (byteArrayContents# p) i world# of (# _, x #) -> x

readWord8ArrayAsWord32# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Word32# #)
readWord8ArrayAsWord32# p i s = getWord32# (mutableByteArrayContents# p) i s

writeWord8ArrayAsWord32# :: MutableByteArray# s -> Int# -> Word32# -> State# s -> State# s
writeWord8ArrayAsWord32# p i x s = case putWord32# (mutableByteArrayContents# p) i x s of (# t, _ #) -> t

foreign import prim "addr_read_64" getWord64# :: Addr# -> Int# -> State# s -> (# State# s, Word64# #)

foreign import prim "addr_write_64" putWord64# :: Addr# -> Int# -> Word64# -> State# s -> (# State# s, () #)

indexWord64OffAddr# :: Addr# -> Int# -> Word64#
indexWord64OffAddr# p i = case getWord64# p (shlI# i 3#) world# of (# _, x #) -> x

readWord64OffAddr# :: Addr# -> Int# -> State# s -> (# State# s, Word64# #)
readWord64OffAddr# p i s = getWord64# p (shlI# i 3#) s

writeWord64OffAddr# :: Addr# -> Int# -> Word64# -> State# s -> State# s
writeWord64OffAddr# p i x s = case putWord64# p (shlI# i 3#) x s of (# t, _ #) -> t

indexWord8OffAddrAsWord64# :: Addr# -> Int# -> Word64#
indexWord8OffAddrAsWord64# p i = case getWord64# p i world# of (# _, x #) -> x

readWord8OffAddrAsWord64# :: Addr# -> Int# -> State# s -> (# State# s, Word64# #)
readWord8OffAddrAsWord64# p i s = getWord64# p i s

writeWord8OffAddrAsWord64# :: Addr# -> Int# -> Word64# -> State# s -> State# s
writeWord8OffAddrAsWord64# p i x s = case putWord64# p i x s of (# t, _ #) -> t

indexWord64Array# :: ByteArray# -> Int# -> Word64#
indexWord64Array# p i = case getWord64# (byteArrayContents# p) (shlI# i 3#) world# of (# _, x #) -> x

readWord64Array# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Word64# #)
readWord64Array# p i s = getWord64# (mutableByteArrayContents# p) (shlI# i 3#) s

writeWord64Array# :: MutableByteArray# s -> Int# -> Word64# -> State# s -> State# s
writeWord64Array# p i x s = case putWord64# (mutableByteArrayContents# p) (shlI# i 3#) x s of (# t, _ #) -> t

indexWord8ArrayAsWord64# :: ByteArray# -> Int# -> Word64#
indexWord8ArrayAsWord64# p i = case getWord64# (byteArrayContents# p) i world# of (# _, x #) -> x

readWord8ArrayAsWord64# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Word64# #)
readWord8ArrayAsWord64# p i s = getWord64# (mutableByteArrayContents# p) i s

writeWord8ArrayAsWord64# :: MutableByteArray# s -> Int# -> Word64# -> State# s -> State# s
writeWord8ArrayAsWord64# p i x s = case putWord64# (mutableByteArrayContents# p) i x s of (# t, _ #) -> t

foreign import prim "c:hs_move" move# :: Addr# -> Addr# -> Int# -> State# s -> (# State# s, Int# #)

foreign import prim "c:hs_set_bytes" fill# :: Addr# -> Int# -> Int# -> State# s -> (# State# s, Int# #)

foreign import prim "c:hs_compare" compare# :: Addr# -> Addr# -> Int# -> State# s -> (# State# s, Int# #)

foreign import prim "c:hs_shrink" shrink# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Int# #)

foreign import prim "c:hs_shrink" shrinkA# :: MutableArray# s a -> Int# -> State# s -> (# State# s, Int# #)

foreign import prim "c:hs_new_raw" newByteArray# :: Int# -> State# s -> (# State# s, MutableByteArray# s #)

foreign import prim "c:hs_new_pinned" newAlignedPinnedByteArray# :: Int# -> Int# -> State# s -> (# State# s, MutableByteArray# s #)

newPinnedByteArray# :: Int# -> State# s -> (# State# s, MutableByteArray# s #)
newPinnedByteArray# n s = newAlignedPinnedByteArray# n 16# s

foreign import prim "c:hs_is_pinned" isByteArrayPinned# :: ByteArray# -> Int#

foreign import prim "c:hs_is_pinned" isMutableByteArrayPinned# :: MutableByteArray# s -> Int#

foreign import prim "size_bytes" sizeofByteArray# :: ByteArray# -> Int#

foreign import prim "size_bytes" sizeofMutableByteArray# :: MutableByteArray# s -> Int#

getSizeofMutableByteArray# :: MutableByteArray# s -> State# s -> (# State# s, Int# #)
getSizeofMutableByteArray# b s = case sizeofMutableByteArray# b of n -> (# s, n #)

shrinkMutableByteArray# :: MutableByteArray# s -> Int# -> State# s -> State# s
shrinkMutableByteArray# b n s = case shrink# b n s of (# t, _ #) -> t

resizeMutableByteArray# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, MutableByteArray# s #)
resizeMutableByteArray# b n s = case sizeofMutableByteArray# b of
  m -> case n <=# m of
    0# -> case newByteArray# n s of (# t, c #) -> case copyMutableByteArray# b 0# c 0# m t of u -> (# u, c #)
    _ -> case shrink# b n s of (# t, _ #) -> (# t, b #)

foreign import prim "unsafe_coerce" frozen# :: MutableByteArray# s -> ByteArray#

foreign import prim "unsafe_coerce" thawed# :: ByteArray# -> MutableByteArray# s

unsafeFreezeByteArray# :: MutableByteArray# s -> State# s -> (# State# s, ByteArray# #)
unsafeFreezeByteArray# b s = (# s, frozen# b #)

unsafeThawByteArray# :: ByteArray# -> State# s -> (# State# s, MutableByteArray# s #)
unsafeThawByteArray# b s = (# s, thawed# b #)

copyByteArray# :: ByteArray# -> Int# -> MutableByteArray# s -> Int# -> Int# -> State# s -> State# s
copyByteArray# a i b j n s = case move# (plusAddr# (mutableByteArrayContents# b) j) (plusAddr# (byteArrayContents# a) i) n s of (# t, _ #) -> t

copyMutableByteArray# :: MutableByteArray# s -> Int# -> MutableByteArray# s -> Int# -> Int# -> State# s -> State# s
copyMutableByteArray# a i b j n s = case move# (plusAddr# (mutableByteArrayContents# b) j) (plusAddr# (mutableByteArrayContents# a) i) n s of (# t, _ #) -> t

copyMutableByteArrayNonOverlapping# :: MutableByteArray# s -> Int# -> MutableByteArray# s -> Int# -> Int# -> State# s -> State# s
copyMutableByteArrayNonOverlapping# a i b j n s = case move# (plusAddr# (mutableByteArrayContents# b) j) (plusAddr# (mutableByteArrayContents# a) i) n s of (# t, _ #) -> t

copyByteArrayToAddr# :: ByteArray# -> Int# -> Addr# -> Int# -> State# s -> State# s
copyByteArrayToAddr# a i p n s = case move# p (plusAddr# (byteArrayContents# a) i) n s of (# t, _ #) -> t

copyMutableByteArrayToAddr# :: MutableByteArray# s -> Int# -> Addr# -> Int# -> State# s -> State# s
copyMutableByteArrayToAddr# a i p n s = case move# p (plusAddr# (mutableByteArrayContents# a) i) n s of (# t, _ #) -> t

copyAddrToByteArray# :: Addr# -> MutableByteArray# s -> Int# -> Int# -> State# s -> State# s
copyAddrToByteArray# p b j n s = case move# (plusAddr# (mutableByteArrayContents# b) j) p n s of (# t, _ #) -> t

copyAddrToAddr# :: Addr# -> Addr# -> Int# -> State# s -> State# s
copyAddrToAddr# p q n s = case move# q p n s of (# t, _ #) -> t

copyAddrToAddrNonOverlapping# :: Addr# -> Addr# -> Int# -> State# s -> State# s
copyAddrToAddrNonOverlapping# p q n s = case move# q p n s of (# t, _ #) -> t

setByteArray# :: MutableByteArray# s -> Int# -> Int# -> Int# -> State# s -> State# s
setByteArray# a i n x s = case fill# (plusAddr# (mutableByteArrayContents# a) i) x n s of (# t, _ #) -> t

setAddrRange# :: Addr# -> Int# -> Int# -> State# s -> State# s
setAddrRange# a n x s = case fill# a x n s of (# t, _ #) -> t

compareByteArrays# :: ByteArray# -> Int# -> ByteArray# -> Int# -> Int# -> Int#
compareByteArrays# a i b j n = case compare# (plusAddr# (byteArrayContents# a) i) (plusAddr# (byteArrayContents# b) j) n world# of (# _, r #) -> r

fetchAddIntArray# :: MutableByteArray# s -> Int# -> Int# -> State# s -> (# State# s, Int# #)
fetchAddIntArray# a i y s = case readIntArray# a i s of (# t, x #) -> case writeIntArray# a i (x +# y) t of u -> (# u, x #)

fetchAddWordAddr# :: Addr# -> Word# -> State# s -> (# State# s, Word# #)
fetchAddWordAddr# p y s = case readWordOffAddr# p 0# s of (# t, x #) -> case writeWordOffAddr# p 0# (plusWord# x y) t of u -> (# u, x #)

fetchSubIntArray# :: MutableByteArray# s -> Int# -> Int# -> State# s -> (# State# s, Int# #)
fetchSubIntArray# a i y s = case readIntArray# a i s of (# t, x #) -> case writeIntArray# a i (x -# y) t of u -> (# u, x #)

fetchSubWordAddr# :: Addr# -> Word# -> State# s -> (# State# s, Word# #)
fetchSubWordAddr# p y s = case readWordOffAddr# p 0# s of (# t, x #) -> case writeWordOffAddr# p 0# (minusWord# x y) t of u -> (# u, x #)

fetchAndIntArray# :: MutableByteArray# s -> Int# -> Int# -> State# s -> (# State# s, Int# #)
fetchAndIntArray# a i y s = case readIntArray# a i s of (# t, x #) -> case writeIntArray# a i (andI# x y) t of u -> (# u, x #)

fetchAndWordAddr# :: Addr# -> Word# -> State# s -> (# State# s, Word# #)
fetchAndWordAddr# p y s = case readWordOffAddr# p 0# s of (# t, x #) -> case writeWordOffAddr# p 0# (and# x y) t of u -> (# u, x #)

fetchNandIntArray# :: MutableByteArray# s -> Int# -> Int# -> State# s -> (# State# s, Int# #)
fetchNandIntArray# a i y s = case readIntArray# a i s of (# t, x #) -> case writeIntArray# a i (notI# (andI# x y)) t of u -> (# u, x #)

fetchNandWordAddr# :: Addr# -> Word# -> State# s -> (# State# s, Word# #)
fetchNandWordAddr# p y s = case readWordOffAddr# p 0# s of (# t, x #) -> case writeWordOffAddr# p 0# (not# (and# x y)) t of u -> (# u, x #)

fetchOrIntArray# :: MutableByteArray# s -> Int# -> Int# -> State# s -> (# State# s, Int# #)
fetchOrIntArray# a i y s = case readIntArray# a i s of (# t, x #) -> case writeIntArray# a i (orI# x y) t of u -> (# u, x #)

fetchOrWordAddr# :: Addr# -> Word# -> State# s -> (# State# s, Word# #)
fetchOrWordAddr# p y s = case readWordOffAddr# p 0# s of (# t, x #) -> case writeWordOffAddr# p 0# (or# x y) t of u -> (# u, x #)

fetchXorIntArray# :: MutableByteArray# s -> Int# -> Int# -> State# s -> (# State# s, Int# #)
fetchXorIntArray# a i y s = case readIntArray# a i s of (# t, x #) -> case writeIntArray# a i (xorI# x y) t of u -> (# u, x #)

fetchXorWordAddr# :: Addr# -> Word# -> State# s -> (# State# s, Word# #)
fetchXorWordAddr# p y s = case readWordOffAddr# p 0# s of (# t, x #) -> case writeWordOffAddr# p 0# (xor# x y) t of u -> (# u, x #)

atomicReadIntArray# :: MutableByteArray# s -> Int# -> State# s -> (# State# s, Int# #)
atomicReadIntArray# a i s = readIntArray# a i s

atomicWriteIntArray# :: MutableByteArray# s -> Int# -> Int# -> State# s -> State# s
atomicWriteIntArray# a i x s = writeIntArray# a i x s

atomicReadWordAddr# :: Addr# -> State# s -> (# State# s, Word# #)
atomicReadWordAddr# p s = readWordOffAddr# p 0# s

atomicWriteWordAddr# :: Addr# -> Word# -> State# s -> State# s
atomicWriteWordAddr# p x s = writeWordOffAddr# p 0# x s

casIntArray# :: MutableByteArray# s -> Int# -> Int# -> Int# -> State# s -> (# State# s, Int# #)
casIntArray# a i old new s = case readIntArray# a i s of
  (# t, x #) -> case x ==# old of 0# -> (# t, x #); _ -> case writeIntArray# a i new t of u -> (# u, x #)

casInt8Array# :: MutableByteArray# s -> Int# -> Int8# -> Int8# -> State# s -> (# State# s, Int8# #)
casInt8Array# a i old new s = case readInt8Array# a i s of
  (# t, x #) -> case x ==# old of 0# -> (# t, x #); _ -> case writeInt8Array# a i new t of u -> (# u, x #)

casInt16Array# :: MutableByteArray# s -> Int# -> Int16# -> Int16# -> State# s -> (# State# s, Int16# #)
casInt16Array# a i old new s = case readInt16Array# a i s of
  (# t, x #) -> case x ==# old of 0# -> (# t, x #); _ -> case writeInt16Array# a i new t of u -> (# u, x #)

casInt32Array# :: MutableByteArray# s -> Int# -> Int32# -> Int32# -> State# s -> (# State# s, Int32# #)
casInt32Array# a i old new s = case readInt32Array# a i s of
  (# t, x #) -> case x ==# old of 0# -> (# t, x #); _ -> case writeInt32Array# a i new t of u -> (# u, x #)

casInt64Array# :: MutableByteArray# s -> Int# -> Int64# -> Int64# -> State# s -> (# State# s, Int64# #)
casInt64Array# a i old new s = case readInt64Array# a i s of
  (# t, x #) -> case x ==# old of 0# -> (# t, x #); _ -> case writeInt64Array# a i new t of u -> (# u, x #)

atomicCasAddrAddr# :: Addr# -> Addr# -> Addr# -> State# s -> (# State# s, Addr# #)
atomicCasAddrAddr# p old new s = case readAddrOffAddr# p 0# s of
  (# t, x #) -> case eqAddr# x old of 0# -> (# t, x #); _ -> case writeAddrOffAddr# p 0# new t of u -> (# u, x #)

atomicCasWordAddr# :: Addr# -> Word# -> Word# -> State# s -> (# State# s, Word# #)
atomicCasWordAddr# p old new s = case readWordOffAddr# p 0# s of
  (# t, x #) -> case eqWord# x old of 0# -> (# t, x #); _ -> case writeWordOffAddr# p 0# new t of u -> (# u, x #)

atomicCasWord8Addr# :: Addr# -> Word8# -> Word8# -> State# s -> (# State# s, Word8# #)
atomicCasWord8Addr# p old new s = case readWord8OffAddr# p 0# s of
  (# t, x #) -> case eqWord# x old of 0# -> (# t, x #); _ -> case writeWord8OffAddr# p 0# new t of u -> (# u, x #)

atomicCasWord16Addr# :: Addr# -> Word16# -> Word16# -> State# s -> (# State# s, Word16# #)
atomicCasWord16Addr# p old new s = case readWord16OffAddr# p 0# s of
  (# t, x #) -> case eqWord# x old of 0# -> (# t, x #); _ -> case writeWord16OffAddr# p 0# new t of u -> (# u, x #)

atomicCasWord32Addr# :: Addr# -> Word32# -> Word32# -> State# s -> (# State# s, Word32# #)
atomicCasWord32Addr# p old new s = case readWord32OffAddr# p 0# s of
  (# t, x #) -> case eqWord# x old of 0# -> (# t, x #); _ -> case writeWord32OffAddr# p 0# new t of u -> (# u, x #)

atomicCasWord64Addr# :: Addr# -> Word64# -> Word64# -> State# s -> (# State# s, Word64# #)
atomicCasWord64Addr# p old new s = case readWord64OffAddr# p 0# s of
  (# t, x #) -> case eqWord# x old of 0# -> (# t, x #); _ -> case writeWord64OffAddr# p 0# new t of u -> (# u, x #)

atomicExchangeAddrAddr# :: Addr# -> Addr# -> State# s -> (# State# s, Addr# #)
atomicExchangeAddrAddr# p new s = case readAddrOffAddr# p 0# s of (# t, x #) -> case writeAddrOffAddr# p 0# new t of u -> (# u, x #)

atomicExchangeWordAddr# :: Addr# -> Word# -> State# s -> (# State# s, Word# #)
atomicExchangeWordAddr# p new s = case readWordOffAddr# p 0# s of (# t, x #) -> case writeWordOffAddr# p 0# new t of u -> (# u, x #)

foreign import prim "c:hs_same" same# :: a -> a -> State# s -> (# State# s, Int# #)

foreign import prim "c:hs_clone_array" cloneA# :: Array# a -> Int# -> Int# -> State# s -> (# State# s, MutableArray# s a #)

foreign import prim "c:hs_copy_array" copyA# :: Array# a -> Int# -> MutableArray# s a -> Int# -> Int# -> State# s -> (# State# s, Int# #)

foreign import prim "write_array" put# :: MutableArray# s a -> Int# -> a -> State# s -> (# State# s, () #)

foreign import prim "new_array" newArray# :: Int# -> a -> State# s -> (# State# s, MutableArray# s a #)

foreign import prim "read_array" readArray# :: MutableArray# s a -> Int# -> State# s -> (# State# s, a #)

writeArray# :: MutableArray# s a -> Int# -> a -> State# s -> State# s
writeArray# a i x s = case put# a i x s of (# t, _ #) -> t

foreign import prim "index_array" indexArray# :: Array# a -> Int# -> (# a #)

foreign import prim "size_array" sizeofArray# :: Array# a -> Int#

foreign import prim "size_array" sizeofMutableArray# :: MutableArray# s a -> Int#

unsafeFreezeArray# :: MutableArray# s a -> State# s -> (# State# s, Array# a #)
unsafeFreezeArray# a s = (# s, unsafeFreeze# a #)

unsafeThawArray# :: Array# a -> State# s -> (# State# s, MutableArray# s a #)
unsafeThawArray# a s = (# s, unsafeThaw# a #)

copyArray# :: Array# a -> Int# -> MutableArray# s a -> Int# -> Int# -> State# s -> State# s
copyArray# a i b j n s = case copyA# a i b j n s of (# t, _ #) -> t

copyMutableArray# :: MutableArray# s a -> Int# -> MutableArray# s a -> Int# -> Int# -> State# s -> State# s
copyMutableArray# a i b j n s = case copyA# (unsafeFreeze# a) i b j n s of (# t, _ #) -> t

cloneArray# :: Array# a -> Int# -> Int# -> Array# a
cloneArray# a i n = case cloneA# a i n world# of (# _, b #) -> unsafeFreeze# b

cloneMutableArray# :: MutableArray# s a -> Int# -> Int# -> State# s -> (# State# s, MutableArray# s a #)
cloneMutableArray# a i n s = cloneA# (unsafeFreeze# a) i n s

freezeArray# :: MutableArray# s a -> Int# -> Int# -> State# s -> (# State# s, Array# a #)
freezeArray# a i n s = case cloneA# (unsafeFreeze# a) i n s of (# t, b #) -> (# t, unsafeFreeze# b #)

thawArray# :: Array# a -> Int# -> Int# -> State# s -> (# State# s, MutableArray# s a #)
thawArray# a i n s = cloneA# a i n s

casArray# :: MutableArray# s a -> Int# -> a -> a -> State# s -> (# State# s, Int#, a #)
casArray# a i old new s = case readArray# a i s of
  (# t, x #) -> case same# x old t of
    (# u, 0# #) -> (# u, 1#, x #)
    (# u, _ #) -> case writeArray# a i new u of v -> (# v, 0#, new #)

foreign import prim "new_array" newSmallArray# :: Int# -> a -> State# s -> (# State# s, SmallMutableArray# s a #)

foreign import prim "read_array" readSmallArray# :: SmallMutableArray# s a -> Int# -> State# s -> (# State# s, a #)

writeSmallArray# :: SmallMutableArray# s a -> Int# -> a -> State# s -> State# s
writeSmallArray# a i x s = case put# a i x s of (# t, _ #) -> t

foreign import prim "index_array" indexSmallArray# :: SmallArray# a -> Int# -> (# a #)

foreign import prim "size_array" sizeofSmallArray# :: SmallArray# a -> Int#

foreign import prim "size_array" sizeofSmallMutableArray# :: SmallMutableArray# s a -> Int#

unsafeFreezeSmallArray# :: SmallMutableArray# s a -> State# s -> (# State# s, SmallArray# a #)
unsafeFreezeSmallArray# a s = (# s, unsafeFreeze# a #)

unsafeThawSmallArray# :: SmallArray# a -> State# s -> (# State# s, SmallMutableArray# s a #)
unsafeThawSmallArray# a s = (# s, unsafeThaw# a #)

copySmallArray# :: SmallArray# a -> Int# -> SmallMutableArray# s a -> Int# -> Int# -> State# s -> State# s
copySmallArray# a i b j n s = case copyA# a i b j n s of (# t, _ #) -> t

copySmallMutableArray# :: SmallMutableArray# s a -> Int# -> SmallMutableArray# s a -> Int# -> Int# -> State# s -> State# s
copySmallMutableArray# a i b j n s = case copyA# (unsafeFreeze# a) i b j n s of (# t, _ #) -> t

cloneSmallArray# :: SmallArray# a -> Int# -> Int# -> SmallArray# a
cloneSmallArray# a i n = case cloneA# a i n world# of (# _, b #) -> unsafeFreeze# b

cloneSmallMutableArray# :: SmallMutableArray# s a -> Int# -> Int# -> State# s -> (# State# s, SmallMutableArray# s a #)
cloneSmallMutableArray# a i n s = cloneA# (unsafeFreeze# a) i n s

freezeSmallArray# :: SmallMutableArray# s a -> Int# -> Int# -> State# s -> (# State# s, SmallArray# a #)
freezeSmallArray# a i n s = case cloneA# (unsafeFreeze# a) i n s of (# t, b #) -> (# t, unsafeFreeze# b #)

thawSmallArray# :: SmallArray# a -> Int# -> Int# -> State# s -> (# State# s, SmallMutableArray# s a #)
thawSmallArray# a i n s = cloneA# a i n s

casSmallArray# :: SmallMutableArray# s a -> Int# -> a -> a -> State# s -> (# State# s, Int#, a #)
casSmallArray# a i old new s = case readSmallArray# a i s of
  (# t, x #) -> case same# x old t of
    (# u, 0# #) -> (# u, 1#, x #)
    (# u, _ #) -> case writeSmallArray# a i new u of v -> (# v, 0#, new #)

getSizeofSmallMutableArray# :: SmallMutableArray# s a -> State# s -> (# State# s, Int# #)
getSizeofSmallMutableArray# a s = case sizeofSmallMutableArray# a of n -> (# s, n #)

shrinkSmallMutableArray# :: SmallMutableArray# s a -> Int# -> State# s -> State# s
shrinkSmallMutableArray# a n s = case shrinkA# a n s of (# t, _ #) -> t

foreign import prim "new_mutvar" newMutVar# :: a -> State# s -> (# State# s, MutVar# s a #)

foreign import prim "read_mutvar" readMutVar# :: MutVar# s a -> State# s -> (# State# s, a #)

foreign import prim "write_mutvar" setV# :: MutVar# s a -> a -> State# s -> (# State# s, () #)

writeMutVar# :: MutVar# s a -> a -> State# s -> State# s
writeMutVar# v x s = case setV# v x s of (# t, _ #) -> t

atomicSwapMutVar# :: MutVar# s a -> a -> State# s -> (# State# s, a #)
atomicSwapMutVar# v x s = case readMutVar# v s of (# t, y #) -> case writeMutVar# v x t of u -> (# u, y #)

atomicModifyMutVar2# :: MutVar# s a -> (a -> c) -> State# s -> (# State# s, a, c #)
atomicModifyMutVar2# v f s = case hold# 1# s of
  (# s1, _ #) -> case readMutVar# v s1 of
    (# s2, x #) ->
      let r = f x
       in case writeMutVar# v (case unsafeCoerce# r of (a, _) -> a) s2 of
            s3 -> case hold# 0# s3 of (# s4, _ #) -> (# s4, x, r #)

atomicModifyMutVar_# :: MutVar# s a -> (a -> a) -> State# s -> (# State# s, a, a #)
atomicModifyMutVar_# v f s = case hold# 1# s of
  (# s1, _ #) -> case readMutVar# v s1 of
    (# s2, x #) ->
      let r = f x
       in case writeMutVar# v r s2 of s3 -> case hold# 0# s3 of (# s4, _ #) -> (# s4, x, r #)

casMutVar# :: MutVar# s a -> a -> a -> State# s -> (# State# s, Int#, a #)
casMutVar# v old new s = case readMutVar# v s of
  (# t, x #) -> case same# x old t of
    (# u, 0# #) -> (# u, 1#, x #)
    (# u, _ #) -> case writeMutVar# v new u of w -> (# w, 0#, new #)

reallyUnsafePtrEquality# :: a -> b -> Int#
reallyUnsafePtrEquality# a b = case same# a (unsafeCoerce# b) world# of (# _, r #) -> r

foreign import prim "ptr_eq" sameByteArray# :: ByteArray# -> ByteArray# -> Int#

foreign import prim "ptr_eq" sameMutableByteArray# :: MutableByteArray# s -> MutableByteArray# s -> Int#

foreign import prim "ptr_eq" sameArray# :: Array# a -> Array# a -> Int#

foreign import prim "ptr_eq" sameMutableArray# :: MutableArray# s a -> MutableArray# s a -> Int#

foreign import prim "ptr_eq" sameSmallArray# :: SmallArray# a -> SmallArray# a -> Int#

foreign import prim "ptr_eq" sameSmallMutableArray# :: SmallMutableArray# s a -> SmallMutableArray# s a -> Int#

foreign import prim "ptr_eq" sameMutVar# :: MutVar# s a -> MutVar# s a -> Int#

foreign import prim "ptr_eq" sameTVar# :: TVar# s a -> TVar# s a -> Int#

foreign import prim "ptr_eq" sameMVar# :: MVar# s a -> MVar# s a -> Int#

foreign import prim "ptr_eq" samePromptTag# :: PromptTag# a -> PromptTag# a -> Int#

foreign import prim "ptr_eq" sameIOPort# :: IOPort# s a -> IOPort# s a -> Int#

foreign import prim "catch" catch# :: (State# RealWorld -> (# State# RealWorld, a #)) -> (b -> State# RealWorld -> (# State# RealWorld, a #)) -> State# RealWorld -> (# State# RealWorld, a #)

raiseIO# :: a -> State# RealWorld -> (# State# RealWorld, b #)
raiseIO# e s = case raise# e of (# x #) -> (# s, x #)

raiseDivZero# :: (# #) -> b
raiseDivZero# _ = raise# (toException DivideByZero)

raiseOverflow# :: (# #) -> b
raiseOverflow# _ = raise# (toException Overflow)

raiseUnderflow# :: (# #) -> b
raiseUnderflow# _ = raise# (toException Underflow)

unmaskAsyncExceptions# :: (State# RealWorld -> (# State# RealWorld, a #)) -> State# RealWorld -> (# State# RealWorld, a #)
unmaskAsyncExceptions# io s = unIO (withMask 0 (IO io)) s

maskAsyncExceptions# :: (State# RealWorld -> (# State# RealWorld, a #)) -> State# RealWorld -> (# State# RealWorld, a #)
maskAsyncExceptions# io s = unIO (withMask 1 (IO io)) s

maskUninterruptible# :: (State# RealWorld -> (# State# RealWorld, a #)) -> State# RealWorld -> (# State# RealWorld, a #)
maskUninterruptible# io s = unIO (withMask 2 (IO io)) s

getMaskingState# :: State# RealWorld -> (# State# RealWorld, Int# #)
getMaskingState# s = case getMask# s of (# t, n #) -> case n of 0# -> (# t, 0# #); 1# -> (# t, 2# #); _ -> (# t, 1# #)

fork# :: (State# RealWorld -> (# State# RealWorld, a #)) -> State# RealWorld -> (# State# RealWorld, ThreadId# #)
fork# io s = C.fork# (\t -> case io t of (# u, _ #) -> (# u, () #)) s

forkOn# :: Int# -> (State# RealWorld -> (# State# RealWorld, a #)) -> State# RealWorld -> (# State# RealWorld, ThreadId# #)
forkOn# _ io s = fork# io s

killThread# :: ThreadId# -> a -> State# RealWorld -> State# RealWorld
killThread# t e s = case C.throwTo# t (unsafeCoerce# e) s of (# u, _ #) -> u

foreign import prim "c:hs_my_thread" myThreadId# :: State# RealWorld -> (# State# RealWorld, ThreadId# #)

yield# :: State# RealWorld -> State# RealWorld
yield# s = case C.yield# s of (# t, _ #) -> t

delay# :: Int# -> State# s -> State# s
delay# n s = case C.delay# n s of (# t, _ #) -> t

labelThread# :: ThreadId# -> ByteArray# -> State# RealWorld -> State# RealWorld
labelThread# _ _ s = s

isCurrentThreadBound# :: State# RealWorld -> (# State# RealWorld, Int# #)
isCurrentThreadBound# s = (# s, 1# #)

noDuplicate# :: State# s -> State# s
noDuplicate# s = s

foreign import prim "c:hs_new_mvar" newMVar# :: State# s -> (# State# s, MVar# s a #)

foreign import prim "c:hs_take_mvar" takeMVar# :: MVar# s a -> State# s -> (# State# s, a #)

foreign import prim "c:hs_read_mvar" readMVar# :: MVar# s a -> State# s -> (# State# s, a #)

putMVar# :: MVar# s a -> a -> State# s -> State# s
putMVar# m x s = case C.putMVar# m x s of (# t, _ #) -> t

foreign import prim "c:hs_try_put_mvar" tryPutMVar# :: MVar# s a -> a -> State# s -> (# State# s, Int# #)

tryTakeMVar# :: MVar# s a -> State# s -> (# State# s, Int#, a #)
tryTakeMVar# m s = case C.fullMVar# m s of
  (# t, 0# #) -> (# t, 0#, errorWithoutStackTrace "nothing" #)
  (# t, _ #) -> case takeMVar# m t of (# u, x #) -> (# u, 1#, x #)

tryReadMVar# :: MVar# s a -> State# s -> (# State# s, Int#, a #)
tryReadMVar# m s = case C.fullMVar# m s of
  (# t, 0# #) -> (# t, 0#, errorWithoutStackTrace "nothing" #)
  (# t, _ #) -> case readMVar# m t of (# u, x #) -> (# u, 1#, x #)

isEmptyMVar# :: MVar# s a -> State# s -> (# State# s, Int# #)
isEmptyMVar# m s = case C.fullMVar# m s of (# t, n #) -> (# t, n ==# 0# #)

atomically# :: (State# RealWorld -> (# State# RealWorld, a #)) -> State# RealWorld -> (# State# RealWorld, a #)
atomically# m s = unIO (C.atomically (C.STM m)) s

retry# :: State# RealWorld -> (# State# RealWorld, a #)
retry# s = case C.retry of C.STM m -> m s

catchRetry# :: (State# RealWorld -> (# State# RealWorld, a #)) -> (State# RealWorld -> (# State# RealWorld, a #)) -> State# RealWorld -> (# State# RealWorld, a #)
catchRetry# a b s = case C.orElse (C.STM a) (C.STM b) of C.STM m -> m s

catchSTM# :: (State# RealWorld -> (# State# RealWorld, a #)) -> (b -> State# RealWorld -> (# State# RealWorld, a #)) -> State# RealWorld -> (# State# RealWorld, a #)
catchSTM# a h s = case C.catchSTM (C.STM a) (\e -> C.STM (h (unsafeCoerce# (e :: SomeException)))) of C.STM m -> m s

foreign import prim "new_mutvar" newTVar# :: a -> State# s -> (# State# s, TVar# s a #)

foreign import prim "read_mutvar" readTVar# :: TVar# s a -> State# s -> (# State# s, a #)

foreign import prim "read_mutvar" readTVarIO# :: TVar# s a -> State# s -> (# State# s, a #)

writeTVar# :: TVar# s a -> a -> State# s -> State# s
writeTVar# v x s = case C.writeTVar (C.TVar v) x of C.STM m -> case m s of (# t, _ #) -> t

foreign import prim "touch" touchO# :: a -> State# s -> (# State# s, () #)

touch# :: a -> State# s -> State# s
touch# x s = case touchO# x s of (# t, _ #) -> t

keepAlive# :: a -> State# s -> (State# s -> b) -> b
keepAlive# x s f = case f s of r -> case touch# x world# of _ -> r

seq# :: a -> State# s -> (# State# s, a #)
seq# !a s = (# s, a #)

spark# :: a -> State# s -> (# State# s, a #)
spark# a s = (# s, a #)

par# :: a -> Int#
par# _ = 1#

getSpark# :: State# s -> (# State# s, Int#, a #)
getSpark# s = (# s, 0#, errorWithoutStackTrace "nothing" #)

numSparks# :: State# s -> (# State# s, Int# #)
numSparks# s = (# s, 0# #)

traceEvent# :: Addr# -> State# s -> State# s
traceEvent# _ s = s

traceMarker# :: Addr# -> State# s -> State# s
traceMarker# _ s = s

traceBinaryEvent# :: Addr# -> Int# -> State# s -> State# s
traceBinaryEvent# _ _ s = s

-- Objects have another form here than in ghc, so there is nothing to look at.
unpackClosure# :: a -> (# Addr#, ByteArray#, Array# b #)
unpackClosure# _ = errorWithoutStackTrace "unpackClosure#: shsc does not have the heap objects of ghc"

closureSize# :: a -> Int#
closureSize# _ = errorWithoutStackTrace "closureSize#: shsc does not have the heap objects of ghc"

getCCSOf# :: a -> State# s -> (# State# s, Addr# #)
getCCSOf# _ s = (# s, nullAddr# #)

getCurrentCCS# :: a -> State# s -> (# State# s, Addr# #)
getCurrentCCS# _ s = (# s, nullAddr# #)

clearCCS# :: (State# s -> (# State# s, a #)) -> State# s -> (# State# s, a #)
clearCCS# f s = f s

prefetchAddr0# :: Addr# -> Int# -> State# s -> State# s
prefetchAddr0# _ _ s = s

prefetchAddr1# :: Addr# -> Int# -> State# s -> State# s
prefetchAddr1# _ _ s = s

prefetchAddr2# :: Addr# -> Int# -> State# s -> State# s
prefetchAddr2# _ _ s = s

prefetchAddr3# :: Addr# -> Int# -> State# s -> State# s
prefetchAddr3# _ _ s = s

prefetchByteArray0# :: ByteArray# -> Int# -> State# s -> State# s
prefetchByteArray0# _ _ s = s

prefetchByteArray1# :: ByteArray# -> Int# -> State# s -> State# s
prefetchByteArray1# _ _ s = s

prefetchByteArray2# :: ByteArray# -> Int# -> State# s -> State# s
prefetchByteArray2# _ _ s = s

prefetchByteArray3# :: ByteArray# -> Int# -> State# s -> State# s
prefetchByteArray3# _ _ s = s

prefetchMutableByteArray0# :: MutableByteArray# s -> Int# -> State# s -> State# s
prefetchMutableByteArray0# _ _ s = s

prefetchMutableByteArray1# :: MutableByteArray# s -> Int# -> State# s -> State# s
prefetchMutableByteArray1# _ _ s = s

prefetchMutableByteArray2# :: MutableByteArray# s -> Int# -> State# s -> State# s
prefetchMutableByteArray2# _ _ s = s

prefetchMutableByteArray3# :: MutableByteArray# s -> Int# -> State# s -> State# s
prefetchMutableByteArray3# _ _ s = s

prefetchValue0# :: a -> State# s -> State# s
prefetchValue0# _ s = s

prefetchValue1# :: a -> State# s -> State# s
prefetchValue1# _ s = s

prefetchValue2# :: a -> State# s -> State# s
prefetchValue2# _ s = s

prefetchValue3# :: a -> State# s -> State# s
prefetchValue3# _ s = s

foreign import prim "c:hs_new_stable_ptr" makeStablePtr# :: a -> State# RealWorld -> (# State# RealWorld, StablePtr# a #)

foreign import prim "c:hs_deref_stable_ptr" deRefStablePtr# :: StablePtr# a -> State# RealWorld -> (# State# RealWorld, a #)

foreign import prim "c:hs_free_stable_ptr" freeSP# :: StablePtr# a -> State# RealWorld -> (# State# RealWorld, Int# #)

freeStablePtr# :: StablePtr# a -> State# RealWorld -> State# RealWorld
freeStablePtr# p s = case freeSP# p s of (# t, _ #) -> t

eqStablePtr# :: StablePtr# a -> StablePtr# a -> Int#
eqStablePtr# a b = eqAddr# a b

foreign import prim "c:hs_stable_name" stable# :: a -> State# RealWorld -> (# State# RealWorld, Int# #)

makeStableName# :: a -> State# RealWorld -> (# State# RealWorld, StableName# a #)
makeStableName# x s = case stable# x s of (# t, n #) -> (# t, StableName# n x #)

stableNameToInt# :: StableName# a -> Int#
stableNameToInt# (StableName# n _) = n

eqStableName# :: StableName# a -> StableName# b -> Int#
eqStableName# (StableName# a _) (StableName# b _) = a ==# b

mkWeak# :: k -> v -> (State# RealWorld -> (# State# RealWorld, c #)) -> State# RealWorld -> (# State# RealWorld, Weak# v #)
mkWeak# _ v f s = newMutVar# (Alive v (\t -> case f t of (# u, _ #) -> (# u, () #))) s

mkWeakNoFinalizer# :: k -> v -> State# RealWorld -> (# State# RealWorld, Weak# v #)
mkWeakNoFinalizer# _ v s = newMutVar# (Alive v (\t -> (# t, () #))) s

deRefWeak# :: Weak# a -> State# RealWorld -> (# State# RealWorld, Int#, a #)
deRefWeak# w s = case readMutVar# w s of
  (# t, Alive v _ #) -> (# t, 1#, v #)
  (# t, Dead #) -> (# t, 0#, errorWithoutStackTrace "nothing" #)

finalizeWeak# :: Weak# a -> State# RealWorld -> (# State# RealWorld, Int#, State# RealWorld -> (# State# RealWorld, b #) #)
finalizeWeak# w s = case readMutVar# w s of
  (# t, Alive _ f #) -> case writeMutVar# w Dead t of u -> (# u, 1#, unsafeCoerce# f #)
  (# t, Dead #) -> (# t, 0#, errorWithoutStackTrace "nothing" #)

proxy# :: Proxy# a
proxy# = Proxy#

void# :: (# #)
void# = (# #)

realWorld# :: State# RealWorld
realWorld# = world#

dataToTagSmall# :: a -> Int#
dataToTagSmall# a = dataToTag# a

dataToTagLarge# :: a -> Int#
dataToTagLarge# a = dataToTag# a

leftSection :: (a -> b) -> a -> b
leftSection f x = f x

rightSection :: (a -> b -> c) -> b -> a -> c
rightSection f y x = f x y
