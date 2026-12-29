{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE NoImplicitPrelude #-}

module GHC.ForeignPtr
  ( ForeignPtr (..),
    ForeignPtrContents (..),
    FinalizerPtr,
    FinalizerEnvPtr,
    unsafeForeignPtrToPtr,
    castForeignPtr,
    plusForeignPtr,
    newConcForeignPtr,
    mallocForeignPtr,
    mallocPlainForeignPtr,
    mallocForeignPtrBytes,
    mallocPlainForeignPtrBytes,
    mallocForeignPtrAlignedBytes,
    mallocPlainForeignPtrAlignedBytes,
    newForeignPtr_,
    addForeignPtrFinalizer,
    addForeignPtrFinalizerEnv,
    touchForeignPtr,
    withForeignPtr,
    unsafeWithForeignPtr,
    finalizeForeignPtr,
    addForeignPtrConcFinalizer,
  )
where

import Shsc.Base
import Shsc.Foreign

newConcForeignPtr :: Ptr a -> IO () -> IO (ForeignPtr a)
newConcForeignPtr p f = newForeignPtr_ p >>= \fp -> addForeignPtrConcFinalizer fp f >> return fp
