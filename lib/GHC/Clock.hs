{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE NoImplicitPrelude #-}

module GHC.Clock (getMonotonicTime, getMonotonicTimeNSec) where

import Shsc.Base
import Shsc.Sized (Word64 (..))

foreign import prim "c:hs_monotonic" now# :: World# -> Ret# Word#

-- | In seconds.
getMonotonicTime :: IO Double
getMonotonicTime = fmap (\w -> fromIntegral w / 1.0e9) getMonotonicTimeNSec

getMonotonicTimeNSec :: IO Word64
getMonotonicTimeNSec = IO (\w -> case now# w of Ret# n -> Ret# (W64# n))
