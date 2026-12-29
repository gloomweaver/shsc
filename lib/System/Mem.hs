{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}

module System.Mem (performGC, performMajorGC, performMinorGC, performBlockingMajorGC) where

import Shsc.Base
import Shsc.Conc (done#)

foreign import prim "c:hs_gc" gc# :: World# -> Ret# Int#

performGC, performMajorGC, performMinorGC, performBlockingMajorGC :: IO ()
performGC = done# gc#
performMajorGC = done# gc#
performMinorGC = done# gc#
performBlockingMajorGC = done# gc#
