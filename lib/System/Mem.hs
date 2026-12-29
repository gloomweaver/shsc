{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}

module System.Mem (performGC, performMajorGC, performMinorGC, performBlockingMajorGC, setAllocationCounter, getAllocationCounter, enableAllocationLimit, disableAllocationLimit) where

import Data.Int (Int64)
import Shsc.Base
import Shsc.Conc (done#)

foreign import prim "c:hs_gc" gc# :: World# -> Ret# Int#

performGC, performMajorGC, performMinorGC, performBlockingMajorGC :: IO ()
performGC = done# gc#
performMajorGC = done# gc#
performMinorGC = done# gc#
performBlockingMajorGC = done# gc#

-- Allocation is not counted for each thread, so no limit is ever reached.
setAllocationCounter :: Int64 -> IO ()
setAllocationCounter _ = return ()

getAllocationCounter :: IO Int64
getAllocationCounter = return 0

enableAllocationLimit, disableAllocationLimit :: IO ()
enableAllocationLimit = return ()
disableAllocationLimit = return ()
