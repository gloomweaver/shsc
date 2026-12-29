{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module System.Mem (performGC, performMajorGC, performMinorGC) where
import Ghs.Base
import Ghs.Conc (done#)

foreign import prim "c:hs_gc" gc# :: World# -> Ret# Int#
performGC, performMajorGC, performMinorGC :: IO ()
performGC = done# gc#
performMajorGC = done# gc#
performMinorGC = done# gc#
