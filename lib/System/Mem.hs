{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module System.Mem (performGC, performMajorGC, performMinorGC) where
import Hs2.Base
import Hs2.Conc (done#)

foreign import prim "c:hs_gc" gc# :: World# -> Ret# Int#
performGC, performMajorGC, performMinorGC :: IO ()
performGC = done# gc#
performMajorGC = done# gc#
performMinorGC = done# gc#
