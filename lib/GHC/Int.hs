{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE NoImplicitPrelude #-}

module GHC.Int (Int (..), Int8 (..), Int16 (..), Int32 (..), Int64 (..), uncheckedIShiftL64#, uncheckedIShiftRA64#, shiftRLInt8#, shiftRLInt16#, shiftRLInt32#, eqInt, neInt, gtInt, geInt, ltInt, leInt, eqInt8, neInt8, gtInt8, geInt8, ltInt8, leInt8, eqInt16, neInt16, gtInt16, geInt16, ltInt16, leInt16, eqInt32, neInt32, gtInt32, geInt32, ltInt32, leInt32, eqInt64, neInt64, gtInt64, geInt64, ltInt64, leInt64) where

import GHC.Classes
import GHC.Prim
import Shsc.Sized
import Shsc.Std

shiftRLInt8# :: Int8# -> Int# -> Int8#
shiftRLInt8# a n = case n >=# 8# of 0# -> uncheckedShiftRLInt8# a n; _ -> 0#

shiftRLInt16# :: Int16# -> Int# -> Int16#
shiftRLInt16# a n = case n >=# 16# of 0# -> uncheckedShiftRLInt16# a n; _ -> 0#

shiftRLInt32# :: Int32# -> Int# -> Int32#
shiftRLInt32# a n = case n >=# 32# of 0# -> uncheckedShiftRLInt32# a n; _ -> 0#

eqInt8 :: Int8 -> Int8 -> Bool
eqInt8 = (==)

neInt8 :: Int8 -> Int8 -> Bool
neInt8 = (/=)

gtInt8 :: Int8 -> Int8 -> Bool
gtInt8 = (>)

geInt8 :: Int8 -> Int8 -> Bool
geInt8 = (>=)

ltInt8 :: Int8 -> Int8 -> Bool
ltInt8 = (<)

leInt8 :: Int8 -> Int8 -> Bool
leInt8 = (<=)

eqInt16 :: Int16 -> Int16 -> Bool
eqInt16 = (==)

neInt16 :: Int16 -> Int16 -> Bool
neInt16 = (/=)

gtInt16 :: Int16 -> Int16 -> Bool
gtInt16 = (>)

geInt16 :: Int16 -> Int16 -> Bool
geInt16 = (>=)

ltInt16 :: Int16 -> Int16 -> Bool
ltInt16 = (<)

leInt16 :: Int16 -> Int16 -> Bool
leInt16 = (<=)

eqInt32 :: Int32 -> Int32 -> Bool
eqInt32 = (==)

neInt32 :: Int32 -> Int32 -> Bool
neInt32 = (/=)

gtInt32 :: Int32 -> Int32 -> Bool
gtInt32 = (>)

geInt32 :: Int32 -> Int32 -> Bool
geInt32 = (>=)

ltInt32 :: Int32 -> Int32 -> Bool
ltInt32 = (<)

leInt32 :: Int32 -> Int32 -> Bool
leInt32 = (<=)

eqInt64 :: Int64 -> Int64 -> Bool
eqInt64 = (==)

neInt64 :: Int64 -> Int64 -> Bool
neInt64 = (/=)

gtInt64 :: Int64 -> Int64 -> Bool
gtInt64 = (>)

geInt64 :: Int64 -> Int64 -> Bool
geInt64 = (>=)

ltInt64 :: Int64 -> Int64 -> Bool
ltInt64 = (<)

leInt64 :: Int64 -> Int64 -> Bool
leInt64 = (<=)
