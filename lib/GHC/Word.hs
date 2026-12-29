{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}

module GHC.Word (Word (..), Word8 (..), Word16 (..), Word32 (..), Word64 (..), byteSwap16, byteSwap32, byteSwap64, bitReverse8, bitReverse16, bitReverse32, bitReverse64, uncheckedShiftL64#, uncheckedShiftRL64#, eqWord, neWord, gtWord, geWord, ltWord, leWord, eqWord8, neWord8, gtWord8, geWord8, ltWord8, leWord8, eqWord16, neWord16, gtWord16, geWord16, ltWord16, leWord16, eqWord32, neWord32, gtWord32, geWord32, ltWord32, leWord32, eqWord64, neWord64, gtWord64, geWord64, ltWord64, leWord64) where

import GHC.Classes
import GHC.Prim
import Shsc.Std
import Shsc.Sized

eqWord8 :: Word8 -> Word8 -> Bool
eqWord8 = (==)

neWord8 :: Word8 -> Word8 -> Bool
neWord8 = (/=)

gtWord8 :: Word8 -> Word8 -> Bool
gtWord8 = (>)

geWord8 :: Word8 -> Word8 -> Bool
geWord8 = (>=)

ltWord8 :: Word8 -> Word8 -> Bool
ltWord8 = (<)

leWord8 :: Word8 -> Word8 -> Bool
leWord8 = (<=)

eqWord16 :: Word16 -> Word16 -> Bool
eqWord16 = (==)

neWord16 :: Word16 -> Word16 -> Bool
neWord16 = (/=)

gtWord16 :: Word16 -> Word16 -> Bool
gtWord16 = (>)

geWord16 :: Word16 -> Word16 -> Bool
geWord16 = (>=)

ltWord16 :: Word16 -> Word16 -> Bool
ltWord16 = (<)

leWord16 :: Word16 -> Word16 -> Bool
leWord16 = (<=)

eqWord32 :: Word32 -> Word32 -> Bool
eqWord32 = (==)

neWord32 :: Word32 -> Word32 -> Bool
neWord32 = (/=)

gtWord32 :: Word32 -> Word32 -> Bool
gtWord32 = (>)

geWord32 :: Word32 -> Word32 -> Bool
geWord32 = (>=)

ltWord32 :: Word32 -> Word32 -> Bool
ltWord32 = (<)

leWord32 :: Word32 -> Word32 -> Bool
leWord32 = (<=)

eqWord64 :: Word64 -> Word64 -> Bool
eqWord64 = (==)

neWord64 :: Word64 -> Word64 -> Bool
neWord64 = (/=)

gtWord64 :: Word64 -> Word64 -> Bool
gtWord64 = (>)

geWord64 :: Word64 -> Word64 -> Bool
geWord64 = (>=)

ltWord64 :: Word64 -> Word64 -> Bool
ltWord64 = (<)

leWord64 :: Word64 -> Word64 -> Bool
leWord64 = (<=)
