{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE NoImplicitPrelude #-}

module GHC.CString (unpackCString#, unpackAppendCString#, unpackFoldrCString#, cstringLength#, unpackCStringUtf8#, unpackAppendCStringUtf8#, unpackFoldrCStringUtf8#, unpackNBytes#) where

import GHC.Prim
import Shsc.Std

unpackAppendCString#, unpackAppendCStringUtf8# :: Addr# -> [Char] -> [Char]
unpackAppendCString# a s = unpackCString# a ++ s
unpackAppendCStringUtf8# a s = unpackCStringUtf8# a ++ s

unpackFoldrCString#, unpackFoldrCStringUtf8# :: Addr# -> (Char -> a -> a) -> a -> a
unpackFoldrCString# a f z = foldr f z (unpackCString# a)
unpackFoldrCStringUtf8# a f z = foldr f z (unpackCStringUtf8# a)

unpackNBytes# :: Addr# -> Int# -> [Char]
unpackNBytes# a n = go 0#
  where
    go i = case i >=# n of
      0# -> C# (indexCharOffAddr# a i) : go (i +# 1#)
      _ -> []
