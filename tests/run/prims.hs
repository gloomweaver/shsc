{-# LANGUAGE MagicHash #-}
-- GHC's unboxed operations by their own names.
import GHC.Exts

sumTo :: Int# -> Int# -> Int#
sumTo acc n = if isTrue# (n ==# 0#) then acc else sumTo (acc +# n) (n -# 1#)

main :: IO ()
main = do
  print (I# (sumTo 0# 100000#))
  print (W# (and# 12## 10##), W# (or# 12## 10##), W# (xor# 12## 10##), W# (not# 0##))
  print (W# (uncheckedShiftL# 3## 4#), W# (uncheckedShiftRL# 48## 4#), I# (uncheckedIShiftRA# -16# 2#), I# (uncheckedIShiftRL# -1# 60#))
  print (F# (plusFloat# 1.5# 2.25#), F# (divideFloat# 1.0# 3.0#), isTrue# (gtFloat# 1.0# 2.0#), F# (sqrtFloat# 2.0#))
  print (D# (2.0## **## 0.5##), I# (double2Int# 3.7##), C# (chr# 65#), I# (ord# 'a'#))
  print (isTrue# (ltWord# 1## 2##), isTrue# (gtWord# 1## 2##))
  print (sortWith negate [3, 1, 2 :: Int], the "aaa", lazy 'x')
