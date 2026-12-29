{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

import GHC.Exts
import GHC.Num.BigNat
import GHC.Num.Natural

main :: IO ()
main = do
  let a = naturalToBigNat# (2 ^ 200 + 12345); b = naturalToBigNat# 98765432109876543210987654321
  print (naturalFromBigNat# (bigNatMul a b), naturalFromBigNat# (bigNatQuot a b), bigNatSize a, bigNatToWordList b)
  print (bigNatCtz (bigNatBit 77), bigNatLog2 a, bigNatIsZero (bigNatZero# (# #)), bigNatSize (bigNatZero# (# #)), bigNatCompare a b)
  print (bigNatToWordList (bigNatFromWord 5), W# (bigNatRemWord# b 1000##), BN# a == BN# a, naturalFromBigNat# (bigNatShiftR a 190))
