{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | GHC's names for the operations on unboxed numbers and characters.
module GHC.Prim (Int#, Word#, Char#, Double#, Float#, Addr#, (+#), (-#), (*#), quotInt#, remInt#, negateInt#, (==#), (/=#), (<#), (<=#), (>#), (>=#), andI#, orI#, xorI#, notI#, int2Word#, word2Int#, ord#, chr#, timesWord#, plusWord#, minusWord#, quotWord#, remWord#, eqWord#, ltWord#, leWord#, eqChar#, neChar#, ltChar#, leChar#, gtChar#, geChar#, (+##), (-##), (*##), (/##), negateDouble#, fabsDouble#, sqrtDouble#, (==##), (/=##), (<##), (<=##), (>##), (>=##), int2Double#, double2Int#, float2Double#, double2Float#, expDouble#, logDouble#, sinDouble#, cosDouble#, tanDouble#, asinDouble#, acosDouble#, atanDouble#, sinhDouble#, coshDouble#, tanhDouble#, indexCharOffAddr#, raise#, dataToTag#, unsafeCoerce#, seq, and#, or#, xor#, not#, uncheckedShiftL#, uncheckedShiftRL#, shiftL#, shiftRL#, uncheckedIShiftL#, uncheckedIShiftRA#, uncheckedIShiftRL#, gtWord#, geWord#, neWord#, plusFloat#, minusFloat#, timesFloat#, divideFloat#, eqFloat#, neFloat#, ltFloat#, leFloat#, gtFloat#, geFloat#, powerFloat#, expFloat#, logFloat#, sinFloat#, cosFloat#, tanFloat#, asinFloat#, acosFloat#, atanFloat#, sinhFloat#, coshFloat#, tanhFloat#, sqrtFloat#, negateFloat#, fabsFloat#, int2Float#, float2Int#, (**##)) where

import Shsc.Base

infixl 7 **##

and# :: Word# -> Word# -> Word#
and# a b = int2Word# (andI# (word2Int# a) (word2Int# b))

or# :: Word# -> Word# -> Word#
or# a b = int2Word# (orI# (word2Int# a) (word2Int# b))

xor# :: Word# -> Word# -> Word#
xor# a b = int2Word# (xorI# (word2Int# a) (word2Int# b))

not# :: Word# -> Word#
not# a = int2Word# (notI# (word2Int# a))

uncheckedShiftL# :: Word# -> Int# -> Word#
uncheckedShiftL# a n = int2Word# (shlI# (word2Int# a) n)

uncheckedShiftRL# :: Word# -> Int# -> Word#
uncheckedShiftRL# a n = int2Word# (srlI# (word2Int# a) n)

shiftL# :: Word# -> Int# -> Word#
shiftL# a n = case n >=# 64# of 0# -> uncheckedShiftL# a n; _ -> 0##

shiftRL# :: Word# -> Int# -> Word#
shiftRL# a n = case n >=# 64# of 0# -> uncheckedShiftRL# a n; _ -> 0##

uncheckedIShiftL# :: Int# -> Int# -> Int#
uncheckedIShiftL# a n = shlI# a n

uncheckedIShiftRA# :: Int# -> Int# -> Int#
uncheckedIShiftRA# a n = sraI# a n

uncheckedIShiftRL# :: Int# -> Int# -> Int#
uncheckedIShiftRL# a n = srlI# a n

gtWord# :: Word# -> Word# -> Int#
gtWord# a b = ltWord# b a

geWord# :: Word# -> Word# -> Int#
geWord# a b = leWord# b a

neWord# :: Word# -> Word# -> Int#
neWord# a b = word2Int# a /=# word2Int# b

plusFloat# :: Float# -> Float# -> Float#
plusFloat# a b = double2Float# (float2Double# a +## float2Double# b)

minusFloat# :: Float# -> Float# -> Float#
minusFloat# a b = double2Float# (float2Double# a -## float2Double# b)

timesFloat# :: Float# -> Float# -> Float#
timesFloat# a b = double2Float# (float2Double# a *## float2Double# b)

divideFloat# :: Float# -> Float# -> Float#
divideFloat# a b = double2Float# (float2Double# a /## float2Double# b)

eqFloat# :: Float# -> Float# -> Int#
eqFloat# a b = float2Double# a ==## float2Double# b

neFloat# :: Float# -> Float# -> Int#
neFloat# a b = float2Double# a /=## float2Double# b

ltFloat# :: Float# -> Float# -> Int#
ltFloat# a b = float2Double# a <## float2Double# b

leFloat# :: Float# -> Float# -> Int#
leFloat# a b = float2Double# a <=## float2Double# b

gtFloat# :: Float# -> Float# -> Int#
gtFloat# a b = float2Double# a >## float2Double# b

geFloat# :: Float# -> Float# -> Int#
geFloat# a b = float2Double# a >=## float2Double# b

powerFloat# :: Float# -> Float# -> Float#
powerFloat# a b = double2Float# (powDouble# (float2Double# a) (float2Double# b))

expFloat# :: Float# -> Float#
expFloat# a = double2Float# (expDouble# (float2Double# a))

logFloat# :: Float# -> Float#
logFloat# a = double2Float# (logDouble# (float2Double# a))

sinFloat# :: Float# -> Float#
sinFloat# a = double2Float# (sinDouble# (float2Double# a))

cosFloat# :: Float# -> Float#
cosFloat# a = double2Float# (cosDouble# (float2Double# a))

tanFloat# :: Float# -> Float#
tanFloat# a = double2Float# (tanDouble# (float2Double# a))

asinFloat# :: Float# -> Float#
asinFloat# a = double2Float# (asinDouble# (float2Double# a))

acosFloat# :: Float# -> Float#
acosFloat# a = double2Float# (acosDouble# (float2Double# a))

atanFloat# :: Float# -> Float#
atanFloat# a = double2Float# (atanDouble# (float2Double# a))

sinhFloat# :: Float# -> Float#
sinhFloat# a = double2Float# (sinhDouble# (float2Double# a))

coshFloat# :: Float# -> Float#
coshFloat# a = double2Float# (coshDouble# (float2Double# a))

tanhFloat# :: Float# -> Float#
tanhFloat# a = double2Float# (tanhDouble# (float2Double# a))

sqrtFloat# :: Float# -> Float#
sqrtFloat# a = double2Float# (sqrtDouble# (float2Double# a))

negateFloat# :: Float# -> Float#
negateFloat# a = double2Float# (negateDouble# (float2Double# a))

fabsFloat# :: Float# -> Float#
fabsFloat# a = double2Float# (fabsDouble# (float2Double# a))

int2Float# :: Int# -> Float#
int2Float# a = double2Float# (int2Double# a)

float2Int# :: Float# -> Int#
float2Int# a = double2Int# (float2Double# a)

(**##) :: Double# -> Double# -> Double#
a **## b = powDouble# a b
