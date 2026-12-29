{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoStarIsType #-}

-- | Everything the compiler refers to by name, and the bulk of the Prelude.
-- Other library modules re-export from here.
--
-- Primitive types end in #. Int#, Word#, Char#, Double# and Float# are unboxed.
-- `Ret# a` is the result of a side effect: a returned but unevaluated `a`.
-- `World#` carries no data; it only orders effects.
module Shsc.Base where

infixr 9 .

infixr 8 ^, ^^, **

infixl 7 *, /, `quot`, `rem`, `div`, `mod`, %, :%

infixr 6 <>

infixl 6 +, -

infix 4 ==, /=, <, <=, >=, >, `elem`, `notElem`

infixl 4 <$>, <$, $>, <*>, <*, *>, <**>

infixr 3 &&

infixr 2 ||

infixl 1 >>, >>=, &

infixr 1 =<<, >=>, <=<

infixr 0 $, $!, `seq`

infixr 5 ++

infixl 9 !!

infixl 0 `on`

------------------------------------------------------------------------------
-- Primitives

data Int#

data Word#

data Char#

data Double#

data Float#

data Addr#

data World#

data BigInt#

data MutVar# a

data MVar# a

data Thread#

data Array# a

data MutArray# a

data ByteArray#

data MutByteArray#

data StableName# a

data Ret# a = Ret# a

foreign import prim "int_add" (+#) :: Int# -> Int# -> Int#

foreign import prim "int_sub" (-#) :: Int# -> Int# -> Int#

foreign import prim "int_mul" (*#) :: Int# -> Int# -> Int#

foreign import prim "int_quot" quotInt# :: Int# -> Int# -> Int#

foreign import prim "int_rem" remInt# :: Int# -> Int# -> Int#

foreign import prim "int_neg" negateInt# :: Int# -> Int#

foreign import prim "int_eq" (==#) :: Int# -> Int# -> Int#

foreign import prim "int_ne" (/=#) :: Int# -> Int# -> Int#

foreign import prim "int_lt" (<#) :: Int# -> Int# -> Int#

foreign import prim "int_le" (<=#) :: Int# -> Int# -> Int#

foreign import prim "int_gt" (>#) :: Int# -> Int# -> Int#

foreign import prim "int_ge" (>=#) :: Int# -> Int# -> Int#

foreign import prim "int_and" andI# :: Int# -> Int# -> Int#

foreign import prim "int_or" orI# :: Int# -> Int# -> Int#

foreign import prim "int_xor" xorI# :: Int# -> Int# -> Int#

foreign import prim "int_not" notI# :: Int# -> Int#

foreign import prim "int_shl" shlI# :: Int# -> Int# -> Int#

foreign import prim "int_sra" sraI# :: Int# -> Int# -> Int#

foreign import prim "int_srl" srlI# :: Int# -> Int# -> Int#

-- 1 when the operation overflows
foreign import prim "int_add_ov" addOv# :: Int# -> Int# -> Int#

foreign import prim "int_sub_ov" subOv# :: Int# -> Int# -> Int#

foreign import prim "int_mul_ov" mulOv# :: Int# -> Int# -> Int#

foreign import prim "int_popcnt" popCnt# :: Int# -> Int#

foreign import prim "int_clz" clz# :: Int# -> Int#

foreign import prim "int_ctz" ctz# :: Int# -> Int#

foreign import prim "narrow_s8" narrowS8# :: Int# -> Int#

foreign import prim "narrow_s16" narrowS16# :: Int# -> Int#

foreign import prim "narrow_s32" narrowS32# :: Int# -> Int#

foreign import prim "narrow_u8" narrowU8# :: Word# -> Word#

foreign import prim "narrow_u16" narrowU16# :: Word# -> Word#

foreign import prim "narrow_u32" narrowU32# :: Word# -> Word#

foreign import prim "cast" int2Word# :: Int# -> Word#

foreign import prim "cast" word2Int# :: Word# -> Int#

foreign import prim "cast" ord# :: Char# -> Int#

foreign import prim "cast" chr# :: Int# -> Char#

foreign import prim "int_mul" timesWord# :: Word# -> Word# -> Word#

foreign import prim "int_add" plusWord# :: Word# -> Word# -> Word#

foreign import prim "int_sub" minusWord# :: Word# -> Word# -> Word#

foreign import prim "word_quot" quotWord# :: Word# -> Word# -> Word#

foreign import prim "word_rem" remWord# :: Word# -> Word# -> Word#

foreign import prim "int_eq" eqWord# :: Word# -> Word# -> Int#

foreign import prim "word_lt" ltWord# :: Word# -> Word# -> Int#

foreign import prim "word_le" leWord# :: Word# -> Word# -> Int#

foreign import prim "int_eq" eqChar# :: Char# -> Char# -> Int#

foreign import prim "int_ne" neChar# :: Char# -> Char# -> Int#

foreign import prim "int_lt" ltChar# :: Char# -> Char# -> Int#

foreign import prim "int_le" leChar# :: Char# -> Char# -> Int#

foreign import prim "int_gt" gtChar# :: Char# -> Char# -> Int#

foreign import prim "int_ge" geChar# :: Char# -> Char# -> Int#

foreign import prim "double_add" (+##) :: Double# -> Double# -> Double#

foreign import prim "double_sub" (-##) :: Double# -> Double# -> Double#

foreign import prim "double_mul" (*##) :: Double# -> Double# -> Double#

foreign import prim "double_div" (/##) :: Double# -> Double# -> Double#

foreign import prim "double_neg" negateDouble# :: Double# -> Double#

foreign import prim "double_abs" fabsDouble# :: Double# -> Double#

foreign import prim "double_sqrt" sqrtDouble# :: Double# -> Double#

foreign import prim "double_eq" (==##) :: Double# -> Double# -> Int#

foreign import prim "double_ne" (/=##) :: Double# -> Double# -> Int#

foreign import prim "double_lt" (<##) :: Double# -> Double# -> Int#

foreign import prim "double_le" (<=##) :: Double# -> Double# -> Int#

foreign import prim "double_gt" (>##) :: Double# -> Double# -> Int#

foreign import prim "double_ge" (>=##) :: Double# -> Double# -> Int#

foreign import prim "int_to_double" int2Double# :: Int# -> Double#

foreign import prim "double_to_int" double2Int# :: Double# -> Int#

foreign import prim "float_to_double" float2Double# :: Float# -> Double#

foreign import prim "double_to_float" double2Float# :: Double# -> Float#

foreign import prim "double_bits" doubleBits# :: Double# -> Int#

foreign import prim "double_from_bits" doubleFromBits# :: Int# -> Double#

foreign import prim "c:exp" expDouble# :: Double# -> Double#

foreign import prim "c:log1p" log1pDouble# :: Double# -> Double#

foreign import prim "c:expm1" expm1Double# :: Double# -> Double#

foreign import prim "c:log" logDouble# :: Double# -> Double#

foreign import prim "c:sin" sinDouble# :: Double# -> Double#

foreign import prim "c:cos" cosDouble# :: Double# -> Double#

foreign import prim "c:tan" tanDouble# :: Double# -> Double#

foreign import prim "c:asin" asinDouble# :: Double# -> Double#

foreign import prim "c:acos" acosDouble# :: Double# -> Double#

foreign import prim "c:atan" atanDouble# :: Double# -> Double#

foreign import prim "c:sinh" sinhDouble# :: Double# -> Double#

foreign import prim "c:cosh" coshDouble# :: Double# -> Double#

foreign import prim "c:tanh" tanhDouble# :: Double# -> Double#

foreign import prim "c:asinh" asinhDouble# :: Double# -> Double#

foreign import prim "c:acosh" acoshDouble# :: Double# -> Double#

foreign import prim "c:atanh" atanhDouble# :: Double# -> Double#

foreign import prim "c:pow" powDouble# :: Double# -> Double# -> Double#

foreign import prim "c:atan2" atan2Double# :: Double# -> Double# -> Double#

foreign import prim "c:hs_big_from_int" bigFromInt# :: Int# -> BigInt#

foreign import prim "c:hs_big_from_word" bigFromWord# :: Word# -> BigInt#

foreign import prim "c:hs_big_from_hex" bigFromHex# :: Addr# -> BigInt#

foreign import prim "c:hs_big_from_double" bigFromDouble# :: Double# -> BigInt#

foreign import prim "c:hs_big_to_int" bigToInt# :: BigInt# -> Int#

foreign import prim "c:hs_big_to_double" bigToDouble# :: BigInt# -> Double#

foreign import prim "c:hs_big_fits" bigFits# :: BigInt# -> Int#

foreign import prim "c:hs_big_cmp" bigCmp# :: BigInt# -> BigInt# -> Int#

foreign import prim "c:hs_big_add" bigAdd# :: BigInt# -> BigInt# -> BigInt#

foreign import prim "c:hs_big_sub" bigSub# :: BigInt# -> BigInt# -> BigInt#

foreign import prim "c:hs_big_mul" bigMul# :: BigInt# -> BigInt# -> BigInt#

foreign import prim "c:hs_big_quot" bigQuot# :: BigInt# -> BigInt# -> BigInt#

foreign import prim "c:hs_big_rem" bigRem# :: BigInt# -> BigInt# -> BigInt#

foreign import prim "c:hs_big_and" bigAnd# :: BigInt# -> BigInt# -> BigInt#

foreign import prim "c:hs_big_or" bigOr# :: BigInt# -> BigInt# -> BigInt#

foreign import prim "c:hs_big_xor" bigXor# :: BigInt# -> BigInt# -> BigInt#

foreign import prim "c:hs_big_shl" bigShl# :: BigInt# -> Int# -> BigInt#

foreign import prim "c:hs_big_shr" bigShr# :: BigInt# -> Int# -> BigInt#

foreign import prim "c:hs_big_show" bigShow# :: BigInt# -> ByteArray#

-- decimal digits of a positive double, and the exponent for 0.d1d2...
foreign import prim "c:hs_double_digits" doubleDigits# :: Double# -> ByteArray#

foreign import prim "c:hs_double_exp" doubleExp# :: Double# -> Int#

foreign import prim "c:hs_float_digits" floatDigits# :: Double# -> ByteArray#

foreign import prim "c:hs_float_exp" floatExp# :: Double# -> Int#

foreign import prim "c:hs_read_double" readDouble# :: MutByteArray# -> Double#

foreign import prim "index_u8" indexCharOffAddr# :: Addr# -> Int# -> Char#

foreign import prim "data_to_tag" dataToTag# :: a -> Int#

foreign import prim "raise" raise# :: a -> b

-- | Uses at a known type become a choice between its constructors.
tagToEnum# :: Int# -> a
tagToEnum# _ = errorWithoutStackTrace "tagToEnum# needs a known type"

foreign import prim "catch" catch# :: (World# -> Ret# a) -> (SomeException -> World# -> Ret# a) -> World# -> Ret# a

foreign import prim "world" world# :: World#

foreign import prim "unsafe_coerce" unsafeCoerce# :: a -> b

foreign import prim "c:hs_get_mask" getMask# :: World# -> Ret# Int#

foreign import prim "c:hs_set_mask" setMask# :: Int# -> World# -> Ret# Int#

foreign import prim "c:hs_hold" hold# :: Int# -> World# -> Ret# Int#

foreign import prim "c:hs_set_exception" setException# :: Int# -> SomeException -> World# -> Ret# Int#

foreign import prim "new_mutvar" newMutVar# :: a -> World# -> Ret# (MutVar# a)

foreign import prim "read_mutvar" readMutVar# :: MutVar# a -> World# -> Ret# a

foreign import prim "write_mutvar" writeMutVar# :: MutVar# a -> a -> World# -> Ret# ()

foreign import prim "ptr_eq" sameMutVar# :: MutVar# a -> MutVar# a -> Int#

foreign import prim "new_array" newArray# :: Int# -> a -> World# -> Ret# (MutArray# a)

foreign import prim "read_array" readArray# :: MutArray# a -> Int# -> World# -> Ret# a

foreign import prim "write_array" writeArray# :: MutArray# a -> Int# -> a -> World# -> Ret# ()

foreign import prim "index_array" indexArray# :: Array# a -> Int# -> Ret# a

foreign import prim "size_array" sizeofArray# :: Array# a -> Int#

foreign import prim "size_array" sizeofMutArray# :: MutArray# a -> Int#

foreign import prim "unsafe_coerce" unsafeFreeze# :: MutArray# a -> Array# a

foreign import prim "unsafe_coerce" unsafeThaw# :: Array# a -> MutArray# a

foreign import prim "ptr_eq" sameMutArray# :: MutArray# a -> MutArray# a -> Int#

foreign import prim "c:hs_new_bytes" newBytes# :: Int# -> World# -> Ret# MutByteArray#

foreign import prim "size_bytes" sizeofBytes# :: ByteArray# -> Int#

foreign import prim "unsafe_coerce" unsafeFreezeBytes# :: MutByteArray# -> ByteArray#

foreign import prim "unsafe_coerce" unsafeThawBytes# :: ByteArray# -> MutByteArray#

foreign import prim "bytes_read_i64" readInt# :: MutByteArray# -> Int# -> World# -> Ret# Int#

foreign import prim "bytes_write_i64" writeInt# :: MutByteArray# -> Int# -> Int# -> World# -> Ret# ()

foreign import prim "bytes_read_f64" readDoubleArr# :: MutByteArray# -> Int# -> World# -> Ret# Double#

foreign import prim "bytes_write_f64" writeDoubleArr# :: MutByteArray# -> Int# -> Double# -> World# -> Ret# ()

foreign import prim "bytes_read_u8" readByte# :: MutByteArray# -> Int# -> World# -> Ret# Int#

foreign import prim "bytes_write_u8" writeByte# :: MutByteArray# -> Int# -> Int# -> World# -> Ret# ()

foreign import prim "c:hs_putc" hPutc# :: Addr# -> Char# -> World# -> Ret# Int#

foreign import prim "c:hs_out_begin" outBegin# :: Addr# -> World# -> Ret# Addr#

foreign import prim "c:hs_out_char" outChar# :: Addr# -> Char# -> World# -> Ret# Int#

foreign import prim "c:hs_out_end" outEnd# :: Addr# -> World# -> Ret# Int#

foreign import prim "c:hs_getc" hGetc# :: Addr# -> World# -> Ret# Int#

foreign import prim "c:hs_peekc" hPeekc# :: Addr# -> World# -> Ret# Int#

foreign import prim "c:hs_flush" hFlush# :: Addr# -> World# -> Ret# Int#

foreign import prim "c:hs_close" hClose# :: Addr# -> World# -> Ret# Int#

foreign import prim "c:hs_std_handle" stdHandle# :: Int# -> Addr#

foreign import prim "int_eq" sameAddr# :: Addr# -> Addr# -> Int#

foreign import prim "c:hs_open" hOpen# :: MutByteArray# -> Int# -> World# -> Ret# Addr#

foreign import prim "c:hs_is_null" isNull# :: Addr# -> Int#

foreign import prim "c:hs_errno" errno# :: World# -> Ret# Int#

foreign import prim "c:hs_strerror" strerror# :: Int# -> Addr#

foreign import prim "c:hs_exit" exit# :: Int# -> World# -> Ret# ()

foreign import prim "c:hs_handle_get" handleGet# :: Addr# -> Int# -> World# -> Ret# Int#

foreign import prim "c:hs_handle_set" handleSet# :: Addr# -> Int# -> Int# -> World# -> Ret# Int#

foreign import prim "c:hs_argc" argc# :: World# -> Ret# Int#

foreign import prim "c:hs_argv" argv# :: Int# -> World# -> Ret# Addr#

------------------------------------------------------------------------------
-- Basic types

data Bool = False | True

data Ordering = LT | EQ | GT

data Char = C# Char#

data Int = I# Int#

data Word = W# Word#

data Double = D# Double#

data Float = F# Float#

-- | IB only holds values outside the range of Int.
data Integer = IS Int# | IB BigInt#

data Maybe a = Nothing | Just a

data Either a b = Left a | Right b

type String = [Char]

isTrue# :: Int# -> Bool
isTrue# 0# = False
isTrue# _ = True

seq :: a -> b -> b
seq !_ b = b

($) :: (a -> b) -> a -> b
f $ x = f x

($!) :: (a -> b) -> a -> b
f $! x = case x of !y -> f y

(&) :: a -> (a -> b) -> b
x & f = f x

(.) :: (b -> c) -> (a -> b) -> a -> c
(.) f g = \x -> f (g x)

id :: a -> a
id x = x

const :: a -> b -> a
const x _ = x

flip :: (a -> b -> c) -> b -> a -> c
flip f x y = f y x

on :: (b -> b -> c) -> (a -> b) -> a -> a -> c
on op f x y = f x `op` f y

fix :: (a -> a) -> a
fix f = let x = f x in x

asTypeOf :: a -> a -> a
asTypeOf = const

until :: (a -> Bool) -> (a -> a) -> a -> a
until p f = go
  where
    go x
      | p x = x
      | otherwise = go (f x)

(&&), (||) :: Bool -> Bool -> Bool
True && x = x
False && _ = False
True || _ = True
False || x = x

not :: Bool -> Bool
not True = False
not False = True

otherwise :: Bool
otherwise = True

bool :: a -> a -> Bool -> a
bool f _ False = f
bool _ t True = t

tagOf :: a -> Int
tagOf x = I# (dataToTag# x)

eqTag, ltTag, leTag, gtTag, geTag :: a -> a -> Bool
eqTag a b = isTrue# (dataToTag# a ==# dataToTag# b)
ltTag a b = isTrue# (dataToTag# a <# dataToTag# b)
leTag a b = isTrue# (dataToTag# a <=# dataToTag# b)
gtTag a b = isTrue# (dataToTag# a ># dataToTag# b)
geTag a b = isTrue# (dataToTag# a >=# dataToTag# b)

compareTag :: a -> a -> Ordering
compareTag a b = compareInt# (dataToTag# a) (dataToTag# b)

compareInt# :: Int# -> Int# -> Ordering
compareInt# a b = case a <# b of
  0# -> case a ==# b of
    0# -> GT
    _ -> EQ
  _ -> LT

thenCmp :: Ordering -> Ordering -> Ordering
thenCmp EQ o = o
thenCmp o _ = o

------------------------------------------------------------------------------
-- Eq and Ord

class Eq a where
  (==), (/=) :: a -> a -> Bool
  x == y = not (x /= y)
  x /= y = not (x == y)

class (Eq a) => Ord a where
  compare :: a -> a -> Ordering
  (<), (<=), (>), (>=) :: a -> a -> Bool
  max, min :: a -> a -> a
  compare x y = if x == y then EQ else if x <= y then LT else GT
  x < y = case compare x y of LT -> True; _ -> False
  x <= y = case compare x y of GT -> False; _ -> True
  x > y = case compare x y of GT -> True; _ -> False
  x >= y = case compare x y of LT -> False; _ -> True
  max x y = if x <= y then y else x
  min x y = if x <= y then x else y

instance Eq Int where
  I# a == I# b = isTrue# (a ==# b)
  I# a /= I# b = isTrue# (a /=# b)

instance Ord Int where
  compare (I# a) (I# b) = compareInt# a b
  I# a < I# b = isTrue# (a <# b)
  I# a <= I# b = isTrue# (a <=# b)
  I# a > I# b = isTrue# (a ># b)
  I# a >= I# b = isTrue# (a >=# b)

instance Eq Word where
  W# a == W# b = isTrue# (eqWord# a b)

instance Ord Word where
  compare (W# a) (W# b) = case ltWord# a b of
    0# -> case eqWord# a b of 0# -> GT; _ -> EQ
    _ -> LT
  W# a < W# b = isTrue# (ltWord# a b)
  W# a <= W# b = isTrue# (leWord# a b)
  W# a > W# b = isTrue# (ltWord# b a)
  W# a >= W# b = isTrue# (leWord# b a)

instance Eq Char where
  C# a == C# b = isTrue# (eqChar# a b)
  C# a /= C# b = isTrue# (neChar# a b)

instance Ord Char where
  compare (C# a) (C# b) = compareInt# (ord# a) (ord# b)
  C# a < C# b = isTrue# (ltChar# a b)
  C# a <= C# b = isTrue# (leChar# a b)
  C# a > C# b = isTrue# (gtChar# a b)
  C# a >= C# b = isTrue# (geChar# a b)

instance Eq Double where
  D# a == D# b = isTrue# (a ==## b)
  D# a /= D# b = isTrue# (a /=## b)

instance Ord Double where
  compare (D# a) (D# b) = case a <## b of
    0# -> case a ==## b of 0# -> GT; _ -> EQ
    _ -> LT
  D# a < D# b = isTrue# (a <## b)
  D# a <= D# b = isTrue# (a <=## b)
  D# a > D# b = isTrue# (a >## b)
  D# a >= D# b = isTrue# (a >=## b)

instance Eq Float where
  F# a == F# b = isTrue# (float2Double# a ==## float2Double# b)
  F# a /= F# b = isTrue# (float2Double# a /=## float2Double# b)

instance Ord Float where
  compare a b = compare (float2Double a) (float2Double b)
  a < b = float2Double a < float2Double b
  a <= b = float2Double a <= float2Double b
  a > b = float2Double a > float2Double b
  a >= b = float2Double a >= float2Double b

instance Eq Integer where
  IS a == IS b = isTrue# (a ==# b)
  IB a == IB b = isTrue# (bigCmp# a b ==# 0#)
  _ == _ = False

instance Ord Integer where
  compare (IS a) (IS b) = compareInt# a b
  compare a b = compareInt# (bigCmp# (toBig# a) (toBig# b)) 0#
  IS a < IS b = isTrue# (a <# b)
  a < b = case compare a b of LT -> True; _ -> False
  IS a <= IS b = isTrue# (a <=# b)
  a <= b = case compare a b of GT -> False; _ -> True
  IS a > IS b = isTrue# (a ># b)
  a > b = case compare a b of GT -> True; _ -> False
  IS a >= IS b = isTrue# (a >=# b)
  a >= b = case compare a b of LT -> False; _ -> True

instance (Eq a) => Eq [a] where
  [] == [] = True
  (x : xs) == (y : ys) = x == y && xs == ys
  _ == _ = False

instance (Ord a) => Ord [a] where
  compare [] [] = EQ
  compare [] _ = LT
  compare _ [] = GT
  compare (x : xs) (y : ys) = case compare x y of
    EQ -> compare xs ys
    o -> o

deriving instance Eq Bool

deriving instance Ord Bool

deriving instance Eq Ordering

deriving instance Ord Ordering

deriving instance (Eq a) => Eq (Maybe a)

deriving instance (Ord a) => Ord (Maybe a)

deriving instance (Eq a, Eq b) => Eq (Either a b)

deriving instance (Ord a, Ord b) => Ord (Either a b)

instance Eq () where
  _ == _ = True

instance Ord () where
  compare _ _ = EQ

instance (Eq a, Eq b) => Eq (a, b) where
  (a, b) == (a', b') = a == a' && b == b'

instance (Ord a, Ord b) => Ord (a, b) where
  compare (a, b) (a', b') = compare a a' `thenCmp` compare b b'

instance (Eq a, Eq b, Eq c) => Eq (a, b, c) where
  (a, b, c) == (a', b', c') = a == a' && b == b' && c == c'

instance (Ord a, Ord b, Ord c) => Ord (a, b, c) where
  compare (a, b, c) (a', b', c') = compare a a' `thenCmp` (compare b b' `thenCmp` compare c c')

instance (Eq a, Eq b, Eq c, Eq d) => Eq (a, b, c, d) where
  (a, b, c, d) == (a', b', c', d') = a == a' && b == b' && c == c' && d == d'

instance (Ord a, Ord b, Ord c, Ord d) => Ord (a, b, c, d) where
  compare (a, b, c, d) (a', b', c', d') =
    compare a a' `thenCmp` (compare b b' `thenCmp` (compare c c' `thenCmp` compare d d'))

instance (Eq a, Eq b, Eq c, Eq d, Eq e) => Eq (a, b, c, d, e) where
  (a, b, c, d, e) == (a', b', c', d', e') = a == a' && b == b' && c == c' && d == d' && e == e'

instance (Ord a, Ord b, Ord c, Ord d, Ord e) => Ord (a, b, c, d, e) where
  compare (a, b, c, d, e) (a', b', c', d', e') =
    compare a a' `thenCmp` (compare b b' `thenCmp` (compare c c' `thenCmp` (compare d d' `thenCmp` compare e e')))

instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f) => Eq (a, b, c, d, e, f) where
  (a, b, c, d, e, f) == (a', b', c', d', e', f') =
    a == a' && b == b' && c == c' && d == d' && e == e' && f == f'

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f) => Ord (a, b, c, d, e, f) where
  compare (a, b, c, d, e, f) (a', b', c', d', e', f') = compare ((a, b, c), (d, e, f)) ((a', b', c'), (d', e', f'))

instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f, Eq g) => Eq (a, b, c, d, e, f, g) where
  (a, b, c, d, e, f, g) == (a', b', c', d', e', f', g') =
    a == a' && b == b' && c == c' && d == d' && e == e' && f == f' && g == g'

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g) => Ord (a, b, c, d, e, f, g) where
  compare (a, b, c, d, e, f, g) (a', b', c', d', e', f', g') =
    compare ((a, b, c), (d, e, f, g)) ((a', b', c'), (d', e', f', g'))

instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f, Eq g, Eq h) => Eq (a, b, c, d, e, f, g, h) where
  (a, b, c, d, e, f, g, h) == (a', b', c', d', e', f', g', h') = (a, b, c, d) == (a', b', c', d') && (e, f, g, h) == (e', f', g', h')

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h) => Ord (a, b, c, d, e, f, g, h) where
  compare (a, b, c, d, e, f, g, h) (a', b', c', d', e', f', g', h') = compare ((a, b, c, d), (e, f, g, h)) ((a', b', c', d'), (e', f', g', h'))

instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f, Eq g, Eq h, Eq i) => Eq (a, b, c, d, e, f, g, h, i) where
  (a, b, c, d, e, f, g, h, i) == (a', b', c', d', e', f', g', h', i') = (a, b, c, d) == (a', b', c', d') && (e, f, g, h, i) == (e', f', g', h', i')

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i) => Ord (a, b, c, d, e, f, g, h, i) where
  compare (a, b, c, d, e, f, g, h, i) (a', b', c', d', e', f', g', h', i') = compare ((a, b, c, d), (e, f, g, h, i)) ((a', b', c', d'), (e', f', g', h', i'))

instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f, Eq g, Eq h, Eq i, Eq j) => Eq (a, b, c, d, e, f, g, h, i, j) where
  (a, b, c, d, e, f, g, h, i, j) == (a', b', c', d', e', f', g', h', i', j') = (a, b, c, d, e) == (a', b', c', d', e') && (f, g, h, i, j) == (f', g', h', i', j')

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j) => Ord (a, b, c, d, e, f, g, h, i, j) where
  compare (a, b, c, d, e, f, g, h, i, j) (a', b', c', d', e', f', g', h', i', j') = compare ((a, b, c, d, e), (f, g, h, i, j)) ((a', b', c', d', e'), (f', g', h', i', j'))

instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f, Eq g, Eq h, Eq i, Eq j, Eq k) => Eq (a, b, c, d, e, f, g, h, i, j, k) where
  (a, b, c, d, e, f, g, h, i, j, k) == (a', b', c', d', e', f', g', h', i', j', k') = (a, b, c, d, e) == (a', b', c', d', e') && (f, g, h, i, j, k) == (f', g', h', i', j', k')

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k) => Ord (a, b, c, d, e, f, g, h, i, j, k) where
  compare (a, b, c, d, e, f, g, h, i, j, k) (a', b', c', d', e', f', g', h', i', j', k') = compare ((a, b, c, d, e), (f, g, h, i, j, k)) ((a', b', c', d', e'), (f', g', h', i', j', k'))

instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f, Eq g, Eq h, Eq i, Eq j, Eq k, Eq l) => Eq (a, b, c, d, e, f, g, h, i, j, k, l) where
  (a, b, c, d, e, f, g, h, i, j, k, l) == (a', b', c', d', e', f', g', h', i', j', k', l') = (a, b, c, d, e, f) == (a', b', c', d', e', f') && (g, h, i, j, k, l) == (g', h', i', j', k', l')

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k, Ord l) => Ord (a, b, c, d, e, f, g, h, i, j, k, l) where
  compare (a, b, c, d, e, f, g, h, i, j, k, l) (a', b', c', d', e', f', g', h', i', j', k', l') = compare ((a, b, c, d, e, f), (g, h, i, j, k, l)) ((a', b', c', d', e', f'), (g', h', i', j', k', l'))

instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f, Eq g, Eq h, Eq i, Eq j, Eq k, Eq l, Eq m) => Eq (a, b, c, d, e, f, g, h, i, j, k, l, m) where
  (a, b, c, d, e, f, g, h, i, j, k, l, m) == (a', b', c', d', e', f', g', h', i', j', k', l', m') = (a, b, c, d, e, f) == (a', b', c', d', e', f') && (g, h, i, j, k, l, m) == (g', h', i', j', k', l', m')

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k, Ord l, Ord m) => Ord (a, b, c, d, e, f, g, h, i, j, k, l, m) where
  compare (a, b, c, d, e, f, g, h, i, j, k, l, m) (a', b', c', d', e', f', g', h', i', j', k', l', m') = compare ((a, b, c, d, e, f), (g, h, i, j, k, l, m)) ((a', b', c', d', e', f'), (g', h', i', j', k', l', m'))

instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f, Eq g, Eq h, Eq i, Eq j, Eq k, Eq l, Eq m, Eq n) => Eq (a, b, c, d, e, f, g, h, i, j, k, l, m, n) where
  (a, b, c, d, e, f, g, h, i, j, k, l, m, n) == (a', b', c', d', e', f', g', h', i', j', k', l', m', n') = (a, b, c, d, e, f, g) == (a', b', c', d', e', f', g') && (h, i, j, k, l, m, n) == (h', i', j', k', l', m', n')

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k, Ord l, Ord m, Ord n) => Ord (a, b, c, d, e, f, g, h, i, j, k, l, m, n) where
  compare (a, b, c, d, e, f, g, h, i, j, k, l, m, n) (a', b', c', d', e', f', g', h', i', j', k', l', m', n') = compare ((a, b, c, d, e, f, g), (h, i, j, k, l, m, n)) ((a', b', c', d', e', f', g'), (h', i', j', k', l', m', n'))

instance (Eq a, Eq b, Eq c, Eq d, Eq e, Eq f, Eq g, Eq h, Eq i, Eq j, Eq k, Eq l, Eq m, Eq n, Eq o) => Eq (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) where
  (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) == (a', b', c', d', e', f', g', h', i', j', k', l', m', n', o') = (a, b, c, d, e, f, g) == (a', b', c', d', e', f', g') && (h, i, j, k, l, m, n, o) == (h', i', j', k', l', m', n', o')

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k, Ord l, Ord m, Ord n, Ord o) => Ord (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) where
  compare (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) (a', b', c', d', e', f', g', h', i', j', k', l', m', n', o') = compare ((a, b, c, d, e, f, g), (h, i, j, k, l, m, n, o)) ((a', b', c', d', e', f', g'), (h', i', j', k', l', m', n', o'))

comparing :: (Ord b) => (a -> b) -> a -> a -> Ordering
comparing p x y = compare (p x) (p y)

------------------------------------------------------------------------------
-- Enum and Bounded

class Bounded a where
  minBound, maxBound :: a

class Enum a where
  succ, pred :: a -> a
  toEnum :: Int -> a
  fromEnum :: a -> Int
  enumFrom :: a -> [a]
  enumFromThen :: a -> a -> [a]
  enumFromTo :: a -> a -> [a]
  enumFromThenTo :: a -> a -> a -> [a]
  succ x = toEnum (fromEnum x + 1)
  pred x = toEnum (fromEnum x - 1)
  enumFrom x = map toEnum (enumFrom (fromEnum x))
  enumFromThen x y = map toEnum (enumFromThen (fromEnum x) (fromEnum y))
  enumFromTo x y = map toEnum (enumFromTo (fromEnum x) (fromEnum y))
  enumFromThenTo x y z = map toEnum (enumFromThenTo (fromEnum x) (fromEnum y) (fromEnum z))

deriving instance Bounded Bool

deriving instance Enum Bool

deriving instance Bounded Ordering

deriving instance Enum Ordering

instance Bounded () where
  minBound = ()
  maxBound = ()

instance Enum () where
  toEnum 0 = ()
  toEnum n = toEnumError n
  fromEnum _ = 0
  succ _ = succError
  pred _ = predError
  enumFrom _ = [()]
  enumFromThen _ _ = let us = () : us in us
  enumFromTo _ _ = [()]
  enumFromThenTo _ _ _ = let us = () : us in us

instance Bounded Char where
  minBound = '\0'
  maxBound = '\x10ffff'

instance Bounded Int where
  minBound = I# (-9223372036854775808#)
  maxBound = I# 9223372036854775807#

instance Bounded Word where
  minBound = W# 0##
  maxBound = W# 18446744073709551615##

instance (Bounded a, Bounded b) => Bounded (a, b) where
  minBound = (minBound, minBound)
  maxBound = (maxBound, maxBound)

instance (Bounded a, Bounded b, Bounded c) => Bounded (a, b, c) where
  minBound = (minBound, minBound, minBound)
  maxBound = (maxBound, maxBound, maxBound)

instance Enum Int where
  succ x
    | x == maxBound = succError
    | otherwise = x + 1
  pred x
    | x == minBound = predError
    | otherwise = x - 1
  toEnum x = x
  fromEnum x = x
  enumFrom (I# a) = eftInt a 9223372036854775807#
  enumFromTo (I# a) (I# b) = eftInt a b
  enumFromThen (I# a) (I# b) = case b >=# a of
    0# -> efdtIntDn a (b -# a) (-9223372036854775808#)
    _ -> efdtIntUp a (b -# a) 9223372036854775807#
  enumFromThenTo (I# a) (I# b) (I# c) = case b >=# a of
    0# -> efdtIntDn a (b -# a) c
    _ -> efdtIntUp a (b -# a) c

eftInt :: Int# -> Int# -> [Int]
eftInt a b = case a ># b of
  0# -> go a
  _ -> []
  where
    go x = I# x : (case x ==# b of 0# -> go (x +# 1#); _ -> [])

efdtIntUp, efdtIntDn :: Int# -> Int# -> Int# -> [Int]
efdtIntUp a d c = case a ># c of
  0# -> go a
  _ -> []
  where
    go x =
      I# x
        : ( case x ># (c -# d) of
              0# -> go (x +# d)
              _ -> []
          )
efdtIntDn a d c = case a <# c of
  0# -> go a
  _ -> []
  where
    go x =
      I# x
        : ( case x <# (c -# d) of
              0# -> go (x +# d)
              _ -> []
          )

instance Enum Word where
  succ x
    | x == maxBound = succError
    | otherwise = x + 1
  pred x
    | x == 0 = predError
    | otherwise = x - 1
  toEnum (I# x) = W# (int2Word# x)
  fromEnum (W# x) = I# (word2Int# x)
  enumFrom x = enumFromTo x maxBound
  enumFromTo x y = map fromInteger (enumFromTo (toInteger x) (toInteger y))
  enumFromThen x y = enumFromThenTo x y (if y >= x then maxBound else 0)
  enumFromThenTo x y z = map fromInteger (enumFromThenTo (toInteger x) (toInteger y) (toInteger z))

instance Enum Char where
  succ c
    | c == maxBound = succError
    | otherwise = chr (ord c + 1)
  pred c
    | c == '\0' = predError
    | otherwise = chr (ord c - 1)
  toEnum = chr
  fromEnum = ord
  enumFrom c = map unsafeChr (enumFromTo (ord c) 0x10ffff)
  enumFromTo a b = map unsafeChr (enumFromTo (ord a) (ord b))
  enumFromThen a b = map unsafeChr (enumFromThenTo (ord a) (ord b) (if b >= a then 0x10ffff else 0))
  enumFromThenTo a b c = map unsafeChr (enumFromThenTo (ord a) (ord b) (ord c))

instance Enum Integer where
  succ x = x + 1
  pred x = x - 1
  toEnum (I# n) = IS n
  fromEnum n = integerToInt n
  enumFrom x = x `seq` (x : enumFrom (x + 1))
  enumFromThen x y = go x
    where
      d = y - x
      go v = v `seq` (v : go (v + d))
  enumFromTo x lim = go x
    where
      go v
        | v > lim = []
        | otherwise = v : go (v + 1)
  enumFromThenTo x y lim
    | d >= 0 = up x
    | otherwise = dn x
    where
      d = y - x
      up v
        | v > lim = []
        | otherwise = v : up (v + d)
      dn v
        | v < lim = []
        | otherwise = v : dn (v + d)

numericEnumFrom :: (Fractional a) => a -> [a]
numericEnumFrom n = go 0
  where
    go !k = let !n' = n + k in n' : go (k + 1)

numericEnumFromThen :: (Fractional a) => a -> a -> [a]
numericEnumFromThen n m = go 0
  where
    step = m - n
    go !k = let !n' = n + k * step in n' : go (k + 1)

numericEnumFromTo :: (Ord a, Fractional a) => a -> a -> [a]
numericEnumFromTo n m = takeWhile (<= m + 1 / 2) (numericEnumFrom n)

numericEnumFromThenTo :: (Ord a, Fractional a) => a -> a -> a -> [a]
numericEnumFromThenTo e1 e2 e3 = takeWhile p (numericEnumFromThen e1 e2)
  where
    mid = (e2 - e1) / 2
    p
      | e2 >= e1 = (<= e3 + mid)
      | otherwise = (>= e3 + mid)

instance Enum Double where
  succ x = x + 1
  pred x = x - 1
  toEnum = int2Double
  fromEnum = double2Int
  enumFrom = numericEnumFrom
  enumFromTo = numericEnumFromTo
  enumFromThen = numericEnumFromThen
  enumFromThenTo = numericEnumFromThenTo

instance Enum Float where
  succ x = x + 1
  pred x = x - 1
  toEnum n = double2Float (int2Double n)
  fromEnum x = double2Int (float2Double x)
  enumFrom = numericEnumFrom
  enumFromTo = numericEnumFromTo
  enumFromThen = numericEnumFromThen
  enumFromThenTo = numericEnumFromThenTo

toEnumError :: Int -> a
toEnumError n = errorWithoutStackTrace ("Prelude.Enum.toEnum: bad argument " ++ showsPrec 11 n "")

succError, predError :: a
succError = errorWithoutStackTrace "Prelude.Enum.succ: bad argument"
predError = errorWithoutStackTrace "Prelude.Enum.pred: bad argument"

------------------------------------------------------------------------------
-- Numeric classes

class Num a where
  (+), (-), (*) :: a -> a -> a
  negate, abs, signum :: a -> a
  fromInteger :: Integer -> a
  x - y = x + negate y
  negate x = fromInteger (IS 0#) - x

class (Num a, Ord a) => Real a where
  toRational :: a -> Rational

class (Real a, Enum a) => Integral a where
  quot, rem, div, mod :: a -> a -> a
  quotRem, divMod :: a -> a -> (a, a)
  toInteger :: a -> Integer
  n `quot` d = case quotRem n d of (q, _) -> q
  n `rem` d = case quotRem n d of (_, r) -> r
  n `div` d = case divMod n d of (q, _) -> q
  n `mod` d = case divMod n d of (_, r) -> r
  divMod n d = case quotRem n d of
    qr@(q, r) -> if signum r == negate (signum d) then (q - fromInteger (IS 1#), r + d) else qr

class (Num a) => Fractional a where
  (/) :: a -> a -> a
  recip :: a -> a
  fromRational :: Rational -> a
  recip x = 1 / x
  x / y = x * recip y

class (Fractional a) => Floating a where
  pi :: a
  exp, log, sqrt :: a -> a
  (**), logBase :: a -> a -> a
  sin, cos, tan, asin, acos, atan :: a -> a
  sinh, cosh, tanh, asinh, acosh, atanh :: a -> a
  log1p, expm1, log1pexp, log1mexp :: a -> a
  log1p x = log (1 + x)
  expm1 x = exp x - 1
  log1pexp x = log1p (exp x)
  log1mexp x = log1p (negate (exp x))
  x ** y = exp (log x * y)
  logBase x y = log y / log x
  sqrt x = x ** 0.5
  tan x = sin x / cos x
  tanh x = sinh x / cosh x

class (Real a, Fractional a) => RealFrac a where
  properFraction :: (Integral b) => a -> (b, a)
  truncate, round, ceiling, floor :: (Integral b) => a -> b
  truncate x = case properFraction x of (m, _) -> m
  round x = case properFraction x of
    (n, r) ->
      let m = if r < 0 then n - 1 else n + 1
       in case signum (abs r - 0.5) of
            s
              | s == -1 -> n
              | s == 0 -> if even n then n else m
              | s == 1 -> m
              | otherwise -> errorWithoutStackTrace "round default defn: Bad value"
  ceiling x = case properFraction x of (n, r) -> if r > 0 then n + 1 else n
  floor x = case properFraction x of (n, r) -> if r < 0 then n - 1 else n

class (RealFrac a, Floating a) => RealFloat a where
  floatRadix :: a -> Integer
  floatDigits :: a -> Int
  floatRange :: a -> (Int, Int)
  decodeFloat :: a -> (Integer, Int)
  encodeFloat :: Integer -> Int -> a
  exponent :: a -> Int
  significand :: a -> a
  scaleFloat :: Int -> a -> a
  isNaN, isInfinite, isDenormalized, isNegativeZero, isIEEE :: a -> Bool
  atan2 :: a -> a -> a
  floatRadix _ = 2
  isIEEE _ = True
  exponent x = case decodeFloat x of (m, n) -> if m == 0 then 0 else n + floatDigits x
  significand x = case decodeFloat x of (m, _) -> encodeFloat m (negate (floatDigits x))
  scaleFloat 0 x = x
  scaleFloat k x
    | x == 0 || isNaN x || isInfinite x = x
    | otherwise = case decodeFloat x of (m, n) -> encodeFloat m (n + k)

divZeroError, overflowError :: a
divZeroError = throw DivideByZero
overflowError = throw Overflow

instance Num Int where
  I# a + I# b = I# (a +# b)
  I# a - I# b = I# (a -# b)
  I# a * I# b = I# (a *# b)
  negate (I# a) = I# (negateInt# a)
  abs n = if n < 0 then negate n else n
  signum n = if n < 0 then -1 else if n == 0 then 0 else 1
  fromInteger n = integerToInt n

instance Real Int where
  toRational (I# x) = IS x :% 1

instance Integral Int where
  toInteger (I# a) = IS a
  quot (I# a) (I# b) = case b of
    0# -> divZeroError
    -1# -> case a of -9223372036854775808# -> overflowError; _ -> I# (negateInt# a)
    _ -> I# (quotInt# a b)
  rem (I# a) (I# b) = case b of
    0# -> divZeroError
    -1# -> 0
    _ -> I# (remInt# a b)
  div (I# a) (I# b) = case b of
    0# -> divZeroError
    -1# -> case a of -9223372036854775808# -> overflowError; _ -> I# (negateInt# a)
    _ -> I# (divInt# a b)
  mod (I# a) (I# b) = case b of
    0# -> divZeroError
    -1# -> 0
    _ -> I# (modInt# a b)

  -- Division by zero fails at once, an overflow only in the quotient.
  quotRem a@(I# x) b@(I# y) = case y of
    0# -> divZeroError
    -1# -> (quot a b, 0)
    _ -> (I# (quotInt# x y), I# (remInt# x y))
  divMod a@(I# x) b@(I# y) = case y of
    0# -> divZeroError
    -1# -> (div a b, 0)
    _ -> (I# (divInt# x y), I# (modInt# x y))

divInt#, modInt# :: Int# -> Int# -> Int#
divInt# a b = case remInt# a b of
  0# -> quotInt# a b
  r -> case xorI# r b <# 0# of
    0# -> quotInt# a b
    _ -> quotInt# a b -# 1#
modInt# a b = case remInt# a b of
  0# -> 0#
  r -> case xorI# r b <# 0# of
    0# -> r
    _ -> r +# b

instance Num Word where
  W# a + W# b = W# (plusWord# a b)
  W# a - W# b = W# (minusWord# a b)
  W# a * W# b = W# (timesWord# a b)
  negate (W# a) = W# (minusWord# 0## a)
  abs x = x
  signum x = if x == 0 then 0 else 1
  fromInteger n = case integerToInt n of I# i -> W# (int2Word# i)

instance Real Word where
  toRational x = toInteger x :% 1

instance Integral Word where
  toInteger = integerFromWord
  quot (W# a) (W# b) = case b of 0## -> divZeroError; _ -> W# (quotWord# a b)
  rem (W# a) (W# b) = case b of 0## -> divZeroError; _ -> W# (remWord# a b)
  div = quot
  mod = rem
  quotRem (W# a) (W# b) = case b of 0## -> divZeroError; _ -> (W# (quotWord# a b), W# (remWord# a b))
  divMod = quotRem

-- Integer

toBig# :: Integer -> BigInt#
toBig# (IS a) = bigFromInt# a
toBig# (IB a) = a

norm# :: BigInt# -> Integer
norm# b = case bigFits# b of
  0# -> IB b
  _ -> IS (bigToInt# b)

integerFromWords# :: Addr# -> Integer
integerFromWords# a = IB (bigFromHex# a)

integerToInt :: Integer -> Int
integerToInt (IS a) = I# a
integerToInt (IB b) = I# (bigToInt# b)

integerToDouble :: Integer -> Double
integerToDouble (IS a) = D# (int2Double# a)
integerToDouble (IB b) = D# (bigToDouble# b)

integerFromWord :: Word -> Integer
integerFromWord (W# a) = case word2Int# a >=# 0# of
  0# -> IB (bigFromWord# a)
  _ -> IS (word2Int# a)

instance Num Integer where
  IS a + IS b = case addOv# a b of
    0# -> IS (a +# b)
    _ -> IB (bigAdd# (bigFromInt# a) (bigFromInt# b))
  a + b = norm# (bigAdd# (toBig# a) (toBig# b))
  IS a - IS b = case subOv# a b of
    0# -> IS (a -# b)
    _ -> IB (bigSub# (bigFromInt# a) (bigFromInt# b))
  a - b = norm# (bigSub# (toBig# a) (toBig# b))
  IS a * IS b = case mulOv# a b of
    0# -> IS (a *# b)
    _ -> IB (bigMul# (bigFromInt# a) (bigFromInt# b))
  a * b = norm# (bigMul# (toBig# a) (toBig# b))
  negate a = IS 0# - a
  abs n = if n < 0 then negate n else n
  signum n = if n < 0 then -1 else if n == 0 then 0 else 1
  fromInteger n = n

instance Real Integer where
  toRational x = x :% 1

instance Integral Integer where
  toInteger n = n
  quot (IS a) (IS b) = case b of
    0# -> divZeroError
    -1# -> negate (IS a)
    _ -> IS (quotInt# a b)
  quot _ (IS 0#) = divZeroError
  quot a b = norm# (bigQuot# (toBig# a) (toBig# b))
  rem (IS a) (IS b) = case b of
    0# -> divZeroError
    -1# -> 0
    _ -> IS (remInt# a b)
  rem _ (IS 0#) = divZeroError
  rem a b = norm# (bigRem# (toBig# a) (toBig# b))
  div (IS a) (IS b) = case b of
    0# -> divZeroError
    -1# -> negate (IS a)
    _ -> IS (divInt# a b)
  div a b = case divMod a b of (q, _) -> q
  mod (IS a) (IS b) = case b of
    0# -> divZeroError
    -1# -> 0
    _ -> IS (modInt# a b)
  mod a b = case divMod a b of (_, r) -> r
  quotRem a b = case b of
    IS 0# -> divZeroError
    _ ->
      let !q = quot a b
          !r = rem a b
       in (q, r)
  divMod a b = case quotRem a b of
    qr@(q, r) -> if signum r == negate (signum b) then (q - 1, r + b) else qr

-- Double and Float

int2Double :: Int -> Double
int2Double (I# a) = D# (int2Double# a)

double2Int :: Double -> Int
double2Int (D# a) = I# (double2Int# a)

float2Double :: Float -> Double
float2Double (F# a) = D# (float2Double# a)

double2Float :: Double -> Float
double2Float (D# a) = F# (double2Float# a)

instance Num Double where
  D# a + D# b = D# (a +## b)
  D# a - D# b = D# (a -## b)
  D# a * D# b = D# (a *## b)
  negate (D# a) = D# (negateDouble# a)
  abs (D# a) = D# (fabsDouble# a)
  signum x = if x > 0 then 1 else if x < 0 then -1 else x
  fromInteger n = integerToDouble n

instance Real Double where
  toRational x = case decodeFloat x of
    (m, e)
      | e >= 0 -> (m * 2 ^ e) :% 1
      | otherwise -> m % (2 ^ negate e)

instance Fractional Double where
  D# a / D# b = D# (a /## b)
  recip x = 1 / x
  fromRational = rationalToDouble

instance Floating Double where
  log1p (D# x) = D# (log1pDouble# x)
  expm1 (D# x) = D# (expm1Double# x)
  log1mexp x = if x > negate (log 2) then log (negate (expm1 x)) else log1p (negate (exp x))
  log1pexp a
    | a <= 18 = log1p (exp a)
    | a <= 100 = a + exp (negate a)
    | otherwise = a
  pi = 3.141592653589793
  exp (D# x) = D# (expDouble# x)
  log (D# x) = D# (logDouble# x)
  sqrt (D# x) = D# (sqrtDouble# x)
  D# x ** D# y = D# (powDouble# x y)
  sin (D# x) = D# (sinDouble# x)
  cos (D# x) = D# (cosDouble# x)
  tan (D# x) = D# (tanDouble# x)
  asin (D# x) = D# (asinDouble# x)
  acos (D# x) = D# (acosDouble# x)
  atan (D# x) = D# (atanDouble# x)
  sinh (D# x) = D# (sinhDouble# x)
  cosh (D# x) = D# (coshDouble# x)
  tanh (D# x) = D# (tanhDouble# x)
  asinh (D# x) = D# (asinhDouble# x)
  acosh (D# x) = D# (acoshDouble# x)
  atanh (D# x) = D# (atanhDouble# x)

instance RealFrac Double where
  properFraction x
    | abs x < 9.0e18 = case double2Int x of n -> (fromIntegral n, (x - int2Double n) + 0.0)
    | otherwise = (fromInteger (doubleToInteger x), 0)
  truncate x
    | abs x < 9.0e18 = fromIntegral (double2Int x)
    | otherwise = fromInteger (doubleToInteger x)

instance RealFloat Double where
  floatDigits _ = 53
  floatRange _ = (-1021, 1024)
  decodeFloat = decodeDouble
  encodeFloat = encodeDouble
  isNaN x = x /= x
  isInfinite x = x == 1 / 0 || x == -1 / 0
  isDenormalized x = x /= 0 && abs x < 2.2250738585072014e-308
  isNegativeZero (D# x) = isTrue# (doubleBits# x ==# (-9223372036854775808#))
  atan2 (D# x) (D# y) = D# (atan2Double# x y)

-- | Truncates; infinities and NaN give the value of their bit pattern, as GHC does.
doubleToInteger :: Double -> Integer
doubleToInteger x = case decodeDouble x of
  (m, e)
    | e >= 0 -> m * 2 ^ e
    | otherwise -> m `quot` 2 ^ negate e

decodeDouble :: Double -> (Integer, Int)
decodeDouble (D# d)
  | isTrue# (d ==## 0.0##) = (0, 0)
  | otherwise =
      let bits = doubleBits# d
          e = I# (andI# (srlI# bits 52#) 2047#)
          frac = andI# bits 4503599627370495#
          sign m = if isTrue# (bits <# 0#) then negate m else m
       in if e == 0
            then normal (sign (IS frac)) (-1074)
            else (sign (IS (orI# frac 4503599627370496#)), e - 1075)
  where
    normal m k
      | abs m < 4503599627370496 = normal (m * 2) (k - 1)
      | otherwise = (m, k)

encodeDouble :: Integer -> Int -> Double
encodeDouble m e
  | m == 0 = 0
  | e > 2000 = integerToDouble (signum m) / 0
  | otherwise = scale (integerToDouble m') e'
  where
    -- keep 53 bits plus sticky information so that scaling rounds once
    (m', e') = shrink m e
    shrink v k
      | abs v >= 18014398509481984 = shrink (v `quot` 2) (k + 1)
      | otherwise = (v, k)
    scale x k
      | k > 1000 = scale (x * twoTo 1000) (k - 1000)
      | k < -1000 = scale (x * twoTo (-1000)) (k + 1000)
      | otherwise = x * twoTo k
    twoTo (I# k) = D# (doubleFromBits# (shlI# (k +# 1023#) 52#))

-- | Correctly rounded conversion.
rationalToDouble :: Rational -> Double
rationalToDouble (n :% d)
  | d == 0 = if n == 0 then 0 / 0 else if n < 0 then -1 / 0 else 1 / 0
  | n == 0 = 0
  | n < 0 = negate (positive (negate n))
  | otherwise = positive n
  where
    small v = v < 9007199254740992
    positive m
      | small m && small d = integerToDouble m / integerToDouble d
      | otherwise =
          let e0 = integerLog2 m - integerLog2 d - 53
              e = if e0 < -1074 then -1074 else e0
              (q, r) = if e >= 0 then m `quotRem` (d * 2 ^ e) else (m * 2 ^ negate e) `quotRem` d
              -- q has 53 or 54 bits
              den = if e >= 0 then d * 2 ^ e else d
           in if q >= 9007199254740992 && e >= -1074
                then finish (q `quot` 2) (if odd q then (if r == 0 then EQ else GT) else LT) (e + 1)
                else finish q (compare (2 * r) den) e
    finish q o e =
      encodeDouble
        ( case o of
            LT -> q
            GT -> q + 1
            EQ -> if even q then q else q + 1
        )
        e

integerLog2 :: Integer -> Int
integerLog2 (IS n) = 63 - I# (clz# n)
integerLog2 n = go 0 n
  where
    go !k v
      | v < 18446744073709551616 = k + small v
      | otherwise = go (k + 64) (integerShiftR v 64)
    small v = if v >= 9223372036854775808 then 63 else case v of IS i -> 63 - I# (clz# i); _ -> 63

integerShiftL, integerShiftR :: Integer -> Int -> Integer
integerShiftL n (I# k) = norm# (bigShl# (toBig# n) k)
integerShiftR (IS n) (I# k) = case k >=# 64# of
  0# -> IS (sraI# n k)
  _ -> IS (sraI# n 63#)
integerShiftR n (I# k) = norm# (bigShr# (toBig# n) k)

instance Num Float where
  a + b = double2Float (float2Double a + float2Double b)
  a - b = double2Float (float2Double a - float2Double b)
  a * b = double2Float (float2Double a * float2Double b)
  negate a = double2Float (negate (float2Double a))
  abs a = double2Float (abs (float2Double a))
  signum a = double2Float (signum (float2Double a))
  fromInteger n = rationalToFloat (n :% 1)

instance Real Float where
  toRational a = toRational (float2Double a)

instance Fractional Float where
  a / b = double2Float (float2Double a / float2Double b)
  fromRational = rationalToFloat

instance Floating Float where
  log1p x = double2Float (log1p (float2Double x))
  expm1 x = double2Float (expm1 (float2Double x))
  log1mexp x = double2Float (log1mexp (float2Double x))
  log1pexp x = double2Float (log1pexp (float2Double x))
  pi = 3.1415927
  exp = liftFloat exp
  log = liftFloat log
  sqrt = liftFloat sqrt
  a ** b = double2Float (float2Double a ** float2Double b)
  sin = liftFloat sin
  cos = liftFloat cos
  tan = liftFloat tan
  asin = liftFloat asin
  acos = liftFloat acos
  atan = liftFloat atan
  sinh = liftFloat sinh
  cosh = liftFloat cosh
  tanh = liftFloat tanh
  asinh = liftFloat asinh
  acosh = liftFloat acosh
  atanh = liftFloat atanh

instance RealFrac Float where
  properFraction x = case properFraction (float2Double x) of (n, r) -> (n, double2Float r)
  truncate x = truncate (float2Double x)

instance RealFloat Float where
  floatDigits _ = 24
  floatRange _ = (-125, 128)
  decodeFloat x = case decodeDouble (float2Double x) of
    (m, e)
      | m == 0 -> (0, 0)
      | otherwise -> (m `quot` 536870912, e + 29)
  encodeFloat m e = double2Float (encodeDouble m e)
  isNaN x = x /= x
  isInfinite x = isInfinite (float2Double x)
  isDenormalized x = x /= 0 && abs (float2Double x) < 1.1754943508222875e-38
  isNegativeZero x = isNegativeZero (float2Double x)
  atan2 a b = double2Float (atan2 (float2Double a) (float2Double b))

liftFloat :: (Double -> Double) -> Float -> Float
liftFloat f x = double2Float (f (float2Double x))

rationalToFloat :: Rational -> Float
rationalToFloat r = double2Float (rationalToDouble r)

-- Ratio

data Ratio a = !a :% !a

type Rational = Ratio Integer

mkRationalLit :: Integer -> Integer -> Rational
mkRationalLit n d = n % d

(%) :: (Integral a) => a -> a -> Ratio a
x % y = reduce (x * signum y) (abs y)

reduce :: (Integral a) => a -> a -> Ratio a
reduce x y
  | y == 0 = throw RatioZeroDenominator
  | otherwise = (x `quot` d) :% (y `quot` d)
  where
    d = gcd x y

numerator, denominator :: Ratio a -> a
numerator (x :% _) = x
denominator (_ :% y) = y

instance (Eq a) => Eq (Ratio a) where
  (a :% b) == (c :% d) = a == c && b == d

instance (Integral a) => Ord (Ratio a) where
  compare (x :% y) (x' :% y') = compare (x * y') (x' * y)
  (x :% y) <= (x' :% y') = x * y' <= x' * y
  (x :% y) < (x' :% y') = x * y' < x' * y

instance (Integral a) => Num (Ratio a) where
  (x :% y) + (x' :% y') = reduce (x * y' + x' * y) (y * y')
  (x :% y) - (x' :% y') = reduce (x * y' - x' * y) (y * y')
  (x :% y) * (x' :% y') = reduce (x * x') (y * y')
  negate (x :% y) = negate x :% y
  abs (x :% y) = abs x :% y
  signum (x :% _) = signum x :% 1
  fromInteger x = fromInteger x :% 1

instance (Integral a) => Fractional (Ratio a) where
  (x :% y) / (x' :% y') = (x * y') % (y * x')
  recip (x :% y)
    | x == 0 = throw RatioZeroDenominator
    | x < 0 = negate y :% negate x
    | otherwise = y :% x
  fromRational (x :% y) = fromInteger x % fromInteger y

instance (Integral a) => Real (Ratio a) where
  toRational (x :% y) = toInteger x :% toInteger y

instance (Integral a) => RealFrac (Ratio a) where
  properFraction (x :% y) = case quotRem x y of (q, r) -> (fromInteger (toInteger q), r :% y)
  round r =
    let (n, f) = properFraction r
        x = if r < 0 then -1 else 1
     in case (compare (abs f) 0.5, odd n) of
          (LT, _) -> n
          (EQ, False) -> n
          (EQ, True) -> n + x
          (GT, _) -> n + x

instance (Integral a) => Enum (Ratio a) where
  succ x = x + 1
  pred x = x - 1
  toEnum n = fromIntegral n :% 1
  fromEnum = fromInteger . truncate
  enumFrom = numericEnumFrom
  enumFromThen = numericEnumFromThen
  enumFromTo = numericEnumFromTo
  enumFromThenTo = numericEnumFromThenTo

instance (Show a) => Show (Ratio a) where
  showsPrec p (x :% y) = showParen (p > 7) (showsPrec 8 x . showString " % " . showsPrec 8 y)

subtract :: (Num a) => a -> a -> a
subtract x y = y - x

even, odd :: (Integral a) => a -> Bool
even n = n `rem` 2 == 0
odd n = n `rem` 2 /= 0

fromIntegral :: (Integral a, Num b) => a -> b
fromIntegral x = fromInteger (toInteger x)

realToFrac :: (Real a, Fractional b) => a -> b
realToFrac x = fromRational (toRational x)

gcd, lcm :: (Integral a) => a -> a -> a
gcd x y = go (abs x) (abs y)
  where
    go a b = if b == 0 then a else go b (a `rem` b)
lcm x y
  | x == 0 || y == 0 = 0
  | otherwise = abs ((x `quot` gcd x y) * y)

(^) :: (Num a, Integral b) => a -> b -> a
x0 ^ y0
  | y0 < 0 = errorWithoutStackTrace "Negative exponent"
  | y0 == 0 = 1
  | otherwise = f x0 y0
  where
    f x y
      | even y = f (x * x) (y `quot` 2)
      | y == 1 = x
      | otherwise = g (x * x) (y `quot` 2) x
    g x y z
      | even y = g (x * x) (y `quot` 2) z
      | y == 1 = x * z
      | otherwise = g (x * x) (y `quot` 2) (x * z)

(^^) :: (Fractional a, Integral b) => a -> b -> a
x ^^ n = if n >= 0 then x ^ n else recip (x ^ negate n)

------------------------------------------------------------------------------
-- Char

ord :: Char -> Int
ord (C# c) = I# (ord# c)

unsafeChr :: Int -> Char
unsafeChr (I# n) = C# (chr# n)

chr :: Int -> Char
chr n
  | n >= 0 && n <= 0x10ffff = unsafeChr n
  | otherwise = errorWithoutStackTrace "Prelude.chr: bad argument"

isDigit, isOctDigit, isHexDigit, isAsciiUpper, isAsciiLower, isAscii :: Char -> Bool
isDigit c = c >= '0' && c <= '9'
isOctDigit c = c >= '0' && c <= '7'
isHexDigit c = isDigit c || c >= 'a' && c <= 'f' || c >= 'A' && c <= 'F'
isAsciiUpper c = c >= 'A' && c <= 'Z'
isAsciiLower c = c >= 'a' && c <= 'z'
isAscii c = c < '\x80'

foreign import prim "c:hs_iswalpha" iswalpha# :: Char# -> Int#

foreign import prim "c:hs_iswalnum" iswalnum# :: Char# -> Int#

foreign import prim "c:hs_iswupper" iswupper# :: Char# -> Int#

foreign import prim "c:hs_iswlower" iswlower# :: Char# -> Int#

foreign import prim "c:hs_iswprint" iswprint# :: Char# -> Int#

foreign import prim "c:hs_iswspace" iswspace# :: Char# -> Int#

foreign import prim "c:hs_towupper" towupper# :: Char# -> Char#

foreign import prim "c:hs_towlower" towlower# :: Char# -> Char#

foreign import prim "c:hs_gencat" gencat# :: Char# -> Int#

isAlpha, isAlphaNum, isUpper, isLower, isPrint, isSpace, isControl :: Char -> Bool
isAlpha c@(C# x) = if isAscii c then isAsciiLower c || isAsciiUpper c else isTrue# (iswalpha# x)
isAlphaNum c@(C# x) = if isAscii c then isAsciiLower c || isAsciiUpper c || isDigit c else isTrue# (iswalnum# x)
isUpper c@(C# x) = if isAscii c then isAsciiUpper c else isTrue# (iswupper# x)
isLower c@(C# x) = if isAscii c then isAsciiLower c else isTrue# (iswlower# x)
isPrint c@(C# x) = if isAscii c then c >= ' ' && c < '\DEL' else isTrue# (iswprint# x)
isSpace c@(C# x) = if isAscii c then c == ' ' || c >= '\t' && c <= '\r' else isTrue# (iswspace# x)
isControl c = c < ' ' || c >= '\DEL' && c <= '\x9f'

toUpper, toLower :: Char -> Char
toUpper c@(C# x)
  | isAscii c = if isAsciiLower c then unsafeChr (ord c - 32) else c
  | otherwise = C# (towupper# x)
toLower c@(C# x)
  | isAscii c = if isAsciiUpper c then unsafeChr (ord c + 32) else c
  | otherwise = C# (towlower# x)

digitToInt :: Char -> Int
digitToInt c
  | isDigit c = ord c - ord '0'
  | c >= 'a' && c <= 'f' = ord c - ord 'a' + 10
  | c >= 'A' && c <= 'F' = ord c - ord 'A' + 10
  | otherwise = errorWithoutStackTrace ("Char.digitToInt: not a digit " ++ show c)

intToDigit :: Int -> Char
intToDigit i
  | i >= 0 && i <= 9 = unsafeChr (ord '0' + i)
  | i >= 10 && i <= 15 = unsafeChr (ord 'a' + i - 10)
  | otherwise = errorWithoutStackTrace ("Char.intToDigit: not a digit " ++ show i)

------------------------------------------------------------------------------
-- Strings of the compiler

unpackCString# :: Addr# -> [Char]
unpackCString# a = go 0#
  where
    go i = case indexCharOffAddr# a i of
      '\0'# -> []
      c -> C# c : go (i +# 1#)

-- | Text that the runtime made, up to a zero.
unpackBytes# :: ByteArray# -> [Char]
unpackBytes# b = go 0#
  where
    go i = case readByte# (unsafeThawBytes# b) i world# of
      Ret# 0# -> []
      Ret# c -> C# (chr# c) : go (i +# 1#)

-- | Modified UTF-8: NUL is C0 80 and surrogates are allowed.
unpackCStringUtf8# :: Addr# -> [Char]
unpackCStringUtf8# a = go 0#
  where
    at i = ord# (indexCharOffAddr# a i)
    cont i = andI# (at i) 63#
    go i = case at i of
      0# -> []
      c -> case c <# 128# of
        0# -> case c <# 224# of
          0# -> case c <# 240# of
            0# ->
              C#
                ( chr#
                    ( orI#
                        (shlI# (andI# c 7#) 18#)
                        ( orI#
                            (shlI# (cont (i +# 1#)) 12#)
                            (orI# (shlI# (cont (i +# 2#)) 6#) (cont (i +# 3#)))
                        )
                    )
                )
                : go (i +# 4#)
            _ ->
              C#
                ( chr#
                    ( orI#
                        (shlI# (andI# c 15#) 12#)
                        (orI# (shlI# (cont (i +# 1#)) 6#) (cont (i +# 2#)))
                    )
                )
                : go (i +# 3#)
          _ -> C# (chr# (orI# (shlI# (andI# c 31#) 6#) (cont (i +# 1#)))) : go (i +# 2#)
        _ -> C# (chr# c) : go (i +# 1#)

eqString :: String -> String -> Bool
eqString [] [] = True
eqString (a : as) (b : bs) = a == b && eqString as bs
eqString _ _ = False

class IsString a where
  fromString :: String -> a

instance (a ~ Char) => IsString [a] where
  fromString s = s

------------------------------------------------------------------------------
-- Semigroup, Monoid, Functor, Applicative, Monad

data NonEmpty a = a :| [a]

infixr 5 :|

class Semigroup a where
  (<>) :: a -> a -> a
  sconcat :: NonEmpty a -> a
  stimes :: (Integral b) => b -> a -> a
  sconcat (a :| as) = go a as
    where
      go b (c : cs) = b <> go c cs
      go b [] = b
  stimes n x
    | n <= 0 = errorWithoutStackTrace "stimes: positive multiplier expected"
    | n == 1 = x
    | otherwise = x <> stimes (n - 1) x

class (Semigroup a) => Monoid a where
  mempty :: a
  mappend :: a -> a -> a
  mconcat :: [a] -> a
  mappend = (<>)
  mconcat = foldr mappend mempty

class Functor f where
  fmap :: (a -> b) -> f a -> f b
  (<$) :: a -> f b -> f a
  (<$) = fmap . const

class (Functor f) => Applicative f where
  pure :: a -> f a
  (<*>) :: f (a -> b) -> f a -> f b
  liftA2 :: (a -> b -> c) -> f a -> f b -> f c
  (*>) :: f a -> f b -> f b
  (<*) :: f a -> f b -> f a
  (<*>) = liftA2 id
  liftA2 f x = (<*>) (fmap f x)
  a1 *> a2 = (id <$ a1) <*> a2
  (<*) = liftA2 const

class (Applicative m) => Monad m where
  (>>=) :: m a -> (a -> m b) -> m b
  (>>) :: m a -> m b -> m b
  return :: a -> m a
  m >> k = m >>= \_ -> k
  return = pure

class (Monad m) => MonadFail m where
  fail :: String -> m a

class (Applicative f) => Alternative f where
  empty :: f a
  (<|>) :: f a -> f a -> f a
  some :: f a -> f [a]
  many :: f a -> f [a]
  some v = some_v
    where
      many_v = some_v <|> pure []
      some_v = liftA2 (:) v many_v
  many v = many_v
    where
      many_v = some_v <|> pure []
      some_v = liftA2 (:) v many_v

infixl 3 <|>

class (Alternative m, Monad m) => MonadPlus m where
  mzero :: m a
  mplus :: m a -> m a -> m a
  mzero = empty
  mplus = (<|>)

(<$>) :: (Functor f) => (a -> b) -> f a -> f b
(<$>) = fmap

($>) :: (Functor f) => f a -> b -> f b
($>) = flip (<$)

(<&>) :: (Functor f) => f a -> (a -> b) -> f b
as <&> f = fmap f as

infixl 1 <&>

void :: (Functor f) => f a -> f ()
void x = () <$ x

(<**>) :: (Applicative f) => f a -> f (a -> b) -> f b
(<**>) = liftA2 (\a f -> f a)

liftA :: (Applicative f) => (a -> b) -> f a -> f b
liftA f a = pure f <*> a

liftA3 :: (Applicative f) => (a -> b -> c -> d) -> f a -> f b -> f c -> f d
liftA3 f a b c = liftA2 f a b <*> c

(=<<) :: (Monad m) => (a -> m b) -> m a -> m b
f =<< x = x >>= f

(>=>) :: (Monad m) => (a -> m b) -> (b -> m c) -> a -> m c
f >=> g = \x -> f x >>= g

(<=<) :: (Monad m) => (b -> m c) -> (a -> m b) -> a -> m c
(<=<) = flip (>=>)

when, unless :: (Applicative f) => Bool -> f () -> f ()
when p s = if p then s else pure ()
unless p s = if p then pure () else s

liftM :: (Monad m) => (a -> r) -> m a -> m r
liftM f m = m >>= \x -> return (f x)

liftM2 :: (Monad m) => (a -> b -> r) -> m a -> m b -> m r
liftM2 f m n = m >>= \x -> n >>= \y -> return (f x y)

liftM3 :: (Monad m) => (a -> b -> c -> r) -> m a -> m b -> m c -> m r
liftM3 f m n o = m >>= \x -> n >>= \y -> o >>= \z -> return (f x y z)

ap :: (Monad m) => m (a -> b) -> m a -> m b
ap m n = m >>= \f -> n >>= \x -> return (f x)

join :: (Monad m) => m (m a) -> m a
join x = x >>= id

guard :: (Alternative f) => Bool -> f ()
guard True = pure ()
guard False = empty

forever :: (Applicative f) => f a -> f b
forever a = let a' = a *> a' in a'

foldM :: (Foldable t, Monad m) => (b -> a -> m b) -> b -> t a -> m b
foldM f z0 xs = foldr c return xs z0
  where
    c x k z = f z x >>= k

foldM_ :: (Foldable t, Monad m) => (b -> a -> m b) -> b -> t a -> m ()
foldM_ f a xs = foldM f a xs >> return ()

replicateM :: (Applicative m) => Int -> m a -> m [a]
replicateM cnt f = loop cnt
  where
    loop n
      | n <= 0 = pure []
      | otherwise = liftA2 (:) f (loop (n - 1))

replicateM_ :: (Applicative m) => Int -> m a -> m ()
replicateM_ cnt f = loop cnt
  where
    loop n
      | n <= 0 = pure ()
      | otherwise = f *> loop (n - 1)

zipWithM :: (Applicative m) => (a -> b -> m c) -> [a] -> [b] -> m [c]
zipWithM f xs ys = sequenceA (zipWith f xs ys)

zipWithM_ :: (Applicative m) => (a -> b -> m c) -> [a] -> [b] -> m ()
zipWithM_ f xs ys = sequenceA_ (zipWith f xs ys)

filterM :: (Applicative m) => (a -> m Bool) -> [a] -> m [a]
filterM p = foldr (\x -> liftA2 (\flg -> if flg then (x :) else id) (p x)) (pure [])

mapAndUnzipM :: (Applicative m) => (a -> m (b, c)) -> [a] -> m ([b], [c])
mapAndUnzipM f xs = unzip <$> traverse f xs

mfilter :: (MonadPlus m) => (a -> Bool) -> m a -> m a
mfilter p ma = ma >>= \a -> if p a then return a else mzero

instance Semigroup [a] where
  (<>) = (++)

instance Monoid [a] where
  mempty = []
  mconcat xss = concat xss

instance Functor [] where
  fmap = map

instance Applicative [] where
  pure x = [x]
  fs <*> xs = [f x | f <- fs, x <- xs]
  liftA2 f xs ys = [f x y | x <- xs, y <- ys]
  xs *> ys = [y | _ <- xs, y <- ys]

instance Monad [] where
  xs >>= f = concatMap f xs
  (>>) = (*>)

instance MonadFail [] where
  fail _ = []

instance Alternative [] where
  empty = []
  (<|>) = (++)

instance MonadPlus []

instance (Semigroup a) => Semigroup (Maybe a) where
  Nothing <> b = b
  a <> Nothing = a
  Just a <> Just b = Just (a <> b)

instance (Semigroup a) => Monoid (Maybe a) where
  mempty = Nothing

instance Functor Maybe where
  fmap _ Nothing = Nothing
  fmap f (Just a) = Just (f a)

instance Applicative Maybe where
  pure = Just
  Just f <*> m = fmap f m
  Nothing <*> _ = Nothing
  liftA2 f (Just x) (Just y) = Just (f x y)
  liftA2 _ _ _ = Nothing
  Just _ *> m = m
  Nothing *> _ = Nothing

instance Monad Maybe where
  Just x >>= k = k x
  Nothing >>= _ = Nothing
  (>>) = (*>)

instance MonadFail Maybe where
  fail _ = Nothing

instance Alternative Maybe where
  empty = Nothing
  Nothing <|> r = r
  l <|> _ = l

instance MonadPlus Maybe

instance Semigroup (Either a b) where
  Left _ <> b = b
  a <> _ = a

instance Functor (Either e) where
  fmap _ (Left x) = Left x
  fmap f (Right y) = Right (f y)

instance Applicative (Either e) where
  pure = Right
  Left e <*> _ = Left e
  Right f <*> r = fmap f r

instance Monad (Either e) where
  Left l >>= _ = Left l
  Right r >>= k = k r

instance (Semigroup b) => Semigroup (a -> b) where
  f <> g = \x -> f x <> g x

instance (Monoid b) => Monoid (a -> b) where
  mempty = \_ -> mempty

instance Functor ((->) r) where
  fmap = (.)

instance Applicative ((->) r) where
  pure = const
  (<*>) f g x = f x (g x)
  liftA2 q f g x = q (f x) (g x)

instance Monad ((->) r) where
  f >>= k = \r -> k (f r) r

instance Semigroup () where
  _ <> _ = ()

instance Monoid () where
  mempty = ()

instance Semigroup Ordering where
  LT <> _ = LT
  EQ <> y = y
  GT <> _ = GT

instance Monoid Ordering where
  mempty = EQ

instance (Semigroup a, Semigroup b) => Semigroup (a, b) where
  (a, b) <> (a', b') = (a <> a', b <> b')

instance (Monoid a, Monoid b) => Monoid (a, b) where
  mempty = (mempty, mempty)

instance (Semigroup a, Semigroup b, Semigroup c) => Semigroup (a, b, c) where
  (a, b, c) <> (a', b', c') = (a <> a', b <> b', c <> c')

instance (Monoid a, Monoid b, Monoid c) => Monoid (a, b, c) where
  mempty = (mempty, mempty, mempty)

instance Functor ((,) a) where
  fmap f (x, y) = (x, f y)

instance (Monoid a) => Applicative ((,) a) where
  pure x = (mempty, x)
  (u, f) <*> (v, x) = (u <> v, f x)

instance (Monoid a) => Monad ((,) a) where
  (u, a) >>= k = case k a of (v, b) -> (u <> v, b)

instance Functor NonEmpty where
  fmap f (a :| as) = f a :| map f as

instance Foldable NonEmpty where
  foldr f z (a :| as) = f a (foldr f z as)

instance Semigroup (NonEmpty a) where
  (a :| as) <> (b :| bs) = a :| (as ++ b : bs)

deriving instance (Eq a) => Eq (NonEmpty a)

deriving instance (Ord a) => Ord (NonEmpty a)

deriving instance (Show a) => Show (NonEmpty a)

------------------------------------------------------------------------------
-- Foldable and Traversable

newtype Endo a = Endo {appEndo :: a -> a}

instance Semigroup (Endo a) where
  Endo f <> Endo g = Endo (f . g)

instance Monoid (Endo a) where
  mempty = Endo id

class Foldable t where
  fold :: (Monoid m) => t m -> m
  foldMap :: (Monoid m) => (a -> m) -> t a -> m
  foldr, foldr' :: (a -> b -> b) -> b -> t a -> b
  foldl, foldl' :: (b -> a -> b) -> b -> t a -> b
  foldr1, foldl1 :: (a -> a -> a) -> t a -> a
  toList :: t a -> [a]
  null :: t a -> Bool
  length :: t a -> Int
  elem :: (Eq a) => a -> t a -> Bool
  maximum, minimum :: (Ord a) => t a -> a
  sum, product :: (Num a) => t a -> a
  fold = foldMap id
  foldMap f = foldr (\x r -> f x <> r) mempty
  foldr f z t = appEndo (foldMap (\x -> Endo (f x)) t) z
  foldr' f z0 xs = foldl (\k x z -> k $! f x z) id xs z0
  foldl f z t = listFoldl f z (toList t)
  foldl' f z t = listFoldl' f z (toList t)
  foldr1 f t = listFoldr1 "foldr1" f (toList t)
  foldl1 f t = listFoldl1 "foldl1" f (toList t)
  toList t = foldr (:) [] t
  null = foldr (\_ _ -> False) True
  length t = foldl' (\c _ -> c + 1) 0 t
  elem x t = any (== x) t
  maximum t = listFoldl1 "maximum" max (toList t)
  minimum t = listFoldl1 "minimum" min (toList t)
  sum t = foldl' (+) 0 t
  product t = foldl' (*) 1 t
  foldMap' :: (Monoid m) => (a -> m) -> t a -> m
  foldMap' f = foldl' (\acc a -> acc <> f a) mempty

emptyListError :: String -> a
emptyListError fun = errorWithoutStackTrace ("Prelude." ++ fun ++ ": empty list")

listFoldr :: (a -> b -> b) -> b -> [a] -> b
listFoldr k z = go
  where
    go [] = z
    go (y : ys) = k y (go ys)

listFoldl :: (b -> a -> b) -> b -> [a] -> b
listFoldl f = go
  where
    go z [] = z
    go z (x : xs) = go (f z x) xs

listFoldl' :: (b -> a -> b) -> b -> [a] -> b
listFoldl' f = go
  where
    go !z [] = z
    go !z (x : xs) = go (f z x) xs

listFoldr1, listFoldl1 :: String -> (a -> a -> a) -> [a] -> a
listFoldr1 _ f (y : ys) = go y ys
  where
    go x [] = x
    go x (z : zs) = f x (go z zs)
listFoldr1 s _ [] = emptyListError s
listFoldl1 _ f (x : xs) = listFoldl f x xs
listFoldl1 s _ [] = emptyListError s

instance Foldable [] where
  foldMap f = go
    where
      go [] = mempty
      go (x : xs) = f x <> go xs
  foldr = listFoldr
  foldl = listFoldl
  foldl' = listFoldl'
  foldr1 = listFoldr1 "foldr1"
  foldl1 = listFoldl1 "foldl1"
  toList xs = xs
  null [] = True
  null _ = False
  length xs = go xs 0#
    where
      go [] n = I# n
      go (_ : ys) n = go ys (n +# 1#)
  elem x = go
    where
      go [] = False
      go (y : ys) = x == y || go ys
  maximum [] = emptyListError "maximum"
  maximum (x : xs) = listFoldl' max x xs
  minimum [] = emptyListError "minimum"
  minimum (x : xs) = listFoldl' min x xs
  sum = listFoldl' (+) 0
  product = listFoldl' (*) 1

instance Foldable Maybe where
  foldr _ z Nothing = z
  foldr f z (Just x) = f x z
  foldMap f m = case m of Nothing -> mempty; Just x -> f x

instance Foldable (Either a) where
  foldr _ z (Left _) = z
  foldr f z (Right y) = f y z

instance Foldable ((,) a) where
  foldr f z (_, y) = f y z

class (Functor t, Foldable t) => Traversable t where
  traverse :: (Applicative f) => (a -> f b) -> t a -> f (t b)
  sequenceA :: (Applicative f) => t (f a) -> f (t a)
  mapM :: (Monad m) => (a -> m b) -> t a -> m (t b)
  sequence :: (Monad m) => t (m a) -> m (t a)
  traverse f t = sequenceA (fmap f t)
  sequenceA t = traverse id t
  mapM = traverse
  sequence = sequenceA

instance Traversable [] where
  traverse f = go
    where
      go [] = pure []
      go (x : xs) = liftA2 (:) (f x) (go xs)

instance Traversable Maybe where
  traverse _ Nothing = pure Nothing
  traverse f (Just x) = Just <$> f x

instance Traversable (Either a) where
  traverse _ (Left x) = pure (Left x)
  traverse f (Right y) = Right <$> f y

instance Traversable ((,) a) where
  traverse f (x, y) = (,) x <$> f y

instance Applicative NonEmpty where
  pure a = a :| []
  (<*>) = ap

instance Monad NonEmpty where
  (a :| as) >>= f = case f a of b :| bs -> b :| (bs ++ (as >>= \x -> case f x of c :| cs -> c : cs))

deriving instance (Read a) => Read (NonEmpty a)

instance Traversable NonEmpty where
  traverse f (a :| as) = liftA2 (:|) (f a) (traverse f as)

forM :: (Traversable t, Monad m) => t a -> (a -> m b) -> m (t b)
forM = flip mapM

for :: (Traversable t, Applicative f) => t a -> (a -> f b) -> f (t b)
for = flip traverse

traverse_ :: (Foldable t, Applicative f) => (a -> f b) -> t a -> f ()
traverse_ f = foldr (\x k -> f x *> k) (pure ())

for_ :: (Foldable t, Applicative f) => t a -> (a -> f b) -> f ()
for_ = flip traverse_

mapM_ :: (Foldable t, Monad m) => (a -> m b) -> t a -> m ()
mapM_ f = foldr (\x k -> f x >> k) (return ())

forM_ :: (Foldable t, Monad m) => t a -> (a -> m b) -> m ()
forM_ = flip mapM_

sequenceA_ :: (Foldable t, Applicative f) => t (f a) -> f ()
sequenceA_ = foldr (\m k -> m *> k) (pure ())

sequence_ :: (Foldable t, Monad m) => t (m a) -> m ()
sequence_ = foldr (\m k -> m >> k) (return ())

asum :: (Foldable t, Alternative f) => t (f a) -> f a
asum = foldr (<|>) empty

msum :: (Foldable t, MonadPlus m) => t (m a) -> m a
msum = asum

concatMap :: (Foldable t) => (a -> [b]) -> t a -> [b]
concatMap f xs = foldr (\x b -> f x ++ b) [] xs

concat :: (Foldable t) => t [a] -> [a]
concat xs = foldr (++) [] xs

and, or :: (Foldable t) => t Bool -> Bool
and = foldr (&&) True
or = foldr (||) False

any, all :: (Foldable t) => (a -> Bool) -> t a -> Bool
any p = foldr (\x r -> p x || r) False
all p = foldr (\x r -> p x && r) True

notElem :: (Foldable t, Eq a) => a -> t a -> Bool
notElem x t = not (elem x t)

find :: (Foldable t) => (a -> Bool) -> t a -> Maybe a
find p = foldr (\x r -> if p x then Just x else r) Nothing

maximumBy, minimumBy :: (Foldable t) => (a -> a -> Ordering) -> t a -> a
maximumBy cmp t = listFoldl1 "maximumBy" (\x y -> case cmp x y of GT -> x; _ -> y) (toList t)
minimumBy cmp t = listFoldl1 "minimumBy" (\x y -> case cmp x y of GT -> y; _ -> x) (toList t)

------------------------------------------------------------------------------
-- Lists

map :: (a -> b) -> [a] -> [b]
map f = go
  where
    go [] = []
    go (x : xs) = f x : go xs

(++) :: [a] -> [a] -> [a]
[] ++ ys = ys
(x : xs) ++ ys = x : (xs ++ ys)

filter :: (a -> Bool) -> [a] -> [a]
filter p = go
  where
    go [] = []
    go (x : xs) = if p x then x : go xs else go xs

head :: [a] -> a
head (x : _) = x
head [] = emptyListError "head"

last :: [a] -> a
last [x] = x
last (_ : xs) = last xs
last [] = emptyListError "last"

tail :: [a] -> [a]
tail (_ : xs) = xs
tail [] = emptyListError "tail"

init :: [a] -> [a]
init [] = emptyListError "init"
init (x : xs) = go x xs
  where
    go _ [] = []
    go y (z : zs) = y : go z zs

uncons :: [a] -> Maybe (a, [a])
uncons [] = Nothing
uncons (x : xs) = Just (x, xs)

(!!) :: [a] -> Int -> a
xs !! n
  | n < 0 = errorWithoutStackTrace "Prelude.!!: negative index"
  | otherwise = go xs n
  where
    go [] _ = errorWithoutStackTrace "Prelude.!!: index too large"
    go (y : ys) i = if i == 0 then y else go ys (i - 1)

scanl :: (b -> a -> b) -> b -> [a] -> [b]
scanl f q ls = q : (case ls of [] -> []; x : xs -> scanl f (f q x) xs)

scanl' :: (b -> a -> b) -> b -> [a] -> [b]
scanl' f !q ls = q : (case ls of [] -> []; x : xs -> scanl' f (f q x) xs)

scanl1 :: (a -> a -> a) -> [a] -> [a]
scanl1 f (x : xs) = scanl f x xs
scanl1 _ [] = []

scanr :: (a -> b -> b) -> b -> [a] -> [b]
scanr _ q0 [] = [q0]
scanr f q0 (x : xs) = case scanr f q0 xs of
  qs@(q : _) -> f x q : qs
  [] -> []

scanr1 :: (a -> a -> a) -> [a] -> [a]
scanr1 _ [] = []
scanr1 _ [x] = [x]
scanr1 f (x : xs) = case scanr1 f xs of
  qs@(q : _) -> f x q : qs
  [] -> []

iterate :: (a -> a) -> a -> [a]
iterate f x = x : iterate f (f x)

repeat :: a -> [a]
repeat x = let xs = x : xs in xs

replicate :: Int -> a -> [a]
replicate n x = go n
  where
    go i = if i <= 0 then [] else x : go (i - 1)

cycle :: [a] -> [a]
cycle [] = emptyListError "cycle"
cycle xs = let xs' = xs ++ xs' in xs'

take, drop :: Int -> [a] -> [a]
take n xs
  | n <= 0 = []
  | otherwise = case xs of [] -> []; y : ys -> y : take (n - 1) ys
drop n xs
  | n <= 0 = xs
  | otherwise = case xs of [] -> []; _ : ys -> drop (n - 1) ys

splitAt :: Int -> [a] -> ([a], [a])
splitAt n ls
  | n <= 0 = ([], ls)
  | otherwise = case ls of
      [] -> ([], [])
      x : xs -> let (as, bs) = splitAt (n - 1) xs in (x : as, bs)

takeWhile, dropWhile :: (a -> Bool) -> [a] -> [a]
takeWhile _ [] = []
takeWhile p (x : xs) = if p x then x : takeWhile p xs else []
dropWhile _ [] = []
dropWhile p xs@(x : xs') = if p x then dropWhile p xs' else xs

span, break :: (a -> Bool) -> [a] -> ([a], [a])
span _ [] = ([], [])
span p xs@(x : xs')
  | p x = let (ys, zs) = span p xs' in (x : ys, zs)
  | otherwise = ([], xs)
break p = span (not . p)

reverse :: [a] -> [a]
reverse l = rev l []
  where
    rev [] a = a
    rev (x : xs) a = rev xs (x : a)

lookup :: (Eq a) => a -> [(a, b)] -> Maybe b
lookup _ [] = Nothing
lookup key ((x, y) : xys) = if key == x then Just y else lookup key xys

zip :: [a] -> [b] -> [(a, b)]
zip (a : as) (b : bs) = (a, b) : zip as bs
zip _ _ = []

zip3 :: [a] -> [b] -> [c] -> [(a, b, c)]
zip3 (a : as) (b : bs) (c : cs) = (a, b, c) : zip3 as bs cs
zip3 _ _ _ = []

zipWith :: (a -> b -> c) -> [a] -> [b] -> [c]
zipWith f = go
  where
    go (x : xs) (y : ys) = f x y : go xs ys
    go _ _ = []

zipWith3 :: (a -> b -> c -> d) -> [a] -> [b] -> [c] -> [d]
zipWith3 z (a : as) (b : bs) (c : cs) = z a b c : zipWith3 z as bs cs
zipWith3 _ _ _ _ = []

unzip :: [(a, b)] -> ([a], [b])
unzip = foldr (\(a, b) ~(as, bs) -> (a : as, b : bs)) ([], [])

unzip3 :: [(a, b, c)] -> ([a], [b], [c])
unzip3 = foldr (\(a, b, c) ~(as, bs, cs) -> (a : as, b : bs, c : cs)) ([], [], [])

lines :: String -> [String]
lines "" = []
lines s = case break (== '\n') s of
  (l, s') -> l : (case s' of [] -> []; _ : s'' -> lines s'')

unlines :: [String] -> String
unlines [] = []
unlines (l : ls) = l ++ '\n' : unlines ls

words :: String -> [String]
words s = case dropWhile isSpace s of
  "" -> []
  s' -> case break isSpace s' of (w, s'') -> w : words s''

unwords :: [String] -> String
unwords [] = ""
unwords [w] = w
unwords (w : ws) = w ++ ' ' : unwords ws

maybe :: b -> (a -> b) -> Maybe a -> b
maybe n _ Nothing = n
maybe _ f (Just x) = f x

either :: (a -> c) -> (b -> c) -> Either a b -> c
either f _ (Left x) = f x
either _ g (Right y) = g y

fst :: (a, b) -> a
fst (x, _) = x

snd :: (a, b) -> b
snd (_, y) = y

curry :: ((a, b) -> c) -> a -> b -> c
curry f x y = f (x, y)

uncurry :: (a -> b -> c) -> (a, b) -> c
uncurry f p = f (fst p) (snd p)

swap :: (a, b) -> (b, a)
swap (a, b) = (b, a)

------------------------------------------------------------------------------
-- Show

type ShowS = String -> String

class Show a where
  showsPrec :: Int -> a -> ShowS
  show :: a -> String
  showList :: [a] -> ShowS
  showsPrec _ x s = show x ++ s
  show x = showsPrec 0 x ""
  showList ls s = showList__ shows ls s

showList__ :: (a -> ShowS) -> [a] -> ShowS
showList__ _ [] s = "[]" ++ s
showList__ showx (x : xs) s = '[' : showx x (showl xs)
  where
    showl [] = ']' : s
    showl (y : ys) = ',' : showx y (showl ys)

shows :: (Show a) => a -> ShowS
shows = showsPrec 0

showChar :: Char -> ShowS
showChar = (:)

showString :: String -> ShowS
showString = (++)

showParen :: Bool -> ShowS -> ShowS
showParen b p = if b then showChar '(' . p . showChar ')' else p

deriving instance Show Bool

deriving instance Show Ordering

deriving instance (Show a) => Show (Maybe a)

deriving instance (Show a, Show b) => Show (Either a b)

instance Show () where
  showsPrec _ () = showString "()"

instance (Show a) => Show [a] where
  showsPrec _ = showList

instance Show Int where
  showsPrec p n@(I# i) r
    | n < 0 && p > 6 = '(' : itos i (')' : r)
    | otherwise = itos i r
  show (I# i) = itos i ""

itos :: Int# -> String -> String
itos n cs = case n <# 0# of
  0# -> digits n cs
  _ -> case n of
    -9223372036854775808# -> '-' : digits 922337203685477580# ('8' : cs)
    _ -> '-' : digits (negateInt# n) cs
  where
    digits x r = case x <# 10# of
      0# -> digits (quotInt# x 10#) (C# (chr# (remInt# x 10# +# 48#)) : r)
      _ -> C# (chr# (x +# 48#)) : r

instance Show Word where
  showsPrec p n = showsPrec p (toInteger n)

instance Show Integer where
  showsPrec p (IS i) r = showsPrec p (I# i) r
  showsPrec p n@(IB b) r
    | n < 0 && p > 6 = '(' : unpackBytes# (bigShow# b) ++ (')' : r)
    | otherwise = unpackBytes# (bigShow# b) ++ r

instance Show Char where
  showsPrec _ '\'' = showString "'\\''"
  showsPrec _ c = showChar '\'' . showLitChar c . showChar '\''
  showList cs = showChar '"' . showLitString cs . showChar '"'

showLitChar :: Char -> ShowS
showLitChar c s
  | c > '\DEL' = showChar '\\' (protectEsc isDigit (shows (ord c)) s)
  | c == '\DEL' = showString "\\DEL" s
  | c == '\\' = showString "\\\\" s
  | c >= ' ' = showChar c s
  | c == '\a' = showString "\\a" s
  | c == '\b' = showString "\\b" s
  | c == '\f' = showString "\\f" s
  | c == '\n' = showString "\\n" s
  | c == '\r' = showString "\\r" s
  | c == '\t' = showString "\\t" s
  | c == '\v' = showString "\\v" s
  | c == '\SO' = protectEsc (== 'H') (showString "\\SO") s
  | otherwise = showString ('\\' : (asciiTab !! ord c)) s

showLitString :: String -> ShowS
showLitString [] s = s
showLitString ('"' : cs) s = showString "\\\"" (showLitString cs s)
showLitString (c : cs) s = showLitChar c (showLitString cs s)

protectEsc :: (Char -> Bool) -> ShowS -> ShowS
protectEsc p f = f . cont
  where
    cont s@(c : _) | p c = "\\&" ++ s
    cont s = s

asciiTab :: [String]
asciiTab =
  [ "NUL",
    "SOH",
    "STX",
    "ETX",
    "EOT",
    "ENQ",
    "ACK",
    "BEL",
    "BS",
    "HT",
    "LF",
    "VT",
    "FF",
    "CR",
    "SO",
    "SI",
    "DLE",
    "DC1",
    "DC2",
    "DC3",
    "DC4",
    "NAK",
    "SYN",
    "ETB",
    "CAN",
    "EM",
    "SUB",
    "ESC",
    "FS",
    "GS",
    "RS",
    "US",
    "SP"
  ]

showTuple :: [ShowS] -> ShowS
showTuple ss = showChar '(' . foldr1 (\s r -> s . showChar ',' . r) ss . showChar ')'

instance (Show a, Show b) => Show (a, b) where
  showsPrec _ (a, b) = showTuple [shows a, shows b]

instance (Show a, Show b, Show c) => Show (a, b, c) where
  showsPrec _ (a, b, c) = showTuple [shows a, shows b, shows c]

instance (Show a, Show b, Show c, Show d) => Show (a, b, c, d) where
  showsPrec _ (a, b, c, d) = showTuple [shows a, shows b, shows c, shows d]

instance (Show a, Show b, Show c, Show d, Show e) => Show (a, b, c, d, e) where
  showsPrec _ (a, b, c, d, e) = showTuple [shows a, shows b, shows c, shows d, shows e]

instance (Show a, Show b, Show c, Show d, Show e, Show f) => Show (a, b, c, d, e, f) where
  showsPrec _ (a, b, c, d, e, f) = showTuple [shows a, shows b, shows c, shows d, shows e, shows f]

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g) => Show (a, b, c, d, e, f, g) where
  showsPrec _ (a, b, c, d, e, f, g) =
    showTuple [shows a, shows b, shows c, shows d, shows e, shows f, shows g]

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h) => Show (a, b, c, d, e, f, g, h) where
  showsPrec _ (a, b, c, d, e, f, g, h) =
    showTuple [shows a, shows b, shows c, shows d, shows e, shows f, shows g, shows h]

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i) => Show (a, b, c, d, e, f, g, h, i) where
  showsPrec _ (a, b, c, d, e, f, g, h, i) =
    showTuple [shows a, shows b, shows c, shows d, shows e, shows f, shows g, shows h, shows i]

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j) => Show (a, b, c, d, e, f, g, h, i, j) where
  showsPrec _ (a, b, c, d, e, f, g, h, i, j) =
    showTuple [shows a, shows b, shows c, shows d, shows e, shows f, shows g, shows h, shows i, shows j]

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j, Show k) => Show (a, b, c, d, e, f, g, h, i, j, k) where
  showsPrec _ (a, b, c, d, e, f, g, h, i, j, k) =
    showTuple [shows a, shows b, shows c, shows d, shows e, shows f, shows g, shows h, shows i, shows j, shows k]

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j, Show k, Show l) => Show (a, b, c, d, e, f, g, h, i, j, k, l) where
  showsPrec _ (a, b, c, d, e, f, g, h, i, j, k, l) =
    showTuple [shows a, shows b, shows c, shows d, shows e, shows f, shows g, shows h, shows i, shows j, shows k, shows l]

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j, Show k, Show l, Show m) => Show (a, b, c, d, e, f, g, h, i, j, k, l, m) where
  showsPrec _ (a, b, c, d, e, f, g, h, i, j, k, l, m) =
    showTuple [shows a, shows b, shows c, shows d, shows e, shows f, shows g, shows h, shows i, shows j, shows k, shows l, shows m]

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j, Show k, Show l, Show m, Show n) => Show (a, b, c, d, e, f, g, h, i, j, k, l, m, n) where
  showsPrec _ (a, b, c, d, e, f, g, h, i, j, k, l, m, n) =
    showTuple [shows a, shows b, shows c, shows d, shows e, shows f, shows g, shows h, shows i, shows j, shows k, shows l, shows m, shows n]

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j, Show k, Show l, Show m, Show n, Show o) => Show (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) where
  showsPrec _ (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) =
    showTuple [shows a, shows b, shows c, shows d, shows e, shows f, shows g, shows h, shows i, shows j, shows k, shows l, shows m, shows n, shows o]

-- Floating point output

data FFFormat = FFExponent | FFFixed | FFGeneric

class (RealFloat a) => FloatDigits a where
  -- | Shortest digits d1..dn and e with value 0.d1..dn * 10^e, for positive input.
  shortestDigits :: a -> ([Int], Int)

instance FloatDigits Double where
  shortestDigits (D# x) = (map digitToInt (unpackBytes# (doubleDigits# x)), I# (doubleExp# x))

instance FloatDigits Float where
  shortestDigits (F# x) = case float2Double# x of
    d -> (map digitToInt (unpackBytes# (floatDigits# d)), I# (floatExp# d))

instance Show Double where
  showsPrec p x = showSignedFloat (formatRealFloat FFGeneric Nothing) p x

instance Show Float where
  showsPrec p x = showSignedFloat (formatRealFloat FFGeneric Nothing) p x

showSignedFloat :: (RealFloat a) => (a -> String) -> Int -> a -> ShowS
showSignedFloat showPos p x
  | x < 0 || isNegativeZero x = showParen (p > 6) (showChar '-' . showString (showPos (negate x)))
  | otherwise = showString (showPos x)

formatRealFloat :: (FloatDigits a) => FFFormat -> Maybe Int -> a -> String
formatRealFloat fmt decs x
  | isNaN x = "NaN"
  | isInfinite x = if x < 0 then "-Infinity" else "Infinity"
  | x < 0 || isNegativeZero x = '-' : formatDigits fmt decs (digitsOf (negate x))
  | otherwise = formatDigits fmt decs (digitsOf x)
  where
    digitsOf v = if v == 0 then ([0], 0) else shortestDigits v

formatDigits :: FFFormat -> Maybe Int -> ([Int], Int) -> String
formatDigits fmt decs (is, e) = case fmt of
  FFGeneric -> formatDigits (if e < 0 || e > 7 then FFExponent else FFFixed) decs (is, e)
  FFExponent -> case decs of
    Nothing ->
      let show_e' = show (e - 1)
       in case map intToDigit is of
            "0" -> "0.0e0"
            [d] -> d : ".0e" ++ show_e'
            (d : ds') -> d : '.' : ds' ++ "e" ++ show_e'
            [] -> errorWithoutStackTrace "formatRealFloat/doFmt/FFExponent: []"
    Just d | d <= 0 -> case is of
      [0] -> "0e0"
      _ ->
        let (ei, is') = roundTo 1 is
            n : _ = map intToDigit (if ei > 0 then init is' else is')
         in n : 'e' : show (e - 1 + ei)
    Just dec ->
      let dec' = max dec 1
       in case is of
            [0] -> '0' : '.' : take dec' (repeat '0') ++ "e0"
            _ ->
              let (ei, is') = roundTo (dec' + 1) is
                  (d : ds') = map intToDigit (if ei > 0 then init is' else is')
               in d : '.' : ds' ++ 'e' : show (e - 1 + ei)
  FFFixed ->
    let mk0 ls = case ls of "" -> "0"; _ -> ls
     in case decs of
          Nothing
            | e <= 0 -> "0." ++ replicate (negate e) '0' ++ concatMap show is
            | otherwise ->
                let f 0 s rs = mk0 (reverse s) ++ '.' : mk0 rs
                    f n s "" = f (n - 1) ('0' : s) ""
                    f n s (r : rs) = f (n - 1) (r : s) rs
                 in f e "" (map intToDigit is)
          Just dec ->
            let dec' = max dec 0
             in if e >= 0
                  then
                    let (ei, is') = roundTo (dec' + e) is
                        (ls, rs) = splitAt (e + ei) (map intToDigit is')
                     in mk0 ls ++ (if null rs then "" else '.' : rs)
                  else
                    let (ei, is') = roundTo dec' (replicate (negate e) 0 ++ is)
                        d : ds' = map intToDigit (if ei > 0 then is' else 0 : is')
                     in d : (if null ds' then "" else '.' : ds')

roundTo :: Int -> [Int] -> (Int, [Int])
roundTo d is = case f d True is of
  x@(0, _) -> x
  (1, xs) -> (1, 1 : xs)
  _ -> errorWithoutStackTrace "roundTo: bad Value"
  where
    f n _ [] = (0, replicate n 0)
    f 0 e (x : xs)
      | x == 5 && e && all (== 0) xs = (0, [])
      | otherwise = (if x >= 5 then 1 else 0, [])
    f n _ (i : xs) =
      let (c, is') = f (n - 1) (even i) xs
          i' = c + i
       in if i' == 10 then (1, 0 : is') else (0, i' : is')

------------------------------------------------------------------------------
-- Read

type ReadS a = String -> [(a, String)]

class Read a where
  {-# MINIMAL readsPrec | readPrec #-}
  readsPrec :: Int -> ReadS a
  readList :: ReadS [a]
  readPrec :: ReadPrec a
  readListPrec :: ReadPrec [a]
  readsPrec = readPrec_to_S readPrec
  readList = readListByLex
  readPrec = readS_to_Prec readsPrec
  readListPrec = readS_to_Prec (\_ -> readList)

-- | A parser that tries all alternatives side by side.
data P a
  = Get (Char -> P a)
  | Look (String -> P a)
  | Fail
  | Result a (P a)
  | Final [(a, String)]

instance Functor P where fmap = liftM

instance Applicative P where
  pure x = Result x Fail
  (<*>) = ap

instance Monad P where
  Get f >>= k = Get (\c -> f c >>= k)
  Look f >>= k = Look (\s -> f s >>= k)
  Fail >>= _ = Fail
  Result x p >>= k = k x <|> (p >>= k)
  Final rs >>= k = final [r | (x, s) <- rs, r <- runP (k x) s]

instance MonadFail P where fail _ = Fail

instance Alternative P where
  empty = Fail
  Get f <|> Get g = Get (\c -> f c <|> g c)
  Result x p <|> q = Result x (p <|> q)
  p <|> Result x q = Result x (p <|> q)
  Fail <|> p = p
  p <|> Fail = p
  Final r <|> Final t = Final (r ++ t)
  Final r <|> Look f = Look (\s -> Final (r ++ runP (f s) s))
  Final r <|> p = Look (\s -> Final (r ++ runP p s))
  Look f <|> Final r = Look (\s -> Final (runP (f s) s ++ r))
  p <|> Final r = Look (\s -> Final (runP p s ++ r))
  Look f <|> Look g = Look (\s -> f s <|> g s)
  Look f <|> p = Look (\s -> f s <|> p)
  p <|> Look f = Look (\s -> p <|> f s)

final :: [(a, String)] -> P a
final [] = Fail
final rs = Final rs

runP :: P a -> ReadS a
runP (Get f) (c : s) = runP (f c) s
runP (Look f) s = runP (f s) s
runP (Result x p) s = (x, s) : runP p s
runP (Final rs) _ = rs
runP _ _ = []

newtype ReadP a = R (forall b. (a -> P b) -> P b)

unR :: ReadP a -> (a -> P b) -> P b
unR (R f) = f

instance Functor ReadP where fmap h (R f) = R (\k -> f (\x -> k (h x)))

instance Applicative ReadP where
  pure x = R (\k -> k x)
  (<*>) = ap

instance Monad ReadP where R m >>= f = R (\k -> m (\a -> unR (f a) k))

instance MonadFail ReadP where fail _ = R (\_ -> Fail)

instance Alternative ReadP where
  empty = R (\_ -> Fail)
  R f <|> R g = R (\k -> f k <|> g k)

instance MonadPlus ReadP

readP_to_S :: ReadP a -> ReadS a
readP_to_S (R f) = runP (f (\x -> Result x Fail))

readS_to_P :: ReadS a -> ReadP a
readS_to_P r = R (\k -> Look (\s -> final [bs | (a, t) <- r s, bs <- runP (k a) t]))

-- | A parser that knows the precedence around it.
newtype ReadPrec a = ReadPrec (Int -> ReadP a)

instance Functor ReadPrec where fmap h (ReadPrec f) = ReadPrec (\n -> fmap h (f n))

instance Applicative ReadPrec where
  pure x = ReadPrec (\_ -> pure x)
  (<*>) = ap

instance Monad ReadPrec where ReadPrec f >>= k = ReadPrec (\n -> f n >>= \a -> readPrec_to_P (k a) n)

instance MonadFail ReadPrec where fail s = ReadPrec (\_ -> fail s)

instance Alternative ReadPrec where
  empty = ReadPrec (\_ -> empty)
  ReadPrec f <|> ReadPrec g = ReadPrec (\n -> f n <|> g n)

instance MonadPlus ReadPrec

readPrec_to_P :: ReadPrec a -> Int -> ReadP a
readPrec_to_P (ReadPrec f) = f

readPrec_to_S :: ReadPrec a -> Int -> ReadS a
readPrec_to_S (ReadPrec f) n = readP_to_S (f n)

readS_to_Prec :: (Int -> ReadS a) -> ReadPrec a
readS_to_Prec f = ReadPrec (\n -> readS_to_P (f n))

readListByLex :: (Read a) => ReadS [a]
readListByLex = readParen False (\r -> [pr | ("[", s) <- lex r, pr <- readl s])
  where
    readl s = [([], t) | ("]", t) <- lex s] ++ [(x : xs, u) | (x, t) <- reads s, (xs, u) <- readl' t]
    readl' s = [([], t) | ("]", t) <- lex s] ++ [(x : xs, v) | (",", t) <- lex s, (x, u) <- reads t, (xs, v) <- readl' u]

reads :: (Read a) => ReadS a
reads = readsPrec 0

readEither :: (Read a) => String -> Either String a
readEither s = case [x | (x, t) <- reads s, ("", "") <- lex t] of
  [x] -> Right x
  [] -> Left "Prelude.read: no parse"
  _ -> Left "Prelude.read: ambiguous parse"

readMaybe :: (Read a) => String -> Maybe a
readMaybe s = case readEither s of
  Left _ -> Nothing
  Right a -> Just a

read :: (Read a) => String -> a
read s = either errorWithoutStackTrace id (readEither s)

readParen :: Bool -> ReadS a -> ReadS a
readParen b g = if b then mandatory else optional
  where
    optional r = g r ++ mandatory r
    mandatory r = [(x, u) | ("(", s) <- lex r, (x, t) <- optional s, (")", u) <- lex t]

lex :: ReadS String
lex "" = [("", "")]
lex (c : s)
  | isSpace c = lex (dropWhile isSpace s)
  | c == '\'' = [('\'' : ch ++ "'", t) | (ch, '\'' : t) <- lexLitChar s, ch /= "'"]
  | c == '"' = lexString s
  | isSingle c = [([c], s)]
  | isSym c = [(c : sym, t) | (sym, t) <- [span isSym s]]
  | isAlpha c || c == '_' = [(c : nam, t) | (nam, t) <- [span isIdChar s]]
  | c == '0', (x : ds@(d : _)) <- s, x `elem` "xX", isHexDigit d = [(c : x : hs, t) | (hs, t) <- [span isHexDigit ds]]
  | c == '0', (x : ds@(d : _)) <- s, x `elem` "oO", isOctDigit d = [(c : x : hs, t) | (hs, t) <- [span isOctDigit ds]]
  | isDigit c = [(c : ds ++ fe, t) | (ds, s') <- [span isDigit s], (fe, t) <- lexFracExp s']
  | otherwise = []
  where
    isSingle x = x `elem` ",;()[]{}`"
    isSym x = x `elem` "!@#$%&*+./<=>?\\^|:-~"
    isIdChar x = isAlphaNum x || x == '_' || x == '\''
    lexFracExp ('.' : d : cs) | isDigit d = [('.' : ds ++ e, u) | (ds, t) <- [span isDigit (d : cs)], (e, u) <- lexExp t]
    lexFracExp r = lexExp r
    lexExp (e : r) | e == 'e' || e == 'E' =
      case r of
        (sg : d : _) | sg == '+' || sg == '-', isDigit d -> [(e : sg : ds, u) | (ds, u) <- [span isDigit (tail r)]]
        (d : _) | isDigit d -> [(e : ds, t) | (ds, t) <- [span isDigit r]]
        _ -> [("", e : r)]
    lexExp r = [("", r)]
    lexString r = [('"' : str, t) | (str, t) <- lexStrItems r]
    lexStrItems ('"' : r) = [("\"", r)]
    lexStrItems ('\\' : '&' : r) = [('\\' : '&' : str, t) | (str, t) <- lexStrItems r]
    lexStrItems ('\\' : x : r)
      | isSpace x =
          [(str, u) | '\\' : t <- [dropWhile isSpace r], (str, u) <- lexStrItems t]
    lexStrItems r = [(ch ++ str, u) | (ch, t) <- lexLitChar r, (str, u) <- lexStrItems t]

lexLitChar :: ReadS String
lexLitChar "" = []
lexLitChar ('\\' : s) = [('\\' : esc, t) | (esc, t) <- lexEsc s]
  where
    lexEsc (c : r) | c `elem` "abfnrtv\\\"'" = [([c], r)]
    lexEsc ('^' : c : r) | c >= '@' && c <= '_' = [(['^', c], r)]
    lexEsc r@(d : _) | isDigit d = [span isDigit r]
    lexEsc ('o' : r@(d : _)) | isOctDigit d = [('o' : ds, t) | (ds, t) <- [span isOctDigit r]]
    lexEsc ('x' : r@(d : _)) | isHexDigit d = [('x' : ds, t) | (ds, t) <- [span isHexDigit r]]
    lexEsc r@(c : _) | isUpper c = case [(mne, drop (length mne) r) | mne <- "DEL" : asciiTab, mne == take (length mne) r] of
      [] -> []
      ps -> [longest ps]
    lexEsc _ = []
    longest = foldr1 (\a b -> if length (fst a) >= length (fst b) then a else b)
lexLitChar (c : s) = [([c], s)]

readLitChar :: ReadS Char
readLitChar r = [(unesc ch, t) | (ch, t) <- lexLitChar r]

unesc :: String -> Char
unesc ('\\' : e) = case e of
  "a" -> '\a'
  "b" -> '\b'
  "f" -> '\f'
  "n" -> '\n'
  "r" -> '\r'
  "t" -> '\t'
  "v" -> '\v'
  "\\" -> '\\'
  "\"" -> '"'
  "'" -> '\''
  ('^' : c : _) -> chr (ord c - 64)
  ('o' : ds) -> chr (readBase 8 ds)
  ('x' : ds) -> chr (readBase 16 ds)
  "DEL" -> '\DEL'
  (d : _) | isDigit d -> chr (readBase 10 e)
  _ -> chr (length (takeWhile (/= e) asciiTab))
unesc s = head s

readBase :: (Num a) => a -> String -> a
readBase b = foldl' (\n d -> n * b + fromInteger (toInteger (digitToInt d))) 0

-- | Like GHC, takes a negative number without parentheses at any precedence.
readIntegral :: (Num a) => Int -> ReadS a
readIntegral _ r0 = readParen False pos r0 ++ readParen False neg r0
  where
    pos r = [(fromInteger (number s), t) | (s@(c : _), t) <- lex r, isDigit c, all isIntChar s]
    neg r = [(fromInteger (negate (number s)), t) | ("-", u) <- lex r, (s@(c : _), t) <- lex u, isDigit c, all isIntChar s]
    isIntChar c = isHexDigit c || c `elem` "xXoO"
    number ('0' : x : ds)
      | x `elem` "xX" = readBase 16 ds
      | x `elem` "oO" = readBase 8 ds
    number ds = readBase 10 ds

readFloating :: (RealFloat a) => (String -> a) -> Int -> ReadS a
readFloating conv _ r0 = readParen False pos r0 ++ readParen False neg r0
  where
    neg r = [(negate x, t) | ("-", u) <- lex r, (x, t) <- pos u]
    pos r =
      [(conv s, t) | (s@(c : _), t) <- lex r, isDigit c]
        ++ [(0 / 0, t) | ("NaN", t) <- lex r]
        ++ [(1 / 0, t) | ("Infinity", t) <- lex r]

stringToDouble :: String -> Double
stringToDouble s = case s of
  ('0' : x : ds)
    | x `elem` "xX" -> integerToDouble (readBase 16 ds)
    | x `elem` "oO" -> integerToDouble (readBase 8 ds)
  _ -> unsafePerformIO (withBytes s >>= \(Bytes a) -> case readDouble# a of d -> return (D# d))

instance Read Int where readsPrec = readIntegral

instance Read Integer where readsPrec = readIntegral

instance Read Word where readsPrec = readIntegral

instance Read Double where readsPrec = readFloating stringToDouble

instance Read Float where readsPrec = readFloating (\s -> double2Float (stringToDouble s))

instance Read Char where
  readsPrec _ = readParen False (\r -> [(unesc c, t) | ('\'' : s, t) <- lex r, (c, "'") <- lexLitChar s])
  readList r0 = readParen False (\r -> [(chars s, t) | ('"' : s, t) <- lex r]) r0 ++ readListByLex r0
    where
      chars "\"" = []
      chars ('\\' : '&' : s) = chars s
      chars s = case lexLitChar s of
        (c, t) : _ -> unesc c : chars t
        [] -> []

instance (Read a) => Read [a] where readsPrec _ = readList

instance Read () where
  readsPrec _ = readParen False (\r -> [((), t) | ("(", s) <- lex r, (")", t) <- lex s])

instance (Read a, Read b) => Read (a, b) where
  readsPrec _ =
    readParen
      False
      ( \r ->
          [((a, b), w) | ("(", s) <- lex r, (a, t) <- reads s, (",", u) <- lex t, (b, v) <- reads u, (")", w) <- lex v]
      )

instance (Read a, Read b, Read c) => Read (a, b, c) where
  readsPrec _ =
    readParen
      False
      ( \r ->
          [ ((a, b, c), y)
          | ("(", s) <- lex r,
            (a, t) <- reads s,
            (",", u) <- lex t,
            (b, v) <- reads u,
            (",", w) <- lex v,
            (c, x) <- reads w,
            (")", y) <- lex x
          ]
      )

deriving instance Read Bool

deriving instance Read Ordering

deriving instance (Read a) => Read (Maybe a)

deriving instance (Read a, Read b) => Read (Either a b)

instance (Integral a, Read a) => Read (Ratio a) where
  readsPrec p =
    readParen
      (p > 7)
      ( \r ->
          [(x % y, u) | (x, s) <- readsPrec 8 r, ("%", t) <- lex s, (y, u) <- readsPrec 8 t]
      )

------------------------------------------------------------------------------
-- IO

newtype IO a = IO (World# -> Ret# a)

unIO :: IO a -> World# -> Ret# a
unIO (IO m) = m

instance Functor IO where
  fmap f (IO m) = IO (\w -> case m w of Ret# a -> Ret# (f a))

instance Applicative IO where
  pure a = IO (\_ -> Ret# a)
  IO m <*> IO n = IO (\w -> case m w of Ret# f -> case n w of Ret# a -> Ret# (f a))
  liftA2 f (IO m) (IO n) = IO (\w -> case m w of Ret# a -> case n w of Ret# b -> Ret# (f a b))
  IO m *> IO n = IO (\w -> case m w of Ret# _ -> n w)
  IO m <* IO n = IO (\w -> case m w of Ret# a -> case n w of Ret# _ -> Ret# a)

instance Monad IO where
  IO m >>= k = IO (\w -> case m w of Ret# a -> unIO (k a) w)
  IO m >> IO n = IO (\w -> case m w of Ret# _ -> n w)

instance MonadFail IO where
  fail s = ioError (userError s)

instance (Semigroup a) => Semigroup (IO a) where
  (<>) = liftA2 (<>)

instance (Monoid a) => Monoid (IO a) where
  mempty = pure mempty

instance Alternative IO where
  empty = ioError (userError "mzero")
  m <|> n = m `catchIOError` \_ -> n

instance MonadPlus IO

unsafePerformIO :: IO a -> a
unsafePerformIO (IO m) = case m world# of Ret# a -> a

unsafeInterleaveIO :: IO a -> IO a
unsafeInterleaveIO m = IO (\_ -> Ret# (unsafePerformIO m))

-- | The type of the state of `IO`, when it is told from the states of `ST`.
data RealWorld

newtype IORef a = IORef (STRef RealWorld a)

instance Eq (IORef a) where
  IORef (STRef a) == IORef (STRef b) = isTrue# (sameMutVar# a b)

newIORef :: a -> IO (IORef a)
newIORef x = IO (\w -> case newMutVar# x w of Ret# r -> Ret# (IORef (STRef r)))

readIORef :: IORef a -> IO a
readIORef (IORef (STRef r)) = IO (\w -> readMutVar# r w)

writeIORef :: IORef a -> a -> IO ()
writeIORef (IORef (STRef r)) x = IO (\w -> writeMutVar# r x w)

modifyIORef, modifyIORef' :: IORef a -> (a -> a) -> IO ()
modifyIORef r f = readIORef r >>= \x -> writeIORef r (f x)
modifyIORef' r f = readIORef r >>= \x -> let x' = f x in x' `seq` writeIORef r x'

atomicModifyIORef, atomicModifyIORef' :: IORef a -> (a -> (a, b)) -> IO b
atomicModifyIORef (IORef (STRef r)) f =
  IO
    ( \w -> case hold# 1# w of
        Ret# _ -> case readMutVar# r w of
          Ret# x ->
            let p = f x
             in case writeMutVar# r (fst p) w of
                  Ret# _ -> case hold# 0# w of Ret# _ -> Ret# (snd p)
    )
atomicModifyIORef' r f = atomicModifyIORef r (\x -> case f x of v@(a, _) -> a `seq` v) >>= \b -> b `seq` return b

atomicWriteIORef :: IORef a -> a -> IO ()
atomicWriteIORef = writeIORef

utf8 :: Char -> [Int]
utf8 c
  | n < 0x80 = [n]
  | n < 0x800 = [0xc0 + n `quot` 64, low n]
  | n < 0x10000 = [0xe0 + n `quot` 4096, low (n `quot` 64), low n]
  | otherwise = [0xf0 + n `quot` 262144, low (n `quot` 4096), low (n `quot` 64), low n]
  where
    n = ord c
    low x = 0x80 + x `rem` 64

-- Exceptions

data Proxy t = Proxy deriving (Bounded, Read)

instance Eq (Proxy t) where _ == _ = True

instance Ord (Proxy t) where compare _ _ = EQ

instance Show (Proxy t) where showsPrec _ _ = showString "Proxy"

instance Enum (Proxy t) where
  toEnum n = if n == 0 then Proxy else errorWithoutStackTrace "Proxy.toEnum: 0 expected"
  fromEnum _ = 0
  enumFrom _ = [Proxy]
  enumFromTo _ _ = [Proxy]
  enumFromThen _ _ = let r = Proxy : r in r
  enumFromThenTo _ _ _ = let r = Proxy : r in r

instance Semigroup (Proxy t) where _ <> _ = Proxy

instance Monoid (Proxy t) where mempty = Proxy

instance Functor Proxy where fmap _ _ = Proxy

instance Applicative Proxy where pure _ = Proxy; _ <*> _ = Proxy

instance Monad Proxy where _ >>= _ = Proxy

instance Alternative Proxy where empty = Proxy; _ <|> _ = Proxy

instance MonadPlus Proxy

instance Foldable Proxy where foldr _ z _ = z

instance Traversable Proxy where traverse _ _ = pure Proxy

instance Ix (Proxy t) where
  range _ = [Proxy]
  unsafeIndex _ _ = 0
  index _ _ = 0
  inRange _ _ = True

-- | Instances come from the compiler.
class Typeable a where
  typeRep# :: Proxy a -> TypeRep

type TypeRep = SomeTypeRep

data SomeTypeRep = MkRep String [TypeRep]

instance Eq SomeTypeRep where
  MkRep a as == MkRep b bs = eqString a b && as == bs

instance Ord SomeTypeRep where
  compare (MkRep a as) (MkRep b bs) = compare (a, as) (b, bs)

mkTrCon# :: Addr# -> [TypeRep] -> TypeRep
mkTrCon# s = MkRep (unpackCStringUtf8# s)

mkTrApp# :: TypeRep -> TypeRep -> TypeRep
mkTrApp# (MkRep n as) a = MkRep n (as ++ [a])

-- | `withDict @c @m` gives a dictionary of a class `c` with one method, of type
-- `m`. Instances come from the compiler.
class WithDict cls meth where withDict :: forall r. meth -> ((cls) => r) -> r

-- Literals in types. The compiler computes the families without equations and
-- makes the instances for literals.

newtype Natural = Natural Integer deriving (Eq, Ord, Ix)

data Symbol

newtype SNat n = UnsafeSNat Natural

newtype SSymbol s = UnsafeSSymbol String

newtype SChar c = UnsafeSChar Char

class KnownNat n where natSing :: SNat n

class KnownSymbol s where symbolSing :: SSymbol s

class KnownChar c where charSing :: SChar c

infixl 7 `Div`, `Mod`

type family (a :: Natural) + (b :: Natural) :: Natural

type family (a :: Natural) - (b :: Natural) :: Natural

type family (a :: Natural) * (b :: Natural) :: Natural

type family (a :: Natural) ^ (b :: Natural) :: Natural

type family Div (a :: Natural) (b :: Natural) :: Natural

type family Mod (a :: Natural) (b :: Natural) :: Natural

type family Log2 (a :: Natural) :: Natural

-- | 0, 1 or 2.
type family CmpLit# (a :: k) (b :: k) :: Natural

type family AppendSymbol (a :: Symbol) (b :: Symbol) :: Symbol

type family ConsSymbol (a :: Char) (b :: Symbol) :: Symbol

type family HeadChar# (a :: Symbol) :: Char

type family TailSymbol# (a :: Symbol) :: Symbol

type family CharToNat (a :: Char) :: Natural

type family NatToChar (a :: Natural) :: Char

instance Show SomeTypeRep where
  showsPrec p (MkRep q as) = case as of
    [] -> showString (if name == "->" then "FUN" else name)
    [a] | name == "[]" -> showChar '[' . shows a . showChar ']'
    [a, b] | name == "->" -> showParen (p > 8) (showsPrec 9 a . showString " -> " . showsPrec 8 b)
    _
      | take 2 name == "(," && length as == length name - 1 -> showTuple (map shows as)
      | otherwise -> showParen (p > 9) (showString name . foldr (\a r -> showChar ' ' . showsPrec 10 a . r) id as)
    where
      name = unqual q
      unqual s = case break (== '|') s of
        (_, _ : n) -> n
        (n, _) -> n

typeOf :: (Typeable a) => a -> TypeRep
typeOf x = typeRep# (proxyOf x)

proxyOf :: a -> Proxy a
proxyOf _ = Proxy

typeRep :: (Typeable a) => proxy a -> TypeRep
typeRep p = typeRep# (toProxy p)
  where
    toProxy :: proxy a -> Proxy a
    toProxy _ = Proxy

cast :: (Typeable a, Typeable b) => a -> Maybe b
cast x = r
  where
    r = if typeOf x == typeRep# (inner r) then Just (unsafeCoerce# x) else Nothing
    inner :: Maybe b -> Proxy b
    inner _ = Proxy

data SomeException = forall e. (Exception e) => SomeException e

class (Typeable e, Show e) => Exception e where
  toException :: e -> SomeException
  fromException :: SomeException -> Maybe e
  displayException :: e -> String
  backtraceDesired :: e -> Bool
  backtraceDesired _ = True
  toException = SomeException
  fromException (SomeException e) = cast e
  displayException = show

instance Show SomeException where
  showsPrec p (SomeException e) = showsPrec p e

instance Exception SomeException where
  toException se = se
  fromException = Just
  displayException (SomeException e) = displayException e

data ErrorCall = ErrorCall String

instance Eq ErrorCall where
  ErrorCall a == ErrorCall b = a == b

instance Ord ErrorCall where
  compare (ErrorCall a) (ErrorCall b) = compare a b

instance Show ErrorCall where
  showsPrec _ (ErrorCall s) = showString s

instance Exception ErrorCall

data ArithException
  = Overflow
  | Underflow
  | LossOfPrecision
  | DivideByZero
  | Denormal
  | RatioZeroDenominator
  deriving (Eq, Ord)

instance Show ArithException where
  showsPrec _ e =
    showString
      ( case e of
          Overflow -> "arithmetic overflow"
          Underflow -> "arithmetic underflow"
          LossOfPrecision -> "loss of precision"
          DivideByZero -> "divide by zero"
          Denormal -> "denormal"
          RatioZeroDenominator -> "Ratio has zero denominator"
      )

instance Exception ArithException

data PatternMatchFail = PatternMatchFail String

instance Show PatternMatchFail where
  showsPrec _ (PatternMatchFail s) = showString s

instance Exception PatternMatchFail

data RecSelError = RecSelError String

instance Show RecSelError where
  showsPrec _ (RecSelError s) = showString s

instance Exception RecSelError

data RecConError = RecConError String

instance Show RecConError where
  showsPrec _ (RecConError s) = showString s

instance Exception RecConError

data NoMethodError = NoMethodError String

instance Show NoMethodError where
  showsPrec _ (NoMethodError s) = showString s

instance Exception NoMethodError

data AsyncException = StackOverflow | HeapOverflow | ThreadKilled | UserInterrupt
  deriving (Eq, Ord)

instance Show AsyncException where
  showsPrec _ e =
    showString
      ( case e of
          StackOverflow -> "stack overflow"
          HeapOverflow -> "heap overflow"
          ThreadKilled -> "thread killed"
          UserInterrupt -> "user interrupt"
      )

instance Exception AsyncException where
  toException = asyncExceptionToException
  fromException = asyncExceptionFromException

-- | Above all exceptions that other threads throw.
data SomeAsyncException = forall e. (Exception e) => SomeAsyncException e

instance Show SomeAsyncException where showsPrec p (SomeAsyncException e) = showsPrec p e

instance Exception SomeAsyncException where displayException (SomeAsyncException e) = displayException e

asyncExceptionToException :: (Exception e) => e -> SomeException
asyncExceptionToException e = SomeException (SomeAsyncException e)

asyncExceptionFromException :: (Exception e) => SomeException -> Maybe e
asyncExceptionFromException x = case fromException x of
  Just (SomeAsyncException a) -> cast a
  Nothing -> Nothing

data ExitCode = ExitSuccess | ExitFailure Int
  deriving (Eq, Ord, Show, Read)

instance Exception ExitCode

throw :: (Exception e) => e -> a
throw e = raise# (toException e)

throwIO :: (Exception e) => e -> IO a
throwIO e = IO (\_ -> raise# (toException e))

error, errorWithoutStackTrace :: [Char] -> a
error s = throw (ErrorCall s)
errorWithoutStackTrace s = throw (ErrorCall s)

undefined :: a
undefined = error "Prelude.undefined"

patError, recSelError, recConError, noMethodError :: [Char] -> a
patError s = throw (PatternMatchFail s)
recSelError s = throw (RecSelError s)
recConError s = throw (RecConError s)
noMethodError s = throw (NoMethodError s)

catchAny :: IO a -> (SomeException -> IO a) -> IO a
catchAny (IO m) h = IO (\w -> catch# m (\e -> unIO (h e)) w)

catch :: (Exception e) => IO a -> (e -> IO a) -> IO a
catch act h =
  catchAny
    act
    ( \se -> case fromException se of
        Just e -> h e
        Nothing -> IO (\_ -> raise# se)
    )

handle :: (Exception e) => (e -> IO a) -> IO a -> IO a
handle = flip catch

try :: (Exception e) => IO a -> IO (Either e a)
try a = catch (a >>= \v -> return (Right v)) (\e -> return (Left e))

evaluate :: a -> IO a
evaluate a = IO (\_ -> case a of !v -> Ret# v)

onException :: IO a -> IO b -> IO a
onException io what = catchAny io (\e -> what >> IO (\_ -> raise# e))

data MaskingState = Unmasked | MaskedInterruptible | MaskedUninterruptible
  deriving (Eq, Show)

getMaskingState :: IO MaskingState
getMaskingState =
  IO
    ( \w -> case getMask# w of
        Ret# 0# -> Ret# Unmasked
        Ret# 1# -> Ret# MaskedInterruptible
        _ -> Ret# MaskedUninterruptible
    )

-- | Runs with a masking state, then puts the old one back. `catch` does so
-- when there is an exception.
withMask :: Int -> IO a -> IO a
withMask (I# m) (IO io) =
  IO
    ( \w -> case setMask# m w of
        Ret# old -> case io w of
          Ret# r -> case setMask# old w of Ret# _ -> Ret# r
    )

mask, uninterruptibleMask :: ((forall a. IO a -> IO a) -> IO b) -> IO b
mask io =
  getMaskingState >>= \b -> case b of
    Unmasked -> withMask 1 (io (withMask 0))
    MaskedInterruptible -> io (withMask 1)
    MaskedUninterruptible -> io (withMask 2)
uninterruptibleMask io =
  getMaskingState >>= \b -> case b of
    Unmasked -> withMask 2 (io (withMask 0))
    MaskedInterruptible -> withMask 2 (io (withMask 1))
    MaskedUninterruptible -> io (withMask 2)

mask_, uninterruptibleMask_ :: IO a -> IO a
mask_ io = mask (\_ -> io)
uninterruptibleMask_ io = uninterruptibleMask (\_ -> io)

bracket :: IO a -> (a -> IO b) -> (a -> IO c) -> IO c
bracket before after thing =
  mask
    ( \restore ->
        before >>= \a -> (restore (thing a) `onException` after a) >>= \r -> after a >> return r
    )

bracket_ :: IO a -> IO b -> IO c -> IO c
bracket_ before after thing = bracket before (const after) (const thing)

finally :: IO a -> IO b -> IO a
finally a sequel = mask (\restore -> (restore a `onException` sequel) >>= \r -> sequel >> return r)

data NonTermination = NonTermination

instance Show NonTermination where showsPrec _ _ = showString "<<loop>>"

instance Exception NonTermination

data BlockedIndefinitelyOnMVar = BlockedIndefinitelyOnMVar

instance Show BlockedIndefinitelyOnMVar where showsPrec _ _ = showString "thread blocked indefinitely in an MVar operation"

instance Exception BlockedIndefinitelyOnMVar

data BlockedIndefinitelyOnSTM = BlockedIndefinitelyOnSTM

instance Show BlockedIndefinitelyOnSTM where showsPrec _ _ = showString "thread blocked indefinitely in an STM transaction"

instance Exception BlockedIndefinitelyOnSTM

-- IO errors

data IOErrorType
  = AlreadyExists
  | NoSuchThing
  | ResourceBusy
  | ResourceExhausted
  | EOF
  | IllegalOperation
  | PermissionDenied
  | UserError
  | UnsatisfiedConstraints
  | SystemError
  | ProtocolError
  | OtherError
  | InvalidArgument
  | InappropriateType
  | HardwareFault
  | UnsupportedOperation
  | TimeExpired
  | ResourceVanished
  | Interrupted
  deriving (Eq, Ord)

instance Show IOErrorType where
  showsPrec _ e =
    showString
      ( case e of
          AlreadyExists -> "already exists"
          NoSuchThing -> "does not exist"
          ResourceBusy -> "resource busy"
          ResourceExhausted -> "resource exhausted"
          EOF -> "end of file"
          IllegalOperation -> "illegal operation"
          PermissionDenied -> "permission denied"
          UserError -> "user error"
          UnsatisfiedConstraints -> "unsatisfied constraints"
          SystemError -> "system error"
          ProtocolError -> "protocol error"
          InvalidArgument -> "invalid argument"
          InappropriateType -> "inappropriate type"
          HardwareFault -> "hardware fault"
          UnsupportedOperation -> "unsupported operation"
          TimeExpired -> "timeout"
          ResourceVanished -> "resource vanished"
          Interrupted -> "interrupted"
          OtherError -> "failed"
      )

data IOException = IOError
  { ioe_handle :: Maybe Handle,
    ioe_type :: IOErrorType,
    ioe_location :: String,
    ioe_description :: String,
    ioe_code :: Maybe Int,
    ioe_filename :: Maybe String
  }

type IOError = IOException

instance Eq IOException where
  a == b =
    ioe_type a
      == ioe_type b
      && ioe_description a
      == ioe_description b
      && ioe_location a
      == ioe_location b
      && ioe_filename a
      == ioe_filename b

instance Show IOException where
  showsPrec _ (IOError hdl iot loc s _ fn) =
    ( case fn of
        Nothing -> case hdl of
          Nothing -> id
          Just h -> showsPrec 0 h . showString ": "
        Just name -> showString name . showString ": "
    )
      . (case loc of "" -> id; _ -> showString loc . showString ": ")
      . showsPrec 0 iot
      . (case s of "" -> id; _ -> showString " (" . showString s . showString ")")

instance Exception IOException

userError :: String -> IOError
userError str = IOError Nothing UserError "" str Nothing Nothing

ioError :: IOError -> IO a
ioError = throwIO

catchIOError :: IO a -> (IOError -> IO a) -> IO a
catchIOError = catch

-- Handles

data Handle = Handle String Addr#

instance Eq Handle where
  Handle _ a == Handle _ b = isTrue# (sameAddr# a b)

instance Show Handle where
  showsPrec _ (Handle name _) = showString name

data IOMode = ReadMode | WriteMode | AppendMode | ReadWriteMode
  deriving (Eq, Ord, Show, Read, Enum, Ix)

data BufferMode = NoBuffering | LineBuffering | BlockBuffering (Maybe Int)
  deriving (Eq, Ord, Show, Read)

type FilePath = String

stdin, stdout, stderr :: Handle
stdin = Handle "<stdin>" (stdHandle# 0#)
stdout = Handle "<stdout>" (stdHandle# 1#)
stderr = Handle "<stderr>" (stdHandle# 2#)

ioFail :: IOErrorType -> String -> String -> Handle -> IO a
ioFail t loc msg h = ioError (IOError (Just h) t loc msg Nothing Nothing)

errnoError :: String -> Maybe String -> IO a
errnoError loc file =
  IO
    ( \w -> case errno# w of
        Ret# n -> unIO (ioError (IOError Nothing (errnoKind (I# n)) loc (unpackCString# (strerror# n)) (Just (I# n)) file)) w
    )

errnoKind :: Int -> IOErrorType
errnoKind n = case n of
  1 -> PermissionDenied
  2 -> NoSuchThing
  3 -> NoSuchThing
  4 -> Interrupted
  5 -> HardwareFault
  6 -> NoSuchThing
  7 -> ResourceExhausted
  8 -> InvalidArgument
  9 -> InvalidArgument
  10 -> NoSuchThing
  11 -> ResourceExhausted
  12 -> ResourceExhausted
  13 -> PermissionDenied
  15 -> InvalidArgument
  16 -> ResourceBusy
  17 -> AlreadyExists
  18 -> UnsupportedOperation
  19 -> UnsupportedOperation
  20 -> InappropriateType
  21 -> InappropriateType
  22 -> InvalidArgument
  23 -> ResourceExhausted
  24 -> ResourceExhausted
  25 -> IllegalOperation
  26 -> ResourceBusy
  28 -> ResourceExhausted
  29 -> UnsupportedOperation
  30 -> PermissionDenied
  31 -> ResourceExhausted
  32 -> ResourceVanished
  33 -> InvalidArgument
  34 -> UnsupportedOperation
  35 -> ResourceBusy
  36 -> InvalidArgument
  37 -> ResourceExhausted
  38 -> UnsupportedOperation
  39 -> UnsatisfiedConstraints
  40 -> InvalidArgument
  42 -> NoSuchThing
  43 -> ResourceVanished
  60 -> InvalidArgument
  61 -> NoSuchThing
  62 -> TimeExpired
  63 -> ResourceExhausted
  64 -> NoSuchThing
  66 -> IllegalOperation
  67 -> ResourceVanished
  70 -> ResourceVanished
  71 -> ProtocolError
  74 -> InappropriateType
  78 -> ResourceVanished
  84 -> InvalidArgument
  87 -> ResourceExhausted
  88 -> InvalidArgument
  89 -> InvalidArgument
  91 -> ProtocolError
  92 -> UnsupportedOperation
  93 -> ProtocolError
  94 -> UnsupportedOperation
  95 -> UnsupportedOperation
  96 -> UnsupportedOperation
  97 -> UnsupportedOperation
  98 -> ResourceBusy
  99 -> ResourceExhausted
  100 -> ResourceVanished
  101 -> NoSuchThing
  102 -> ResourceVanished
  104 -> ResourceVanished
  105 -> ResourceExhausted
  106 -> AlreadyExists
  107 -> InvalidArgument
  109 -> ResourceExhausted
  110 -> TimeExpired
  111 -> NoSuchThing
  112 -> NoSuchThing
  113 -> NoSuchThing
  114 -> AlreadyExists
  115 -> AlreadyExists
  116 -> ResourceVanished
  122 -> ResourceExhausted
  _ -> OtherError

-- | Result codes of the C side: -1 end of file, -2 closed, -3 wrong mode, -4 semi-closed.
checked :: String -> Handle -> Int -> IO Int
checked loc h n
  | n >= 0 = return n
  | n == -1 = ioFail EOF loc "" h
  | n == -2 = ioFail IllegalOperation loc "handle is closed" h
  | n == -4 = ioFail IllegalOperation loc "handle is semi-closed" h
  | loc == "hPutChar" || loc == "hPutStr" = ioFail IllegalOperation loc "handle is not open for writing" h
  | otherwise = ioFail IllegalOperation loc "handle is not open for reading" h

prim1 :: (Addr# -> World# -> Ret# Int#) -> Handle -> IO Int
prim1 f (Handle _ a) = IO (\w -> case f a w of Ret# n -> Ret# (I# n))

hPutChar :: Handle -> Char -> IO ()
hPutChar h@(Handle _ a) (C# c) =
  IO
    ( \w -> case hPutc# a c w of
        Ret# n -> case n <# 0# of
          0# -> Ret# ()
          _ -> unIO (void (checked "hPutChar" h (I# n))) w
    )

hPutStr :: Handle -> String -> IO ()
hPutStr h s = hPutStr' h s False

-- | The text is evaluated into a buffer of its own first, so that nothing
-- appears when that fails.
hPutStr' :: Handle -> String -> Bool -> IO ()
hPutStr' h@(Handle _ a) s0 nl =
  IO
    ( \w -> case outBegin# a w of
        Ret# o ->
          let finish w1 = case outEnd# o w1 of
                Ret# n -> case n <# 0# of
                  0# -> Ret# ()
                  _ -> unIO (void (checked "hPutStr" h (I# n))) w1
              go [] w1 = case nl of
                False -> finish w1
                True -> case outChar# o '\n'# w1 of Ret# _ -> finish w1
              go (C# c : cs) w1 = case outChar# o c w1 of Ret# _ -> go cs w1
           in go s0 w
    )

hPutStrLn :: Handle -> String -> IO ()
hPutStrLn h s = hPutStr' h s True

hPrint :: (Show a) => Handle -> a -> IO ()
hPrint h x = hPutStrLn h (show x)

hFlush :: Handle -> IO ()
hFlush h = void (prim1 hFlush# h >>= checked "hFlush" h)

hClose :: Handle -> IO ()
hClose h = void (prim1 hClose# h)

hGetChar :: Handle -> IO Char
hGetChar h = fmap unsafeChr (prim1 hGetc# h >>= checked "hGetChar" h)

hLookAhead :: Handle -> IO Char
hLookAhead h = fmap unsafeChr (prim1 hPeekc# h >>= checked "hLookAhead" h)

hIsEOF :: Handle -> IO Bool
hIsEOF h = prim1 hPeekc# h >>= \n -> if n == -1 then return True else checked "hIsEOF" h n >> return False

hGetLine :: Handle -> IO String
hGetLine h = prim1 hGetc# h >>= checked "hGetLine" h >>= start
  where
    start n
      | n == 10 = return ""
      | otherwise = go [unsafeChr n]
    go acc =
      prim1 hGetc# h >>= \n ->
        if n == 10 || n < 0 then return (reverse acc) else go (unsafeChr n : acc)

hGetContents :: Handle -> IO String
hGetContents h@(Handle _ a) =
  getProp h 0 >>= \st -> checked "hGetContents" h (if st < 0 then st else 0) >> setProp h 0 (-4) >> lazyRead
  where
    lazyRead = unsafeInterleaveIO step
    step =
      IO
        ( \w -> case handleGet# a 3# w of
            Ret# n -> case n <# 0# of
              0# -> case lazyRest w of Ret# cs -> Ret# (C# (chr# n) : cs)
              _ -> Ret# []
        )
    lazyRest = unIO lazyRead

hGetContents' :: Handle -> IO String
hGetContents' h = hGetContents h >>= \s -> length s `seq` return s

-- | Handle properties: 0 state, 1 buffering, 2 echo, 3 next char for lazy reads.
getProp :: Handle -> Int -> IO Int
getProp (Handle _ a) (I# k) = IO (\w -> case handleGet# a k w of Ret# n -> Ret# (I# n))

setProp :: Handle -> Int -> Int -> IO ()
setProp (Handle _ a) (I# k) (I# v) = IO (\w -> case handleSet# a k v w of Ret# _ -> Ret# ())

hSetBuffering :: Handle -> BufferMode -> IO ()
hSetBuffering h m =
  setProp
    h
    1
    ( case m of
        NoBuffering -> 0
        LineBuffering -> 1
        BlockBuffering Nothing -> 2
        BlockBuffering (Just n) -> 2 + n
    )

hGetBuffering :: Handle -> IO BufferMode
hGetBuffering h =
  getProp h 1 >>= \n ->
    return
      ( case n of
          0 -> NoBuffering
          1 -> LineBuffering
          2 -> BlockBuffering Nothing
          _ -> BlockBuffering (Just (n - 2))
      )

hSetEcho :: Handle -> Bool -> IO ()
hSetEcho h b = setProp h 2 (if b then 1 else 0)

openFile :: FilePath -> IOMode -> IO Handle
openFile path mode =
  IO
    ( \w -> case unIO (withBytes path) w of
        Ret# (Bytes b) -> case hOpen# b (dataToTag# mode) w of
          Ret# a -> case isNull# a of
            0# -> Ret# (Handle path a)
            _ -> unIO (errnoError "openFile" (Just path)) w
    )

-- | NUL-terminated copy, in the runtime's modified UTF-8.
data Bytes = Bytes MutByteArray#

withBytes :: String -> IO Bytes
withBytes s =
  IO
    ( \w ->
        let bytes = concatMap utf8 s
         in case length bytes of
              I# n -> case newBytes# (n +# 1#) w of
                Ret# arr -> case fill arr 0# bytes w of Ret# _ -> Ret# (Bytes arr)
    )
  where
    fill arr i [] w = writeByte# arr i 0# w
    fill arr i (I# b : bs) w = case writeByte# arr i b w of Ret# _ -> fill arr (i +# 1#) bs w

withFile :: FilePath -> IOMode -> (Handle -> IO r) -> IO r
withFile name mode = bracket (openFile name mode) hClose

putChar :: Char -> IO ()
putChar = hPutChar stdout

putStr, putStrLn :: String -> IO ()
putStr = hPutStr stdout
putStrLn = hPutStrLn stdout

print :: (Show a) => a -> IO ()
print x = putStrLn (show x)

getChar :: IO Char
getChar = hGetChar stdin

getLine, getContents :: IO String
getLine = hGetLine stdin
getContents = hGetContents stdin

isEOF :: IO Bool
isEOF = hIsEOF stdin

interact :: (String -> String) -> IO ()
interact f = getContents >>= \s -> putStr (f s)

readFile :: FilePath -> IO String
readFile name = openFile name ReadMode >>= hGetContents

writeFile, appendFile :: FilePath -> String -> IO ()
writeFile f txt = withFile f WriteMode (\h -> hPutStr h txt)
appendFile f txt = withFile f AppendMode (\h -> hPutStr h txt)

readIO :: (Read a) => String -> IO a
readIO s = case [x | (x, t) <- reads s, ("", "") <- lex t] of
  [x] -> return x
  [] -> ioError (userError "Prelude.readIO: no parse")
  _ -> ioError (userError "Prelude.readIO: ambiguous parse")

readLn :: (Read a) => IO a
readLn = getLine >>= readIO

-- Program start and end

exitWith :: ExitCode -> IO a
exitWith (ExitFailure n) | n == 0 = ioError (IOError Nothing IllegalOperation "exitWith" "invalid argument" Nothing Nothing)
exitWith code = throwIO code

exitFailure, exitSuccess :: IO a
exitFailure = exitWith (ExitFailure 1)
exitSuccess = exitWith ExitSuccess

getArg :: Int -> IO String
getArg (I# i) = IO (\w -> case argv# i w of Ret# a -> Ret# (unpackCStringUtf8# a))

getArgs :: IO [String]
getArgs =
  readIORef givenArgs >>= \g -> case g of
    (Just as, _) -> return as
    _ -> IO (\w -> case argc# w of Ret# n -> unIO (mapM getArg (enumFromTo 1 (I# n - 1))) w)

getProgName :: IO String
getProgName =
  readIORef givenArgs >>= \g -> case g of
    (_, Just n) -> return n
    _ -> fmap (reverse . takeWhile (/= '/') . reverse) (getArg 0)

-- | Arguments and name set by `withArgs` and `withProgName`.
givenArgs :: IORef (Maybe [String], Maybe String)
givenArgs = unsafePerformIO (newIORef (Nothing, Nothing))
{-# NOINLINE givenArgs #-}

-- | Wrapped around `main` by the compiler.
runMainIO :: IO a -> IO ()
runMainIO m =
  set 0 (toException NonTermination)
    >> set 1 (toException BlockedIndefinitelyOnMVar)
    >> set 2 (toException BlockedIndefinitelyOnSTM)
    >> catchAny (m >> flushStd) topHandler
  where
    set (I# i) e = IO (\w -> case setException# i e w of Ret# _ -> Ret# ())
    flushStd = quietly (hFlush stdout) >> quietly (hFlush stderr)

quietly :: IO () -> IO ()
quietly a = catchAny a (\_ -> return ())

-- | Reports an exception that nobody handles and ends the program.
topHandler :: SomeException -> IO ()
topHandler e =
  quietly (hFlush stdout)
    >> ( case fromException e of
           Just ExitSuccess -> quietly (hFlush stderr) >> exit 0
           Just (ExitFailure n) -> quietly (hFlush stderr) >> exit n
           Nothing ->
             catchAny (getProgName >>= \p -> hPutStrLn stderr (p ++ ": " ++ displayException e)) topHandler
               >> quietly (hFlush stderr)
               >> exit 1
       )
  where
    exit (I# n) = IO (\w -> exit# n w)

-- | Wrapped by the compiler around what C calls: an exception cannot go on
-- through C code, so it ends the program.
callback# :: (World# -> Ret# ()) -> World# -> Ret# ()
callback# f w = unIO (catchAny (IO f) topHandler) w

------------------------------------------------------------------------------
-- Ix

class (Ord a) => Ix a where
  range :: (a, a) -> [a]
  index :: (a, a) -> a -> Int
  unsafeIndex :: (a, a) -> a -> Int
  inRange :: (a, a) -> a -> Bool
  rangeSize :: (a, a) -> Int
  index b i
    | inRange b i = unsafeIndex b i
    | otherwise = indexError
  unsafeIndex b i = index b i
  rangeSize b@(_, h)
    | inRange b h = unsafeIndex b h + 1
    | otherwise = 0

indexError :: a
indexError = errorWithoutStackTrace "Error in array index"

indexErrorAt :: (Show a) => (a, a) -> a -> String -> b
indexErrorAt rng i tp =
  errorWithoutStackTrace
    ( showString "Ix{"
        . showString tp
        . showString "}.index: Index "
        . showParen True (showsPrec 0 i)
        . showString " out of range "
        $ showParen True (showsPrec 0 rng) ""
    )

instance Ix Int where
  range (m, n) = enumFromTo m n
  unsafeIndex (m, _) i = i - m
  index (m, n) i
    | m <= i && i <= n = i - m
    | otherwise = indexErrorAt (m, n) i "Int"
  inRange (m, n) i = m <= i && i <= n

instance Ix Word where
  range (m, n) = enumFromTo m n
  unsafeIndex (m, _) i = fromIntegral (i - m)
  inRange (m, n) i = m <= i && i <= n

instance Ix Integer where
  range (m, n) = enumFromTo m n
  unsafeIndex (m, _) i = fromInteger (i - m)
  index b i
    | inRange b i = unsafeIndex b i
    | otherwise = indexErrorAt b i "Integer"
  inRange (m, n) i = m <= i && i <= n

instance Ix Char where
  range (m, n) = enumFromTo m n
  unsafeIndex (m, _) i = ord i - ord m
  index b i
    | inRange b i = unsafeIndex b i
    | otherwise = indexErrorAt b i "Char"
  inRange (m, n) i = m <= i && i <= n

instance Ix () where
  range _ = [()]
  unsafeIndex _ _ = 0
  inRange _ _ = True

instance (Ix a, Ix b) => Ix (a, b) where
  range ((l1, l2), (u1, u2)) = [(i1, i2) | i1 <- range (l1, u1), i2 <- range (l2, u2)]
  unsafeIndex ((l1, l2), (u1, u2)) (i1, i2) = unsafeIndex (l1, u1) i1 * rangeSize (l2, u2) + unsafeIndex (l2, u2) i2
  inRange ((l1, l2), (u1, u2)) (i1, i2) = inRange (l1, u1) i1 && inRange (l2, u2) i2

instance (Ix a, Ix b, Ix c) => Ix (a, b, c) where
  range ((l1, l2, l3), (u1, u2, u3)) =
    [(i1, i2, i3) | i1 <- range (l1, u1), i2 <- range (l2, u2), i3 <- range (l3, u3)]
  unsafeIndex ((l1, l2, l3), (u1, u2, u3)) (i1, i2, i3) =
    unsafeIndex (l3, u3) i3 + rangeSize (l3, u3) * (unsafeIndex (l2, u2) i2 + rangeSize (l2, u2) * unsafeIndex (l1, u1) i1)
  inRange ((l1, l2, l3), (u1, u2, u3)) (i1, i2, i3) =
    inRange (l1, u1) i1 && inRange (l2, u2) i2 && inRange (l3, u3) i3

instance (Ix a, Ix b, Ix c, Ix d) => Ix (a, b, c, d) where
  range ((l1, l2, l3, l4), (u1, u2, u3, u4)) =
    [(i1, i2, i3, i4) | i1 <- range (l1, u1), i2 <- range (l2, u2), i3 <- range (l3, u3), i4 <- range (l4, u4)]
  unsafeIndex ((l1, l2, l3, l4), (u1, u2, u3, u4)) (i1, i2, i3, i4) =
    unsafeIndex (l4, u4) i4
      + rangeSize (l4, u4)
      * ( unsafeIndex (l3, u3) i3
            + rangeSize (l3, u3)
            * (unsafeIndex (l2, u2) i2 + rangeSize (l2, u2) * unsafeIndex (l1, u1) i1)
        )
  inRange ((l1, l2, l3, l4), (u1, u2, u3, u4)) (i1, i2, i3, i4) =
    inRange (l1, u1) i1 && inRange (l2, u2) i2 && inRange (l3, u3) i3 && inRange (l4, u4) i4

instance Ix Bool where
  range (a, b) = [x | x <- [False, True], a <= x, x <= b]
  unsafeIndex (a, _) x = tagOf x - tagOf a
  inRange (a, b) x = a <= x && x <= b

instance Ix Ordering where
  range (a, b) = [x | x <- [LT, EQ, GT], a <= x, x <= b]
  unsafeIndex (a, _) x = tagOf x - tagOf a
  inRange (a, b) x = a <= x && x <= b

------------------------------------------------------------------------------
-- ST

newtype ST s a = ST (World# -> Ret# a)

unST :: ST s a -> World# -> Ret# a
unST (ST m) = m

instance Functor (ST s) where
  fmap f (ST m) = ST (\w -> case m w of Ret# a -> Ret# (f a))

instance Applicative (ST s) where
  pure a = ST (\_ -> Ret# a)
  ST m <*> ST n = ST (\w -> case m w of Ret# f -> case n w of Ret# a -> Ret# (f a))
  liftA2 f (ST m) (ST n) = ST (\w -> case m w of Ret# a -> case n w of Ret# b -> Ret# (f a b))
  ST m *> ST n = ST (\w -> case m w of Ret# _ -> n w)

instance (Semigroup a) => Semigroup (ST s a) where (<>) = liftA2 (<>)

instance (Monoid a) => Monoid (ST s a) where mempty = pure mempty

instance Show (ST s a) where showsPrec _ _ = showString "<<ST action>>"

instance Monad (ST s) where
  ST m >>= k = ST (\w -> case m w of Ret# a -> unST (k a) w)
  ST m >> ST n = ST (\w -> case m w of Ret# _ -> n w)

runST :: (forall s. ST s a) -> a
runST m = case m of ST f -> case f world# of Ret# a -> a

unsafeIOToST :: IO a -> ST s a
unsafeIOToST (IO m) = ST m

unsafeSTToIO :: ST s a -> IO a
unsafeSTToIO (ST m) = IO m

data STRef s a = STRef (MutVar# a)

instance Eq (STRef s a) where
  STRef a == STRef b = isTrue# (sameMutVar# a b)

newSTRef :: a -> ST s (STRef s a)
newSTRef x = ST (\w -> case newMutVar# x w of Ret# r -> Ret# (STRef r))

readSTRef :: STRef s a -> ST s a
readSTRef (STRef r) = ST (\w -> readMutVar# r w)

writeSTRef :: STRef s a -> a -> ST s ()
writeSTRef (STRef r) x = ST (\w -> writeMutVar# r x w)

modifySTRef, modifySTRef' :: STRef s a -> (a -> a) -> ST s ()
modifySTRef r f = readSTRef r >>= \x -> writeSTRef r (f x)
modifySTRef' r f = readSTRef r >>= \x -> let x' = f x in x' `seq` writeSTRef r x'

-- | Solved by the compiler: both types look the same at run time.
class Coercible a b

-- Constraints as types. Evidence for a constraint `c` that is a variable or a
-- family has the type `Ev# c`, which is the dictionary once `c` is known. A
-- tuple of constraints is `CPair#` of the first one and the others.

data Ev# c

class (a ~ b) => Equal# a b

instance (a ~ b) => Equal# a b

class CUnit#

instance CUnit#

class (a, b) => CPair# a b

instance (a, b) => CPair# a b

coerce :: (Coercible a b) => a -> b
coerce x = unsafeCoerce# x
