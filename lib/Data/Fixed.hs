{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Numbers with a fixed number of digits after the point.
module Data.Fixed (div', mod', divMod', Fixed (..), HasResolution (..), showFixed, E0, Uni, E1, Deci, E2, Centi, E3, Milli, E6, Micro, E9, Nano, E12, Pico) where

import Data.Ix (Ix)
import Data.Proxy

div' :: (Real a, Integral b) => a -> a -> b
div' n d = floor (toRational n / toRational d)

divMod' :: (Real a, Integral b) => a -> a -> (b, a)
divMod' n d = (f, n - fromIntegral f * d) where f = div' n d

mod' :: (Real a) => a -> a -> a
mod' n d = n - fromInteger f * d where f = div' n d

newtype Fixed a = MkFixed Integer deriving (Eq, Ord, Ix)

class HasResolution a where resolution :: p a -> Integer

data E0

data E1

data E2

data E3

data E6

data E9

data E12

instance HasResolution E0 where resolution _ = 1

instance HasResolution E1 where resolution _ = 10

instance HasResolution E2 where resolution _ = 100

instance HasResolution E3 where resolution _ = 1000

instance HasResolution E6 where resolution _ = 1000000

instance HasResolution E9 where resolution _ = 1000000000

instance HasResolution E12 where resolution _ = 1000000000000

type Uni = Fixed E0

type Deci = Fixed E1

type Centi = Fixed E2

type Milli = Fixed E3

type Micro = Fixed E6

type Nano = Fixed E9

type Pico = Fixed E12

instance Enum (Fixed a) where
  succ (MkFixed a) = MkFixed (succ a)
  pred (MkFixed a) = MkFixed (pred a)
  toEnum = MkFixed . toEnum
  fromEnum (MkFixed a) = fromEnum a
  enumFrom (MkFixed a) = fmap MkFixed (enumFrom a)
  enumFromThen (MkFixed a) (MkFixed b) = fmap MkFixed (enumFromThen a b)
  enumFromTo (MkFixed a) (MkFixed b) = fmap MkFixed (enumFromTo a b)
  enumFromThenTo (MkFixed a) (MkFixed b) (MkFixed c) = fmap MkFixed (enumFromThenTo a b c)

instance (HasResolution a) => Num (Fixed a) where
  MkFixed a + MkFixed b = MkFixed (a + b)
  MkFixed a - MkFixed b = MkFixed (a - b)
  fa@(MkFixed a) * MkFixed b = MkFixed (div (a * b) (resolution fa))
  negate (MkFixed a) = MkFixed (negate a)
  abs (MkFixed a) = MkFixed (abs a)
  signum (MkFixed a) = fromInteger (signum a)
  fromInteger i = withResolution (\res -> MkFixed (i * res))

instance (HasResolution a) => Real (Fixed a) where toRational fa@(MkFixed a) = toRational a / toRational (resolution fa)

instance (HasResolution a) => Fractional (Fixed a) where
  fa@(MkFixed a) / MkFixed b = MkFixed (div (a * resolution fa) b)
  recip fa@(MkFixed a) = MkFixed (div (res * res) a) where res = resolution fa
  fromRational r = withResolution (\res -> MkFixed (floor (r * toRational res)))

instance (HasResolution a) => RealFrac (Fixed a) where
  properFraction a = (i, a - fromIntegral i) where i = truncate a
  truncate f = truncate (toRational f)
  round f = round (toRational f)
  ceiling f = ceiling (toRational f)
  floor f = floor (toRational f)

withResolution :: forall a. (HasResolution a) => (Integer -> Fixed a) -> Fixed a
withResolution foo = foo (resolution (Proxy :: Proxy a))

showFixed :: (HasResolution a) => Bool -> Fixed a -> String
showFixed chop fa@(MkFixed a)
  | a < 0 = "-" ++ showFixed chop (asTypeOf (MkFixed (negate a)) fa)
  | otherwise = show i ++ dot (zeros (show fracNum))
  where
    res = resolution fa
    (i, d) = divMod a res
    digits = integerLog res
    maxnum = 10 ^ digits
    fracNum = (d * maxnum + res - 1) `div` res
    zeros s =
      let t = replicate (digits - length s) '0' ++ s
       in if chop then reverse (dropWhile (== '0') (reverse (if fracNum == 0 then "" else t))) else t
    dot "" = ""
    dot s = '.' : s
    integerLog r = length (takeWhile (< r) (iterate (* 10) 1))

instance (HasResolution a) => Show (Fixed a) where showsPrec p n = showParen (p > 6 && n < 0) (showString (showFixed False n))

instance (HasResolution a) => Read (Fixed a) where
  readsPrec d = readParen False (\r -> [(neg v, t) | (s, r') <- sign r, (w, t0) <- lex r', (v, "") <- number w, let neg = if s then negate else id, let t = t0, not s || d <= 6]) 
    where
      sign s = case lex s of
        [("-", t)] -> [(True, t)]
        _ -> [(False, s)]
      number w = case span digit w of
        ("", _) -> []
        (a, "") -> [(fromInteger (read a), "")]
        (a, '.' : b) | (f, "") <- span digit b, not (null f) -> [(fromRational (fromInteger (read (a ++ f)) / 10 ^ length f), "")]
        _ -> []
      digit c = c >= '0' && c <= '9'
