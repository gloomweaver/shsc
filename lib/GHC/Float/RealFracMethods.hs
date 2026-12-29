-- | Roundings at fixed types.
module GHC.Float.RealFracMethods (properFractionDoubleInteger, floorDoubleInteger, ceilingDoubleInteger, roundDoubleInteger, truncateDoubleInteger, properFractionDoubleInt, floorDoubleInt, ceilingDoubleInt, roundDoubleInt, double2Int, int2Double, properFractionFloatInteger, floorFloatInteger, ceilingFloatInteger, roundFloatInteger, truncateFloatInteger, properFractionFloatInt, floorFloatInt, ceilingFloatInt, roundFloatInt, float2Int, int2Float) where

properFractionDoubleInteger :: Double -> (Integer, Double)
properFractionDoubleInteger = properFraction

floorDoubleInteger, ceilingDoubleInteger, roundDoubleInteger, truncateDoubleInteger :: Double -> Integer
floorDoubleInteger = floor
ceilingDoubleInteger = ceiling
roundDoubleInteger = round
truncateDoubleInteger = truncate

properFractionDoubleInt :: Double -> (Int, Double)
properFractionDoubleInt = properFraction

floorDoubleInt, ceilingDoubleInt, roundDoubleInt, double2Int :: Double -> Int
floorDoubleInt = floor
ceilingDoubleInt = ceiling
roundDoubleInt = round
double2Int = truncate

int2Double :: Int -> Double
int2Double = fromIntegral

properFractionFloatInteger :: Float -> (Integer, Float)
properFractionFloatInteger = properFraction

floorFloatInteger, ceilingFloatInteger, roundFloatInteger, truncateFloatInteger :: Float -> Integer
floorFloatInteger = floor
ceilingFloatInteger = ceiling
roundFloatInteger = round
truncateFloatInteger = truncate

properFractionFloatInt :: Float -> (Int, Float)
properFractionFloatInt = properFraction

floorFloatInt, ceilingFloatInt, roundFloatInt, float2Int :: Float -> Int
floorFloatInt = floor
ceilingFloatInt = ceiling
roundFloatInt = round
float2Int = truncate

int2Float :: Int -> Float
int2Float = fromIntegral
