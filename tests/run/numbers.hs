-- Arithmetic: big integers, floating point text, conversions.
main :: IO ()
main = do
  let big = product [1 .. 50 :: Integer]
  print big
  print (big `div` (3 ^ (40 :: Int)), big `mod` 1000000007, negate big `quot` 12345678901234567890, negate big `rem` 12345678901234567890)
  print [(a `div` b, a `mod` b, a `quot` b, a `rem` b) | a <- [7, -7 :: Integer], b <- [2, -2]]
  print [(a `divMod` b, a `quotRem` b) | a <- [7, -7 :: Int], b <- [2, -2]]
  print (2 ^ (200 :: Int) - 1 :: Integer, gcd big (2 ^ (70 :: Int)), lcm 12 (18 :: Int))
  print (fromIntegral (2 ^ (64 :: Int) + 5 :: Integer) :: Int, fromInteger (-1) :: Int)
  print [0.1, 1 / 3, 1e21, 1.0e-2, 0.1 + 0.2, 123456.789, 5.0e-324, 1.7976931348623157e308 :: Double]
  print [0.1, 1 / 3, 16777216, 3.4028235e38 :: Float]
  print (1 / 0 :: Double, -1 / 0 :: Double, 0 / 0 :: Double, -0.0 :: Double)
  print (map round [0.5, 1.5, 2.5, -0.5, -1.5 :: Double] :: [Int], truncate (-2.7 :: Double) :: Int, ceiling (2.1 :: Double) :: Integer, floor (-2.1 :: Double) :: Integer)
  print (sqrt 2 :: Double, exp 1 :: Double, sin 1 :: Double, atan2 1 (-1) :: Double, 2 ** 0.5 :: Double)
  print (fromIntegral big :: Double, truncate (1e30 :: Double) :: Integer)
  print (decodeFloat (1.5 :: Double), significand (8 :: Double), exponent (8 :: Double), isNaN (0 / 0 :: Double))
  print (toRational (0.75 :: Double), fromRational (7 / 4) :: Double)
  print (maxBound + 1 == (minBound :: Int), abs (minBound :: Int), signum (-3 :: Integer))
  print (read "3.25e2" :: Double, read "-17" :: Int, read "0x1F" :: Int)
  print (sum (map fromIntegral [1 .. 100 :: Int]) :: Double, [1.0, 1.5 .. 3.0 :: Double], [10, 8 .. 1 :: Int])
  print (3 ^ (500 :: Int) `div` 7 ^ (150 :: Int) - (3 ^ (500 :: Int) - (3 ^ (500 :: Int) `mod` 7 ^ (150 :: Int))) `quot` 7 ^ (150 :: Int) :: Integer)
  print (showsPrec 7 (-5 :: Int) "", show (Just (-2.5 :: Double)), minimum [3, 1, 2 :: Integer])
