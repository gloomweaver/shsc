import Data.Array
import GHC.Float

main :: IO ()
main = do
  print (castDoubleToWord64 1.5, castFloatToWord32 1.5, castWord64ToDouble 4609434218613702656, castWord32ToFloat 1069547520)
  print (floatToDigits 10 (123.456 :: Double), roundTo 10 2 [1, 2, 5], expts10 ! 5, expts ! 70, clamp 5 (-9))
  putStrLn (formatRealFloat FFFixed (Just 2) (3.14159 :: Double) ++ " " ++ formatRealFloat FFExponent Nothing (1e-3 :: Float) ++ " " ++ formatRealFloat FFGeneric (Just 3) (1234.5 :: Double))
  putStrLn (formatRealFloatAlt FFFixed (Just 0) True (3.6 :: Double) ++ formatRealFloatAlt FFFixed (Just 0) False (3.6 :: Double))
  print [formatRealFloat f d x | f <- [FFFixed, FFExponent, FFGeneric], d <- [Nothing, Just 0, Just 1, Just 5], x <- [0, 0.05, 1.25, 12345678.9, -2.5, 1 / 0 :: Double]]
  putStrLn (showSignedFloat showFloat 7 (-2 :: Double) "")
  print (isDoubleNaN (0 / 0), isDoubleFinite 1, isFloatInfinite (1 / 0), sqrtDouble 2, plusFloat 1 2, truncateDouble 2.7 :: Int, powerDouble 2 10, log1mexpOrd (-0.1 :: Double), rationalToDouble 1 3)
