{-# LANGUAGE NumDecimals #-}

-- | Numbers with an exponent that have no fraction are integers.
main :: IO ()
main = do
  print (1e3 :: Int, 1.50e2 :: Integer, 12.5e1 * 2 :: Int)
  print (1.5e-1 :: Double, 1.25e1 :: Double, 2e2 :: Double)
  print (toInteger (7 :: Int) * 1e12 + 1e0)
