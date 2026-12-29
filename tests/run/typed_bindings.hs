{-# LANGUAGE ScopedTypeVariables #-}

n :: Int
Just n :: Maybe Int = Just 3

main :: IO ()
main = do
  let x :: Integer = 2 ^ (70 :: Int)
      (a, b) :: (Int, Char) = (n + 1, 'q')
  print (x, a, b)
  print y
  where
    y :: Double = 1 / 4
