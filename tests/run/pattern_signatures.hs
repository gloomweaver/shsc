{-# LANGUAGE ScopedTypeVariables #-}

import Control.Exception

discard :: a
isThree :: Int -> Bool
(discard, isThree) = (error msg, (== 3))
  where
    msg = "discarded"

pair :: forall a. a -> (a, a)
swap' :: (a, b) -> (b, a)
n :: Int

[] :: [()] = []

(pair, Just swap', n) = (\x -> (x, x), Just (\(a, b) -> (b, a)), length (show (pair 'x')))

main :: IO ()
main = do
  r <- try (evaluate (discard :: Int))
  putStrLn (either (\(ErrorCall s) -> s) show r)
  print (isThree 3, pair True, swap' (1, 'c'), swap' (pair ()), n)
  let first :: a -> b -> a
      (first, k) = (const, 5)
  print (first 'a' (), first True k)
