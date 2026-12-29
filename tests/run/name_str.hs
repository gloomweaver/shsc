module Main where

-- Functions with the names that the compiler could give to literals.
main :: IO ()
main = mapM_ (\n -> str n >>= putStrLn) [0 .. 9]

str :: Int -> IO String
str n = case n of
  0 -> one "a0"
  1 -> one "a1"
  2 -> one "a2"
  3 -> one "a3"
  4 -> one "a4"
  5 -> one "a5"
  6 -> one "a6"
  7 -> one "a7"
  _ -> str (n - 8)
  where
    one x = go (3 :: Int) where { go 0 = pure x; go k = str' k >> go (k - 1) }
    str' k = if k > 5 then putStrLn "never" else pure ()
{-# NOINLINE str #-}
