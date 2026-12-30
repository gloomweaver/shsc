{-# LANGUAGE BangPatterns, MagicHash #-}
-- Variables with a bang and a signature whose type has variables.
module Main (main) where

import Control.Exception
import GHC.Exts (Int#)

shown :: Bool -> IO ()
shown b = do
  r <- try (evaluate b)
  putStrLn (either (\e -> "exception: " ++ takeWhile (/= '\n') (show (e :: ErrorCall))) show r)

-- A function from the dictionary, which is there.
function, value, fine :: Bool
function = True
  where x :: Num a => a
        !x = error "not needed"
value = True
  where x :: a
        !x = error "needed"
fine = null x && x == ""
  where x :: [a]
        !x = []

main :: IO ()
main = mapM_ shown [function, value, fine]
