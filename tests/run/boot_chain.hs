module Main (main) where

-- Nothing but `.hs-boot` files leads to `B`, and only `B` leads to that of `C`.
import Boot.Chain.A (a)

main :: IO ()
main = print (a 20)
