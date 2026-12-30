-- A module that is only imported by its `.hs-boot' file.
import {-# SOURCE #-} Boot.C

main :: IO ()
main = putStrLn (late 3)
