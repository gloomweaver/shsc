{-# LANGUAGE TemplateHaskell #-}
-- | Typed splices: generators whose results the compiler has checked.
module Pow where
import Language.Haskell.TH.Syntax

powT :: Num a => Int -> Code Q (a -> a)
powT 0 = [|| const 1 ||]
powT n = [|| \x -> x * $$(powT (n - 1)) x ||]

safeIndex :: Lift a => Int -> [a] -> Code Q a
safeIndex i xs | i < length xs = let x = xs !! i in [|| x ||]
               | otherwise = error "out of range"
