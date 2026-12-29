{-# LANGUAGE TypeFamilies, DataKinds, UndecidableInstances #-}
module Main where
type family F a
type instance F Int = Bool
type instance F Int = Char
x :: F Int
x = 3 :: Int
f :: F a -> Int
f _ = 1
g :: a -> F a -> Int
g a x = f x
type family Loop a where { Loop a = [Loop a] }
y :: Loop Int
y = []
z :: F Bool -> Int
z b = b
data family D a
data instance D Int = A | B
h :: D Bool -> Int
h A = 1
k :: (F a ~ Int) => a -> F a -> Int
k _ n = n
l = k True (1 :: Int)
type instance F [F a] = a
main = return ()
