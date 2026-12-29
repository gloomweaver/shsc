{-# LANGUAGE RankNTypes, ExistentialQuantification #-}
module Main where
a :: Int
a = 'x'
b x = x x
c = "s" + 1
d :: a -> b
d x = x
e = length 1 2
f = show . read
data Any = forall t. Any t
g (Any t) = t
h :: Eq a => a -> a -> Bool
h x y = x < y
i True = 1
i 'c' = 2
j :: (forall a. a -> a) -> Int
j f = f 1
k = j (+ 1)
data F = F (Int -> Int) deriving Eq
instance Show (Maybe a)
l :: Maybe
l = Nothing
main = return ()
