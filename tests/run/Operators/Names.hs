module Operators.Names where

{-# NOINLINE (@?=) #-}
(@?=) :: Int -> Int -> Int
a @?= b = if a > b then b @?= a else a * 2 + b

{-# NOINLINE (@=?) #-}
(@=?) :: Int -> Int -> Int
a @=? b = if a > b then b @=? a else a * 3 + b

{-# NOINLINE (@@) #-}
(@@) :: Int -> Int -> Int
a @@ b = if a > b then b @@ a else a * 4 + b

{-# NOINLINE (!@#) #-}
(!@#) :: Int -> Int -> Int
a !@# b = if a > b then b !@# a else a * 5 + b

{-# NOINLINE ($%&) #-}
($%&) :: Int -> Int -> Int
a $%& b = if a > b then b $%& a else a * 6 + b

{-# NOINLINE (*+.) #-}
(*+.) :: Int -> Int -> Int
a *+. b = if a > b then b *+. a else a * 7 + b

{-# NOINLINE (./<) #-}
(./<) :: Int -> Int -> Int
a ./< b = if a > b then b ./< a else a * 8 + b

{-# NOINLINE (.=>) #-}
(.=>) :: Int -> Int -> Int
a .=> b = if a > b then b .=> a else a * 9 + b

{-# NOINLINE (?^|) #-}
(?^|) :: Int -> Int -> Int
a ?^| b = if a > b then b ?^| a else a * 10 + b

{-# NOINLINE (|-~) #-}
(|-~) :: Int -> Int -> Int
a |-~ b = if a > b then b |-~ a else a * 11 + b

data Pair = Int :@ Int deriving Show

{-# NOINLINE (\\/) #-}
(\\/) :: Int -> Int -> Int
a \\/ b = if a > b then b \\/ a else a * 13 + b

{-# NOINLINE (→@) #-}
(→@) :: Int -> Int -> Int
a →@ b = if a > b then b →@ a else a * 14 + b

{-# NOINLINE (⊕) #-}
(⊕) :: Int -> Int -> Int
a ⊕ b = if a > b then b ⊕ a else a * 15 + b

{-# NOINLINE (<@>) #-}
(<@>) :: Int -> Int -> Int
a <@> b = if a > b then b <@> a else a * 16 + b

{-# NOINLINE (%%) #-}
(%%) :: Int -> Int -> Int
a %% b = if a > b then b %% a else a * 17 + b

{-# NOINLINE (@.) #-}
(@.) :: Pair -> Int
(@.) (a :@ b) = a - b
