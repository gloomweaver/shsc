{-# LANGUAGE BangPatterns, ViewPatterns, MagicHash #-}
module Main where

data Color = Red | Green | Blue
data Shape = Circle { radius :: !Double } | Rect { w, h :: Double }
newtype Wrap a = Wrap { unWrap :: a }

zipW f (a : as) (b : bs) = f a b : zipW f as bs
zipW _ _ _ = []

mixed :: Color -> Int -> String
mixed Red 0 = "a"
mixed _ 1 = "b"
mixed Blue n | n > 5, even n = "c"
             | Just m <- half n = show m
mixed _ (-3) = "d"

half :: Int -> Maybe Int
half n = if even n then Just (n `div` 2) else Nothing

lazyPat ~(a, b) = 1
bang !x y = y
view (length -> 2) = True
view (unWrap . Wrap . head -> 'a') = False
wrapped (Wrap (Just x)) = x
name "red" = Red
name ('g' : _) = Green
name s@(_ : _ : t) = if t == s then Blue else Red
big 100000000000000000000 = 1.5
big n = fromInteger n
(p, q) | True = (1 :: Int, 'c')
area s = case s of
  Circle r -> 3.14 * r * r
  Rect {} -> w s * h s
move s = s { w = 1 }

main = do
  let (x, ys) = span even [2, 4, 5]
      !z = p + 1
  print (x, ys, z)
  print (zipW (,) "ab" [q])
  mapM_ print [area (Circle 1), area (move (Rect 2 3)), big 3]
  putStrLn (mixed (name "red") (lazyPat undefined))
  print (view "ab", bang 1 (wrapped (Wrap (Just 'c'))))
