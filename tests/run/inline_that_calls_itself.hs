-- A function that calls itself is not inlined, whatever its pragma says, and neither is the copy
-- of it that is made for a type: that took the compiler all memory.
module Main (main) where
data T k a = Leaf | Node (T k a) k a (T k a)
ins :: (Ord k) => (k -> a -> a -> a) -> k -> a -> T k a -> T k a
ins f k a t = case t of
  Leaf -> Node Leaf k a Leaf
  Node l j b r -> if k < j then Node (ins f k a l) j b r else if k > j then Node l j b (ins f k a r) else Node l j (f k a b) r
{-# INLINE ins #-}
size :: T k a -> Int
size Leaf = 0
size (Node l _ _ r) = size l + 1 + size r
main :: IO ()
main = print (size (foldr (\k -> ins (\_ a _ -> a) k k) Leaf [1 :: Int, 2, 3]))
