-- `unionWith const` with an INLINE pragma: the copy for this function has no parameter of its
-- own left, and `const const` is made of known functions only.
module Main (main) where

data T k a = Leaf | Node (T k a) k a (T k a)

insertWith :: (Ord k) => (k -> a -> a -> a) -> k -> a -> T k a -> T k a
insertWith f k a t = case t of
  Leaf -> Node Leaf k a Leaf
  Node l j b r -> case compare k j of
    LT -> Node (insertWith f k a l) j b r
    GT -> Node l j b (insertWith f k a r)
    EQ -> Node l j (f k a b) r
{-# INLINE insertWith #-}

toList :: T k a -> [(k, a)]
toList Leaf = []
toList (Node l k a r) = toList l ++ (k, a) : toList r

unionWithKey :: (Int -> a -> a -> a) -> T Int a -> T Int a -> T Int a
unionWithKey f = go
  where
    go t Leaf = t
    go t (Node l k a r) = go (go (insertWith (\j x y -> f j y x) k a t) l) r
{-# INLINE unionWithKey #-}

unionWith :: (a -> a -> a) -> T Int a -> T Int a -> T Int a
unionWith f = unionWithKey (const f)
{-# INLINE unionWith #-}

union :: T Int a -> T Int a -> T Int a
union = unionWith const

fromList :: [(Int, a)] -> T Int a
fromList = foldr (\(k, a) -> insertWith (const const) k a) Leaf

main :: IO ()
main = do
  let a = fromList [(i * 7 `mod` 13, 'a') | i <- [1 .. 8]]
      b = fromList [(i * 5 `mod` 13, 'b') | i <- [1 .. 8]]
      n = fromList [(i, i) | i <- [3, 1, 2]]
  print (toList (union a b))
  print (toList (unionWith (flip const) a b))
  print (toList (unionWith (+) n n), toList (unionWithKey (\k x y -> k + x * y) n n))
  -- Undefined elements that nobody looks at.
  print (length (toList (union (fromList [(1, undefined)]) (fromList [(1, 'c'), (2, undefined)]))))
  let g = unionWith const a
  print (length (toList (g b)), length (toList (g a)))
