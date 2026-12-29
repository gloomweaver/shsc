-- | Values of one of two types.
module Data.Either (Either (..), either, lefts, rights, partitionEithers, isLeft, isRight, fromLeft, fromRight) where

-- | What is in the 'Left's.
lefts :: [Either a b] -> [a]
lefts xs = [x | Left x <- xs]

-- | What is in the 'Right's.
rights :: [Either a b] -> [b]
rights xs = [x | Right x <- xs]

-- | What is in the 'Left's, and what is in the 'Right's.
--
-- >>> partitionEithers [Left "a", Right 1, Right 2]
-- (["a"],[1,2])
partitionEithers :: [Either a b] -> ([a], [b])
partitionEithers = foldr (either left right) ([], [])
  where
    left a ~(l, r) = (a : l, r)
    right a ~(l, r) = (l, a : r)

-- | Is it a 'Right'?
isRight :: Either a b -> Bool
-- | Is it a 'Left'?
isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False
isRight (Right _) = True
isRight _ = False

-- | The value in a 'Left', or the given one.
fromLeft :: a -> Either a b -> a
fromLeft _ (Left a) = a
fromLeft a _ = a

-- | The value in a 'Right', or the given one.
--
-- >>> fromRight 0 (Left "bad")
-- 0
fromRight :: b -> Either a b -> b
fromRight _ (Right b) = b
fromRight b _ = b
