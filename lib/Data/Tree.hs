{-# LANGUAGE DeriveTraversable #-}

-- | Trees where each node has any number of children.
module Data.Tree (Tree (..), Forest, unfoldTree, unfoldForest, unfoldTreeM, unfoldForestM, foldTree, flatten, levels, leaves, drawTree, drawForest) where

-- | A value and the trees below it.
data Tree a = Node {rootLabel :: a, subForest :: [Tree a]}
  deriving (Eq, Ord, Read, Show, Functor, Foldable, Traversable)

-- | Several trees.
type Forest a = [Tree a]

instance Applicative Tree where
  pure x = Node x []
  Node f tfs <*> tx@(Node x txs) = Node (f x) (map (fmap f) txs ++ map (<*> tx) tfs)

instance Monad Tree where
  Node x ts >>= f = case f x of Node x' ts' -> Node x' (ts' ++ map (>>= f) ts)

-- | Builds a tree from a starting value, with a function that gives the value of a node and
-- what its children start from.
unfoldTree :: (b -> (a, [b])) -> b -> Tree a
unfoldTree f b = let (a, bs) = f b in Node a (unfoldForest f bs)

unfoldForest :: (b -> (a, [b])) -> [b] -> [Tree a]
unfoldForest f = map (unfoldTree f)

unfoldTreeM :: (Monad m) => (b -> m (a, [b])) -> b -> m (Tree a)
unfoldTreeM f b = f b >>= \(a, bs) -> fmap (Node a) (unfoldForestM f bs)

unfoldForestM :: (Monad m) => (b -> m (a, [b])) -> [b] -> m [Tree a]
unfoldForestM f = mapM (unfoldTreeM f)

-- | Combines each value with the results of its children, from the bottom up.
--
-- >>> foldTree (\x xs -> x + sum xs) (Node 1 [Node 2 [], Node 3 [Node 4 []]])
-- 10
foldTree :: (a -> [b] -> b) -> Tree a -> b
foldTree f = go where go (Node x ts) = f x (map go ts)

-- | All values, each node before its children.
flatten :: Tree a -> [a]
flatten t = squish t []
  where
    squish (Node x ts) xs = x : foldr squish xs ts

-- | The values of each level.
--
-- >>> levels (Node 1 [Node 2 [], Node 3 [Node 4 []]])
-- [[1],[2,3],[4]]
levels :: Tree a -> [[a]]
levels t = map (map rootLabel) (takeWhile (not . null) (iterate (concatMap subForest) [t]))

leaves :: Tree a -> [a]
leaves t = go t []
  where
    go (Node x []) xs = x : xs
    go (Node _ ts) xs = foldr go xs ts

-- | The tree as a drawing in text.
drawTree :: Tree String -> String
drawTree = unlines . draw

drawForest :: [Tree String] -> String
drawForest = unlines . map drawTree

draw :: Tree String -> [String]
draw (Node x ts0) = lines x ++ drawSubTrees ts0
  where
    drawSubTrees [] = []
    drawSubTrees [t] = "|" : shift "`- " "   " (draw t)
    drawSubTrees (t : ts) = "|" : shift "+- " "|  " (draw t) ++ drawSubTrees ts
    shift first other = zipWith (++) (first : repeat other)
