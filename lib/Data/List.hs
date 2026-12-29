{-# LANGUAGE NoImplicitPrelude #-}

-- | Functions on lists. Many of the ones for all structures, such as 'foldl'' and
-- 'maximumBy', are here too.
module Data.List
  ( (++),
    head,
    last,
    tail,
    init,
    uncons,
    unsnoc,
    singleton,
    null,
    length,
    map,
    reverse,
    intersperse,
    intercalate,
    transpose,
    subsequences,
    permutations,
    foldl,
    foldl',
    foldl1,
    foldl1',
    foldr,
    foldr1,
    concat,
    concatMap,
    and,
    or,
    any,
    all,
    sum,
    product,
    maximum,
    minimum,
    scanl,
    scanl',
    scanl1,
    scanr,
    scanr1,
    mapAccumL,
    mapAccumR,
    iterate,
    iterate',
    repeat,
    replicate,
    cycle,
    unfoldr,
    take,
    drop,
    splitAt,
    takeWhile,
    dropWhile,
    dropWhileEnd,
    span,
    break,
    stripPrefix,
    group,
    inits,
    tails,
    isPrefixOf,
    isSuffixOf,
    isInfixOf,
    isSubsequenceOf,
    elem,
    notElem,
    lookup,
    find,
    filter,
    partition,
    (!!),
    (!?),
    elemIndex,
    elemIndices,
    findIndex,
    findIndices,
    zip,
    zip3,
    zip4,
    zip5,
    zip6,
    zip7,
    zipWith6,
    zipWith7,
    unzip5,
    unzip6,
    unzip7,
    zipWith,
    zipWith3,
    zipWith4,
    zipWith5,
    unzip,
    unzip3,
    unzip4,
    lines,
    words,
    unlines,
    unwords,
    nub,
    delete,
    (\\),
    union,
    intersect,
    sort,
    sortOn,
    sortBy,
    insert,
    insertBy,
    nubBy,
    deleteBy,
    deleteFirstsBy,
    unionBy,
    intersectBy,
    groupBy,
    maximumBy,
    minimumBy,
    genericLength,
    genericTake,
    genericDrop,
    genericSplitAt,
    genericIndex,
    genericReplicate,
  )
where

import Shsc.Base
import Shsc.State (mapAccumL, mapAccumR)

infix 5 \\

infixl 9 !?

-- | All but the last element and the last one, or 'Nothing' for an empty list.
--
-- >>> unsnoc [1, 2, 3]
-- Just ([1,2],3)
unsnoc :: [a] -> Maybe ([a], a)
unsnoc = foldr (\x -> Just . maybe ([], x) (\(~(a, b)) -> (x : a, b))) Nothing

-- | A list with one element.
singleton :: a -> [a]
singleton x = [x]

-- | The element at a position, counted from 0, or 'Nothing' if the list is too short.
--
-- >>> "abc" !? 1
-- Just 'b'
-- >>> "abc" !? 5
-- Nothing
(!?) :: [a] -> Int -> Maybe a
xs !? n
  | n < 0 = Nothing
  | otherwise = go xs n
  where
    go [] _ = Nothing
    go (y : ys) k = if k == 0 then Just y else go ys (k - 1)

-- | Puts an element between each two of a list.
--
-- >>> intersperse ',' "abc"
-- "a,b,c"
intersperse :: a -> [a] -> [a]
intersperse _ [] = []
intersperse sep (x : xs) = x : go xs
  where
    go [] = []
    go (y : ys) = sep : y : go ys

-- | Joins lists with another one between each two of them.
--
-- >>> intercalate ", " ["one", "two", "three"]
-- "one, two, three"
intercalate :: [a] -> [[a]] -> [a]
intercalate xs xss = concat (intersperse xs xss)

-- | Turns rows into columns. Rows may have different lengths.
--
-- >>> transpose ["abc", "de"]
-- ["ad","be","c"]
transpose :: [[a]] -> [[a]]
transpose [] = []
transpose ([] : xss) = transpose xss
transpose ((x : xs) : xss) = (x : [h | (h : _) <- xss]) : transpose (xs : [t | (_ : t) <- xss])

-- | All ways to keep some of the elements. A list of @n@ elements has @2 ^ n@.
--
-- >>> subsequences [1, 2, 3]
-- [[],[1],[2],[1,2],[3],[1,3],[2,3],[1,2,3]]
subsequences :: [a] -> [[a]]
subsequences xs = [] : nonEmpty xs
  where
    nonEmpty [] = []
    nonEmpty (y : ys) = [y] : foldr (\zs r -> zs : (y : zs) : r) [] (nonEmpty ys)

-- | All orders of the elements, in no useful order themselves. There are very many of them.
--
-- >>> permutations [1, 2, 3]
-- [[1,2,3],[2,1,3],[3,2,1],[2,3,1],[3,1,2],[1,3,2]]
permutations :: [a] -> [[a]]
permutations xs0 = xs0 : perms xs0 []
  where
    perms [] _ = []
    perms (t : ts) is = foldr interleave (perms ts (t : is)) (permutations is)
      where
        interleave xs r = let (_, zs) = interleave' id xs r in zs
        interleave' _ [] r = (ts, r)
        interleave' f (y : ys) r =
          let (us, zs) = interleave' (f . (y :)) ys r
           in (y : us, f (t : y : us) : zs)

-- | Like 'foldl1', but evaluates each step.
foldl1' :: (a -> a -> a) -> [a] -> a
foldl1' f (x : xs) = foldl' f x xs
foldl1' _ [] = errorWithoutStackTrace "Prelude.foldl1': empty list"

-- | Like 'iterate', but evaluates each element before the next one.
iterate' :: (a -> a) -> a -> [a]
iterate' f x = let x' = f x in x' `seq` (x : iterate' f x')

-- | Builds a list from a starting value: 'Nothing' ends it, 'Just' gives an element and the
-- next value. It is the opposite of 'foldr'.
--
-- >>> unfoldr (\n -> if n == 0 then Nothing else Just (n `mod` 10, n `div` 10)) 123
-- [3,2,1]
unfoldr :: (b -> Maybe (a, b)) -> b -> [a]
unfoldr f = go
  where
    go b = case f b of
      Just (a, b') -> a : go b'
      Nothing -> []

-- | Drops elements from the end as long as they fulfil the condition.
--
-- >>> dropWhileEnd isSpace "text  "
-- "text"
dropWhileEnd :: (a -> Bool) -> [a] -> [a]
dropWhileEnd p = foldr (\x xs -> if p x && null xs then [] else x : xs) []

-- | What follows the prefix, or 'Nothing' if the list does not begin with it.
--
-- >>> stripPrefix "--" "--help"
-- Just "help"
stripPrefix :: (Eq a) => [a] -> [a] -> Maybe [a]
stripPrefix [] ys = Just ys
stripPrefix (x : xs) (y : ys) | x == y = stripPrefix xs ys
stripPrefix _ _ = Nothing

-- | Puts equal neighbours together. To group all equal elements, sort first.
--
-- >>> group "aabccc"
-- ["aa","b","ccc"]
-- >>> [(c, length g) | g@(c : _) <- group (sort "banana")]
-- [('a',3),('b',1),('n',2)]
group :: (Eq a) => [a] -> [[a]]
group = groupBy (==)

-- | Like 'group' with a condition of your own. Each element is compared with the /first/ of
-- its group, not with its neighbour.
--
-- >>> groupBy ((==) `on` even) [2, 4, 1, 3, 6]
-- [[2,4],[1,3],[6]]
groupBy :: (a -> a -> Bool) -> [a] -> [[a]]
groupBy _ [] = []
groupBy eq (x : xs) = (x : ys) : groupBy eq zs
  where
    (ys, zs) = span (eq x) xs

-- | All ends of a list, the whole list first.
--
-- >>> tails "abc"
-- ["abc","bc","c",""]
tails :: [a] -> [[a]]
-- | All beginnings of a list, the empty one first.
--
-- >>> inits "abc"
-- ["","a","ab","abc"]
inits :: [a] -> [[a]]
inits xs =
  [] : case xs of
    [] -> []
    y : ys -> map (y :) (inits ys)
tails xs =
  xs : case xs of
    [] -> []
    _ : ys -> tails ys

-- | Are the elements of the first list in the second, in this order but perhaps with others
-- between them?
--
-- >>> "hlo" `isSubsequenceOf` "hello"
-- True
isSubsequenceOf :: (Eq a) => [a] -> [a] -> Bool
-- | Does the second list begin with the first?
--
-- >>> "ab" `isPrefixOf` "abc"
-- True
isPrefixOf :: (Eq a) => [a] -> [a] -> Bool
isPrefixOf [] _ = True
isPrefixOf _ [] = False
isPrefixOf (x : xs) (y : ys) = x == y && isPrefixOf xs ys

-- | Does the second list end with the first?
--
-- >>> ".hs" `isSuffixOf` "Main.hs"
-- True
isSuffixOf :: (Eq a) => [a] -> [a] -> Bool
isSuffixOf xs ys = isPrefixOf (reverse xs) (reverse ys)

-- | Is the first list somewhere in the second, in one piece?
--
-- >>> "ell" `isInfixOf` "hello"
-- True
isInfixOf :: (Eq a) => [a] -> [a] -> Bool
isInfixOf needle hay = any (isPrefixOf needle) (tails hay)

isSubsequenceOf [] _ = True
isSubsequenceOf _ [] = False
isSubsequenceOf a@(x : a') (y : b)
  | x == y = isSubsequenceOf a' b
  | otherwise = isSubsequenceOf a b

-- | The elements that fulfil the condition, and the others.
--
-- >>> partition even [1 .. 6]
-- ([2,4,6],[1,3,5])
partition :: (a -> Bool) -> [a] -> ([a], [a])
partition p = foldr (\x ~(ts, fs) -> if p x then (x : ts, fs) else (ts, x : fs)) ([], [])

-- | The position of the first equal element, counted from 0.
--
-- >>> elemIndex 'c' "abc"
-- Just 2
elemIndex :: (Eq a) => a -> [a] -> Maybe Int
elemIndex x = findIndex (x ==)

-- | The positions of all equal elements.
elemIndices :: (Eq a) => a -> [a] -> [Int]
elemIndices x = findIndices (x ==)

-- | The position of the first element that fulfils the condition.
findIndex :: (a -> Bool) -> [a] -> Maybe Int
findIndex p = go 0
  where
    go _ [] = Nothing
    go !n (x : xs)
      | p x = Just n
      | otherwise = go (n + 1) xs

-- | The positions of all elements that fulfil the condition.
--
-- >>> findIndices isUpper "aBcD"
-- [1,3]
findIndices :: (a -> Bool) -> [a] -> [Int]
findIndices p xs = [i | (x, i) <- zip xs (enumFrom 0), p x]

-- | Like 'zip' for four lists.
zip4 :: [a] -> [b] -> [c] -> [d] -> [(a, b, c, d)]
zip4 = zipWith4 (,,,)

-- | Like 'zip' for five lists.
zip5 :: [a] -> [b] -> [c] -> [d] -> [e] -> [(a, b, c, d, e)]
zip5 = zipWith5 (,,,,)

-- | Like 'zipWith' for four lists.
zipWith4 :: (a -> b -> c -> d -> e) -> [a] -> [b] -> [c] -> [d] -> [e]
zipWith4 z (a : as) (b : bs) (c : cs) (d : ds) = z a b c d : zipWith4 z as bs cs ds
zipWith4 _ _ _ _ _ = []

-- | Like 'zipWith' for five lists.
zipWith5 :: (a -> b -> c -> d -> e -> f) -> [a] -> [b] -> [c] -> [d] -> [e] -> [f]
zipWith5 z (a : as) (b : bs) (c : cs) (d : ds) (e : es) = z a b c d e : zipWith5 z as bs cs ds es
zipWith5 _ _ _ _ _ _ = []

-- | Like 'unzip' for four lists.
unzip4 :: [(a, b, c, d)] -> ([a], [b], [c], [d])
unzip4 = foldr (\(a, b, c, d) ~(as, bs, cs, ds) -> (a : as, b : bs, c : cs, d : ds)) ([], [], [], [])

-- | Keeps only the first of equal elements. Every element is compared with all that were
-- kept, which is slow for long lists. If the order does not matter, a 'Set' is faster.
--
-- >>> nub [3, 1, 3, 2, 1]
-- [3,1,2]
nub :: (Eq a) => [a] -> [a]
nub = nubBy (==)

-- | Like 'nub' with a comparison of your own.
nubBy :: (a -> a -> Bool) -> [a] -> [a]
nubBy eq l = go l []
  where
    go [] _ = []
    go (y : ys) xs
      | seen y xs = go ys xs
      | otherwise = y : go ys (y : xs)
    seen _ [] = False
    seen y (x : xs) = x `eq` y || seen y xs

-- | Removes the first equal element, if there is one.
--
-- >>> delete 'a' "banana"
-- "bnana"
delete :: (Eq a) => a -> [a] -> [a]
delete = deleteBy (==)

-- | Like 'delete' with a comparison of your own.
deleteBy :: (a -> a -> Bool) -> a -> [a] -> [a]
deleteBy _ _ [] = []
deleteBy eq x (y : ys) = if x `eq` y then ys else y : deleteBy eq x ys

-- | Like '(\\)' with a comparison of your own.
deleteFirstsBy :: (a -> a -> Bool) -> [a] -> [a] -> [a]
deleteFirstsBy eq = foldl (flip (deleteBy eq))

-- | Removes each element of the second list once from the first.
--
-- >>> [1, 2, 3, 2] \\ [2, 3]
-- [1,2]
(\\) :: (Eq a) => [a] -> [a] -> [a]
(\\) = foldl (flip delete)

-- | The first list and those elements of the second that are not in it. For large ones use a
-- 'Set'.
--
-- >>> [1, 2] `union` [2, 3, 3]
-- [1,2,3]
union :: (Eq a) => [a] -> [a] -> [a]
union = unionBy (==)

-- | Like 'union' with a comparison of your own.
unionBy :: (a -> a -> Bool) -> [a] -> [a] -> [a]
unionBy eq xs ys = xs ++ foldl (flip (deleteBy eq)) (nubBy eq ys) xs

-- | The elements of the first list that are also in the second. For large ones use a 'Set'.
--
-- >>> [1, 2, 2, 3] `intersect` [2, 3, 4]
-- [2,2,3]
intersect :: (Eq a) => [a] -> [a] -> [a]
intersect = intersectBy (==)

-- | Like 'intersect' with a comparison of your own.
intersectBy :: (a -> a -> Bool) -> [a] -> [a] -> [a]
intersectBy _ [] _ = []
intersectBy _ _ [] = []
intersectBy eq xs ys = [x | x <- xs, any (eq x) ys]

-- | Puts an element in front of the first one that is larger. A sorted list stays sorted.
--
-- >>> insert 3 [1, 2, 4, 5]
-- [1,2,3,4,5]
insert :: (Ord a) => a -> [a] -> [a]
insert = insertBy compare

-- | Like 'insert' with a comparison of your own.
insertBy :: (a -> a -> Ordering) -> a -> [a] -> [a]
insertBy _ x [] = [x]
insertBy cmp x ys@(y : ys') = case cmp x y of
  GT -> y : insertBy cmp x ys'
  _ -> x : ys

-- | Sorts from the smallest to the largest. Equal elements keep their order.
--
-- >>> sort [3, 1, 2]
-- [1,2,3]
-- >>> sortBy (comparing Down) [3, 1, 2]
-- [3,2,1]
sort :: (Ord a) => [a] -> [a]
sort = sortBy compare

-- | Sorts by something computed from each element, which is computed only once.
--
-- >>> sortOn length ["ccc", "a", "bb"]
-- ["a","bb","ccc"]
sortOn :: (Ord b) => (a -> b) -> [a] -> [a]
sortOn f = map snd . sortBy (comparing fst) . map (\x -> let y = f x in y `seq` (y, x))

-- Merges ascending and descending runs, bottom up.

-- | Sorts with a comparison of your own. Equal elements keep their order.
--
-- >>> sortBy (comparing snd) [(1, 'b'), (2, 'a')]
-- [(2,'a'),(1,'b')]
sortBy :: (a -> a -> Ordering) -> [a] -> [a]
sortBy cmp = mergeAll . sequences
  where
    gt a b = case cmp a b of GT -> True; _ -> False
    sequences (a : b : xs)
      | a `gt` b = descending b [a] xs
      | otherwise = ascending b (a :) xs
    sequences xs = [xs]
    descending a as (b : bs) | a `gt` b = descending b (a : as) bs
    descending a as bs = (a : as) : sequences bs
    ascending a as (b : bs) | not (a `gt` b) = ascending b (\ys -> as (a : ys)) bs
    ascending a as bs = let x = as [a] in x `seq` (x : sequences bs)
    mergeAll [x] = x
    mergeAll xs = mergeAll (mergePairs xs)
    mergePairs (a : b : xs) = let x = merge a b in x `seq` (x : mergePairs xs)
    mergePairs xs = xs
    merge as@(a : as') bs@(b : bs')
      | a `gt` b = b : merge as bs'
      | otherwise = a : merge as' bs
    merge [] bs = bs
    merge as [] = as

-- | Like 'length' with a result of any number type. It is slower.
genericLength :: (Num i) => [a] -> i
genericLength [] = 0
genericLength (_ : l) = 1 + genericLength l

-- | Like 'take' for any type of whole numbers.
genericTake :: (Integral i) => i -> [a] -> [a]
genericTake n _ | n <= 0 = []
genericTake _ [] = []
genericTake n (x : xs) = x : genericTake (n - 1) xs

-- | Like 'drop' for any type of whole numbers.
genericDrop :: (Integral i) => i -> [a] -> [a]
genericDrop n xs | n <= 0 = xs
genericDrop _ [] = []
genericDrop n (_ : xs) = genericDrop (n - 1) xs

-- | Like 'splitAt' for any type of whole numbers.
genericSplitAt :: (Integral i) => i -> [a] -> ([a], [a])
genericSplitAt n xs = (genericTake n xs, genericDrop n xs)

-- | Like '(!!)' for any type of whole numbers.
genericIndex :: (Integral i) => [a] -> i -> a
genericIndex (x : _) 0 = x
genericIndex (_ : xs) n
  | n > 0 = genericIndex xs (n - 1)
  | otherwise = errorWithoutStackTrace "List.genericIndex: negative index."
genericIndex _ _ = errorWithoutStackTrace "List.genericIndex: index too large."

-- | Like 'replicate' for any type of whole numbers.
genericReplicate :: (Integral i) => i -> a -> [a]
genericReplicate n x = genericTake n (repeat x)

-- | Like 'zip' for six lists.
zip6 :: [a] -> [b] -> [c] -> [d] -> [e] -> [f] -> [(a, b, c, d, e, f)]
zip6 = zipWith6 (,,,,,)

-- | Like 'zip' for seven lists.
zip7 :: [a] -> [b] -> [c] -> [d] -> [e] -> [f] -> [g] -> [(a, b, c, d, e, f, g)]
zip7 = zipWith7 (,,,,,,)

-- | Like 'zipWith' for six lists.
zipWith6 :: (a -> b -> c -> d -> e -> f -> g) -> [a] -> [b] -> [c] -> [d] -> [e] -> [f] -> [g]
zipWith6 z (a : as) (b : bs) (c : cs) (d : ds) (e : es) (f : fs) = z a b c d e f : zipWith6 z as bs cs ds es fs
zipWith6 _ _ _ _ _ _ _ = []

-- | Like 'zipWith' for seven lists.
zipWith7 :: (a -> b -> c -> d -> e -> f -> g -> h) -> [a] -> [b] -> [c] -> [d] -> [e] -> [f] -> [g] -> [h]
zipWith7 z (a : as) (b : bs) (c : cs) (d : ds) (e : es) (f : fs) (g : gs) = z a b c d e f g : zipWith7 z as bs cs ds es fs gs
zipWith7 _ _ _ _ _ _ _ _ = []

-- | Like 'unzip' for five lists.
unzip5 :: [(a, b, c, d, e)] -> ([a], [b], [c], [d], [e])
unzip5 = foldr (\(a, b, c, d, e) ~(as, bs, cs, ds, es) -> (a : as, b : bs, c : cs, d : ds, e : es)) ([], [], [], [], [])

-- | Like 'unzip' for six lists.
unzip6 :: [(a, b, c, d, e, f)] -> ([a], [b], [c], [d], [e], [f])
unzip6 = foldr (\(a, b, c, d, e, f) ~(as, bs, cs, ds, es, fs) -> (a : as, b : bs, c : cs, d : ds, e : es, f : fs)) ([], [], [], [], [], [])

-- | Like 'unzip' for seven lists.
unzip7 :: [(a, b, c, d, e, f, g)] -> ([a], [b], [c], [d], [e], [f], [g])
unzip7 = foldr (\(a, b, c, d, e, f, g) ~(as, bs, cs, ds, es, fs, gs) -> (a : as, b : bs, c : cs, d : ds, e : es, f : fs, g : gs)) ([], [], [], [], [], [], [])
