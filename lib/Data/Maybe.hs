-- | Values that may be missing.
module Data.Maybe (Maybe (..), maybe, isJust, isNothing, fromJust, fromMaybe, listToMaybe, maybeToList, catMaybes, mapMaybe) where

-- | Is there no value?
isNothing :: Maybe a -> Bool
-- | Is there a value?
isJust :: Maybe a -> Bool
isJust (Just _) = True
isJust _ = False
isNothing Nothing = True
isNothing _ = False

-- | The value in a 'Just'. It fails for 'Nothing', so a pattern or 'fromMaybe' is safer.
fromJust :: Maybe a -> a
fromJust (Just x) = x
fromJust Nothing = error "Maybe.fromJust: Nothing"

-- | The value, or the given one if there is none.
--
-- >>> fromMaybe 0 (Just 5)
-- 5
-- >>> fromMaybe 0 Nothing
-- 0
fromMaybe :: a -> Maybe a -> a
fromMaybe d Nothing = d
fromMaybe _ (Just x) = x

-- | The first element of a list, if there is one.
--
-- >>> listToMaybe [1, 2]
-- Just 1
listToMaybe :: [a] -> Maybe a
listToMaybe [] = Nothing
listToMaybe (x : _) = Just x

-- | A list with one element or none.
maybeToList :: Maybe a -> [a]
maybeToList Nothing = []
maybeToList (Just x) = [x]

-- | All values that are there.
--
-- >>> catMaybes [Just 1, Nothing, Just 3]
-- [1,3]
catMaybes :: [Maybe a] -> [a]
catMaybes ms = [x | Just x <- ms]

-- | Applies a function to every element and keeps the results that are there.
--
-- >>> mapMaybe readMaybe ["1", "x", "3"] :: [Int]
-- [1,3]
mapMaybe :: (a -> Maybe b) -> [a] -> [b]
mapMaybe _ [] = []
mapMaybe f (x : xs) = case f x of
  Nothing -> mapMaybe f xs
  Just y -> y : mapMaybe f xs
