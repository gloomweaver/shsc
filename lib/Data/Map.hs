module Data.Map (module Data.Map.Lazy, insertWith') where

import Data.Map.Lazy
import qualified Data.Map.Strict as S
import Prelude (Ord)

insertWith' :: (Ord k) => (a -> a -> a) -> k -> a -> Map k a -> Map k a
insertWith' = S.insertWith
