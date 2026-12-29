-- | Maps from keys to values. Most names clash with those of lists, so the module is mostly
-- imported like this:
--
-- > import Data.Map (Map)
-- > import qualified Data.Map as Map
--
-- Values are kept unevaluated. For numbers and other small values "Data.Map.Strict" is the
-- better choice; the type is the same.
module Data.Map (module Data.Map.Lazy, insertWith') where

import Data.Map.Lazy
import qualified Data.Map.Strict as S
import Prelude (Ord)

-- | An old name for the 'insertWith' of "Data.Map.Strict".
insertWith' :: (Ord k) => (a -> a -> a) -> k -> a -> Map k a -> Map k a
insertWith' = S.insertWith
