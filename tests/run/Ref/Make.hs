module Ref.Make (Ref (..), make) where

import qualified Control.Monad.ST as S
import Data.STRef

newtype Ref s = Ref (STRef s Int)

-- Too much to be put in the place of a call.
make :: S.ST s (Ref s)
make = do
  r <- newSTRef 0
  up r 10
  up r (-3)
  up r (-3)
  up r (-3)
  return (Ref r)
  where
    up r n = do
      x <- readSTRef r
      if x > 100 then writeSTRef r 0 else return ()
      if x < -100 then writeSTRef r 0 else return ()
      writeSTRef r (x + n)
