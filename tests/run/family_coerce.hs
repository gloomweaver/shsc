{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

import Control.Monad.ST
import Data.Coerce
import Data.STRef

data family MV s a

class M v a where
  len :: v s a -> Int
  new :: Int -> a -> ST s (v s a)

data Cx a = a :+ a

newtype instance MV s Int = MI (STRef s Int)

newtype instance MV s (Cx a) = MC (MV s (a, a))

data instance MV s (a, b) = MP (MV s a) (MV s b)

class (M MV a) => U a

instance M MV Int where len _ = 1; new _ x = MI <$> newSTRef x

instance U Int

instance (U a, U b) => U (a, b)

instance (U a, U b) => M MV (a, b) where len (MP a b) = len a + len b; new n (a, b) = MP <$> new n a <*> new n b

instance (U a) => M MV (Cx a) where
  len = coerce $ len @MV @(a, a)
  new n (a :+ b) = coerce $ new @MV @(a, a) n (a, b)

main :: IO ()
main = print (runST go)

go :: forall s. ST s Int
go = new 3 (1 :+ (2 :: Int)) >>= \v -> return (len (v :: MV s (Cx Int)))

data As a b = As b

newtype instance MV s (As a b) = MA (MV s b)

instance (M MV b) => M MV (As a b) where
  len = coerce $ len @MV @b
  new = \n (As x) -> coerce $ new @MV @b n x
