{-# LANGUAGE AllowAmbiguousTypes, FunctionalDependencies, KindSignatures, RankNTypes, ScopedTypeVariables, FlexibleContexts, TypeApplications #-}

-- Instances from values: a function that takes an instance of a class with one method is
-- cast to one that takes the method.
import Data.Kind (Type)
import Data.Proxy
import Unsafe.Coerce

class Reifies s a | s -> a where
  reflect :: proxy s -> a

newtype Magic a r = Magic (forall (s :: Type). (Reifies s a) => Proxy s -> r)

reify :: forall a r. a -> (forall (s :: Type). (Reifies s a) => Proxy s -> r) -> r
reify a k = unsafeCoerce (Magic k :: Magic a r) (const a) Proxy
{-# NOINLINE reify #-}

class Given a where
  given :: a

newtype Gift a r = Gift ((Given a) => r)

give :: forall a r. a -> ((Given a) => r) -> r
give a k = unsafeCoerce (Gift k :: Gift a r) a
{-# NOINLINE give #-}

newtype Mod s = Mod Int

instance (Reifies s Int) => Show (Mod s) where
  show m@(Mod n) = show (n `mod` reflect m) ++ " mod " ++ show (reflect m)

instance (Reifies s Int) => Num (Mod s) where
  Mod a + Mod b = norm (a + b)
  Mod a * Mod b = norm (a * b)
  abs = id
  signum = id
  negate (Mod a) = norm (negate a)
  fromInteger = norm . fromInteger

norm :: forall s. (Reifies s Int) => Int -> Mod s
norm n = Mod (n `mod` reflect (Proxy :: Proxy s))

data Render b = Render {number :: Int -> b, text :: forall l. (Show l) => Int -> l -> b}

two :: forall s b. (Reifies s (Render b)) => Proxy s -> (b, b)
two p = (number (reflect p) 3, text (reflect p) 4 'c')

main :: IO ()
main = do
  print (reify (5 :: Int) reflect)
  putStrLn (reify (7 :: Int) (\(_ :: Proxy s) -> show (sum [3, 4, 5 * 6 :: Mod s])))
  print (reify (Render show (\n l -> show n ++ show l)) two)
  putStrLn (give "ab" (given ++ given))
  print (give (1 :: Int) (given + (2 :: Int)), give 'x' (Just (given :: Char)))
