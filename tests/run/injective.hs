{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE TypeFamilyDependencies #-}
{-# LANGUAGE UndecidableInstances #-}

import Data.Kind (Type)

type family Swap a = r | r -> a where
  Swap Int = Bool
  Swap Bool = Int
  Swap [a] = Maybe a

class Name a where name :: a -> String

instance Name Int where name _ = "Int"

instance Name Bool where name _ = "Bool"

instance (Name a) => Name [a] where name l = "list of " ++ name (head l)

inner :: (Name a, Def a) => Swap a -> String
inner s = name (back s)

class Def a where back :: Swap a -> a

instance Def Int where back _ = 0

instance Def Bool where back _ = False

instance (Def a) => Def [a] where back _ = [undefined]

class (Monad m) => Store f m where
  type Cell f m = (g :: Type) | g -> f
  fresh :: f -> m (Cell f m)
  freeze :: Cell f m -> m f

newtype Box = Box Int deriving (Show)

newtype BoxIO = BoxIO Int

instance Store Box IO where
  type Cell Box IO = BoxIO
  fresh (Box n) = return (BoxIO (n + 1))
  freeze (BoxIO n) = return (Box (n * 2))

twice :: (Store f m) => Cell f m -> m f
twice c = do
  x <- freeze c
  c' <- fresh x
  freeze c'

class (Monad m) => MP e m | m -> e where look :: m e

class (MP e m) => Dbg e m where dbg :: (Show a) => a -> m a -> m a

instance MP () IO where look = return ()

instance Dbg () IO where dbg a m = print a >> m

both :: (Dbg e m, Show a) => a -> m a -> m a
both a m = dbg a (dbg a m)

main :: IO ()
main = do
  putStrLn (inner True)
  putStrLn (inner (3 :: Int))
  putStrLn (inner (Just True) `seq` "ok")
  freeze (BoxIO 4) >>= print
  twice (BoxIO 5) >>= print
  both 'x' (return 'y') >>= print
