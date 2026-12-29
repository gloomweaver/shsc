{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE KindSignatures #-}

import Control.Monad.Trans.Class
import Control.Monad.Trans.State.Strict

class (Monad m) => Logs m where
  say :: String -> m ()

instance Logs IO where say = putStrLn . ("log: " ++)

class Two (p :: * -> * -> *) where two :: a -> b -> p a b

instance Two (,) where two = (,)

newtype R g m a = R {unR :: StateT g m a}
  deriving (Functor, Applicative, Monad, MonadTrans)

newtype App a = App {runApp :: IO a} deriving (Functor, Applicative, Monad, Logs)

newtype Pair a b = Pair (a, b) deriving (Show, Two)

step :: R Int IO Int
step = do
  n <- R get
  lift (print n)
  R (put (n + 1))
  pure (n * 2)

main :: IO ()
main = do
  evalStateT (unR (step >> step)) 1 >>= print
  runApp (say "hi" >> say "there")
  print (two 'a' True :: Pair Char Bool)
