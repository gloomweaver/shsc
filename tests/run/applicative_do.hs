{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE RecordWildCards #-}

module Main where

import Control.Applicative

-- Only an Applicative: it collects all errors.
newtype V a = V (Either [String] a) deriving (Show)

instance Functor V where
  fmap f (V e) = V (fmap f e)

instance Applicative V where
  pure = V . Right
  V (Left a) <*> V (Left b) = V (Left (a ++ b))
  V (Left a) <*> _ = V (Left a)
  V (Right f) <*> V r = V (fmap f r)

bad :: String -> V a
bad s = V (Left [s])

good :: a -> V a
good = pure

one :: V Int
one = do
  x <- good 1
  y <- bad "y" :: V Int
  _ <- good 'c'
  bad "nothing"
  z <- bad "z"
  pure (x + y + z)

data R = R {a :: Int, b :: String} deriving (Show)

record :: V R
record = do
  a <- good 3
  b <- good "x"
  return R {..}

-- The type is inferred, without a Monad.
swapped p q = do
  x <- p
  y <- q
  return $ (y, x)

mapped :: (Functor f) => f a -> f (a, a)
mapped m = do
  x <- m
  pure (x, x)

lazily :: (Functor f) => f (a, b) -> f a
lazily m = do
  ~(x, _) <- m
  return x

zips :: ZipList (Int, Char)
zips = do
  n <- ZipList [1 ..]
  c <- ZipList "abc"
  pure (n, c)

-- Some statements need others: this has to be a Monad.
chained :: IO String
chained = do
  l <- "a" <$ putStrLn "first"
  m <- (l ++ "b") <$ putStrLn "second"
  let k = m ++ m
  n <- "c" <$ putStrLn "third"
  putStrLn (l ++ m ++ n)
  pure (k ++ n)

inner :: V (Int, Int)
inner = do
  let two = 2
  p <- do
    q <- good two
    r <- bad "in"
    pure (q + r)
  s <- bad "out"
  pure (p, s)

failing :: Maybe Int
failing = do
  Just x <- Just Nothing
  y <- Just 2
  pure (x + y)

main :: IO ()
main = do
  print one
  print record
  print (swapped (Just 1) (Just 'c'))
  print (swapped (good 1) (good 'c'))
  print (mapped [1, 2])
  print (lazily [(1, 'a'), (2, 'b')])
  print zips
  chained >>= putStrLn
  print inner
  print failing
