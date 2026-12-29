{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}

import Control.Monad.Fix
import Data.IORef
import Data.Kind (Constraint, Type)

data Node = Node Int (IORef Node)

-- | Two nodes that point to each other.
ring :: IO Node
ring = mdo
  a <- newIORef (Node 1 b)
  putStrLn "a"
  b <- newIORef (Node 2 a)
  let n = 3 + m
      m = 4 :: Int
  print n
  return (Node 0 a)

walk :: Int -> Node -> IO [Int]
walk 0 _ = return []
walk k (Node n r) = (n :) <$> (readIORef r >>= walk (k - 1))

evens :: Maybe ([Int], Int)
evens = do
  rec xs <- Just (0 : map (+ 1) ys)
      ys <- Just (take 4 (map (* 2) xs))
      let z = length ys
  k <- Just z
  return (xs, k)

data Stream = Stream {start :: Int, rest :: Maybe Stream}

-- | A field without a value uses the variable, also one that comes later.
stream :: IO Stream
stream = mdo
  start <- return 7
  let s = Stream {start, rest}
  rest <- return (Just s {start = 8})
  return s

starts :: Stream -> [Int]
starts Stream {start, rest} = start : maybe [] starts rest

one :: [Int]
one = map (sum . take 3) (mdo xs <- [1 : xs, 2 : xs]; return xs)

-- | An equality that waits for its second type.
class (c a) => Holds (c :: Type -> Constraint) a

instance (c a) => Holds c a

same :: forall a. (Holds ((~) Int) a) => a -> Int
same x = x + 1

size :: Maybe Int -> Int -> String
size m k = case m of
             Just n | n > k
                       -> case (n, k) of
                         (1, _) -> "one"
                         (_, 0) -> "zero"
                         | n < 0 -> "less"
             _ -> "other"

main :: IO ()
main = do
  stream >>= print . take 3 . starts
  ring >>= walk 6 >>= print
  print evens
  print one
  print (same 4)
  putStrLn (size (Just 3) 0 ++ size Nothing 1)
