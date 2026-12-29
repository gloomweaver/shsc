{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeFamilies #-}

class Stream s where
  type Token s
  type Tokens s
  toChunk :: Proxy s -> [Token s] -> Tokens s
  size :: s -> Int
  empty :: Tokens s -> s -> Bool
  hidden :: [Token s] -> (Tokens s, [s])
  default hidden :: (Tokens s ~ [Token s]) => [Token s] -> (Tokens s, [s])
  hidden l = (l, [])
  default toChunk :: (Tokens s ~ [Token s]) => Proxy s -> [Token s] -> Tokens s
  toChunk _ l = l
  empty _ s = size s == 0

data Proxy a = Proxy

newtype Toks t = Toks [t]

instance (Ord t) => Stream (Toks t) where
  type Token (Toks t) = t
  type Tokens (Toks t) = [t]
  size (Toks l) = length l

main :: IO ()
main = do
  print (toChunk (Proxy :: Proxy (Toks Int)) [1, 2, 3])
  print (empty "" (Toks "x"))
