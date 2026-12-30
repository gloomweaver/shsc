{-# LANGUAGE CPP #-}
module Main where
#define RENAME(_old, _new) \
{-# INLINE _old #-}; \
_old = _new'
new' :: Int -> Int
new' = (+ 1)
older :: Int -> Int
RENAME(older,new)
main :: IO ()
main = print (older 3)
