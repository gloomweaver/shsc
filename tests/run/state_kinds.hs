{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

module Main where

-- Code for any kind of state token, used for a pure one, `IO` and `ST`.
import Control.Monad.ST
import Data.Void (Void)
import GHC.Exts
import GHC.IO (IO (..))
import GHC.ST (ST (..))

type Res# (st :: ZeroBitType) e a = (# st, ResI# e a #)

type ResI# e a = (# (# a, Int# #) | (# #) | (# e #) #)

pattern OK# :: (st :: ZeroBitType) -> a -> Int# -> Res# st e a
pattern OK# st a s = (# st, (# (# a, s #) | | #) #)

pattern Fail# :: (st :: ZeroBitType) -> Res# st e a
pattern Fail# st = (# st, (# | (# #) | #) #)

pattern Err# :: (st :: ZeroBitType) -> e -> Res# st e a
pattern Err# st e = (# st, (# | | (# e #) #) #)

{-# COMPLETE OK#, Fail#, Err# #-}

newtype P (st :: ZeroBitType) e a = P {runP# :: [Int] -> Int# -> st -> Res# st e a}

type Pure = P (Proxy# Void)

type PIO = P (State# RealWorld)

type PST s = P (State# s)

instance Functor (P st e) where
  fmap f (P g) =
    P
      ( \xs n st -> case g xs n st of
          OK# st' a n' -> let !b = f a in OK# st' b n'
          Fail# st' -> Fail# st'
          Err# st' e -> Err# st' e
      )

instance Applicative (P st e) where
  pure a = P (\_ n st -> OK# st a n)
  P f <*> P g =
    P
      ( \xs n st -> case f xs n st of
          OK# st1 h n1 -> case g xs n1 st1 of
            OK# st2 a n2 -> OK# st2 (h a) n2
            Fail# st2 -> Fail# st2
            Err# st2 e -> Err# st2 e
          Fail# st1 -> Fail# st1
          Err# st1 e -> Err# st1 e
      )

instance Monad (P st e) where
  P f >>= k =
    P
      ( \xs n st -> case f xs n st of
          OK# st1 a n1 -> runP# (k a) xs n1 st1
          Fail# st1 -> Fail# st1
          Err# st1 e -> Err# st1 e
      )

next :: P st e Int
next =
  P
    ( \xs n st -> case drop (I# n) xs of
        x : _ -> OK# st x (n +# 1#)
        [] -> Fail# st
    )
{-# NOINLINE next #-}

failure :: e -> P st e a
failure e = P (\_ _ st -> Err# st e)

orElse :: P st e a -> P st e a -> P st e a
orElse (P f) (P g) =
  P
    ( \xs n st -> case f xs n st of
        Fail# st' -> g xs n st'
        r -> r
    )

many' :: P st e a -> P st e [a]
many' p = ((:) <$> p <*> many' p) `orElse` pure []

io :: IO a -> PIO e a
io (IO f) = P (\_ n s -> case f s of (# s', a #) -> OK# s' a n)

result :: (Show a) => ResI# String a -> String
result (# (# a, n #) | | #) = "ok " ++ show a ++ " at " ++ show (I# n)
result (# | (# #) | #) = "fail"
result (# | | (# e #) #) = "error " ++ e

runPure :: (Show a) => Pure String a -> [Int] -> String
runPure (P f) xs = case f xs 0# proxy# of (# _, r #) -> result r

runPIO :: (Show a) => PIO String a -> [Int] -> IO String
runPIO (P f) xs = IO (\s -> case f xs 0# s of (# s', r #) -> (# s', result r #))

runPST :: (Show a) => (forall s. PST s String a) -> [Int] -> String
runPST p xs = runST (ST (\s -> case runP# p xs 0# s of (# s', r #) -> (# s', result r #)))

two :: P st String (Int, Int)
two = do
  a <- next
  b <- next
  if a > b then failure ("falls at " ++ show a) else pure (a, b)

main :: IO ()
main = do
  putStrLn (runPure two [1, 2, 3])
  putStrLn (runPure two [2, 1])
  putStrLn (runPure two [1])
  putStrLn (runPure (many' two) [1, 2, 3, 4, 5])
  putStrLn (runPST (many' two) [1, 2, 3, 4])
  putStrLn (runPST (many' two) [1, 2, 4, 3])
  r <- runPIO (many' (two >>= \x -> io (print x) >> pure (fst x))) [5, 6, 7, 8]
  putStrLn r
