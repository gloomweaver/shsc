-- Also with -O.
{-# LANGUAGE RankNTypes #-}
-- A parser that is a function with two continuations, under a state monad: functions that
-- return functions, with bindings in between.
module Main (main) where

import Data.Char (isDigit, isSpace)
import Debug.Trace (trace)

newtype P a = P { runP :: forall r. String -> Int -> (a -> String -> Int -> r) -> (Int -> r) -> r }

instance Functor P where
  fmap f (P p) = P (\s n ok no -> p s n (ok . f) no)
instance Applicative P where
  pure x = P (\s n ok _ -> ok x s n)
  mf <*> mx = mf >>= \f -> fmap f mx
instance Monad P where
  m >>= k = P (\s n ok no -> runP m s n (\a s' n' -> runP (k a) s' n' ok no) no)
  {-# INLINE (>>=) #-}

newtype S s m a = S { runS :: s -> m (a, s) }

instance Functor m => Functor (S s m) where
  fmap f m = S (\s -> fmap (\(a, t) -> (f a, t)) (runS m s))
  {-# INLINE fmap #-}
instance Monad m => Applicative (S s m) where
  pure a = S (\s -> return (a, s))
  {-# INLINE pure #-}
  mf <*> mx = S (\s -> runS mf s >>= \(f, t) -> runS mx t >>= \(x, u) -> return (f x, u))
  {-# INLINE (<*>) #-}
instance Monad m => Monad (S s m) where
  m >>= k = S (\s -> runS m s >>= \(a, t) -> runS (k a) t)
  {-# INLINE (>>=) #-}

type Parser = S [String] P

lift' :: P a -> Parser a
lift' p = S (\s -> fmap (\a -> (a, s)) p)

satisfy :: (Char -> Bool) -> P Char
satisfy f = P go
  where go (c : cs) n ok _ | f c = ok c cs (n + 1)
        go _ n _ no = no n

orElse :: Parser a -> Parser a -> Parser a
orElse a b = S (\s -> P (\t n ok no -> runP (runS a s) t n ok (\m -> if m > n then no m else runP (runS b s) t n ok no)))

many', some' :: Parser a -> Parser [a]
many' p = some' p `orElse` pure []
some' p = do { x <- p; xs <- many' p; pure (x : xs) }

note :: String -> Parser ()
note w = S (\s -> pure ((), w : s))

token :: Parser a -> Parser a
token p = do
  x <- p
  sp <- many' (lift' (satisfy isSpace))
  if length sp > 1 then note ("wide " ++ show (length sp)) else pure ()
  pure x

sym :: Char -> Parser Char
sym c = token (lift' (satisfy (== c)))

number :: Parser Int
number = token (read <$> some' (lift' (satisfy isDigit)))

expr, term, atom :: Parser Int
expr = do { t <- term; rest t }
  where rest a = (do { _ <- sym '+'; b <- term; rest (a + b) }) `orElse` (do { _ <- sym '-'; b <- term; rest (a - b) }) `orElse` pure a
term = do { t <- atom; rest t }
  where rest a = (do { _ <- sym '*'; b <- atom; rest (a * b) }) `orElse` pure a
atom = number `orElse` (do { _ <- sym '('; e <- expr; _ <- sym ')'; pure e })

parse :: String -> Either Int (Int, String, [String])
parse t = runP (runS expr []) t 0 (\(a, s) r _ -> Right (a, r, s)) Left

-- Work between the parameters is done once.
costly :: Int -> Int -> Int
costly a = let b = trace "once" (sum [1 .. a]) in \c -> b + c
{-# NOINLINE costly #-}

-- Boxes and pairs that are given back as they came.
data T = T !Int Int deriving Show
back :: Bool -> T -> (T, Int)
back b t = case t of T x y -> if b then (T x y, y) else (T y x, x)
{-# NOINLINE back #-}
other :: Either Int Bool -> Either Int Char
other e = case e of { Left n -> Left n; Right b -> Right (if b then 'y' else 'n') }
{-# NOINLINE other #-}

pick :: (Char -> a) -> (a -> Bool) -> String -> Maybe a
pick f p s = case s of { c : _ | p (f c) -> Just (f c); _ -> Nothing }
{-# INLINE pick #-}
pickC :: (Char -> Bool) -> String -> Maybe Char
pickC = pick id

main :: IO ()
main = do
  mapM_ (print . parse) ["1+2*3", "(1 +  2) * 3 - 4", "2*(3+4", "", "7 7", "10-3-  2"]
  let f = costly 10
  print (map f [1, 2, 3])
  print (map (\b -> back b (T 3 4)) [True, False])
  print (other (Left 3), map other [Right True, Right False])
  print (pickC isDigit "1a", pickC isDigit "a1", pickC isDigit "")
