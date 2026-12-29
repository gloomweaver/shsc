{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

-- With OverloadedStrings a literal that is a list has characters in it, whatever else is
-- known; and selectors of fields with quantifiers and contexts of their own.
module Main where

both :: [a] -> [b] -> (Int, [a], [b])
both x y = (length x + length y, x, y)

class (Monad m) => Stream s m t where
  uncons :: s -> m (Maybe (t, s))

instance (Monad m) => Stream [a] m a where
  uncons [] = pure Nothing
  uncons (x : xs) = pure (Just (x, xs))

newtype Parser s u m a = Parser {runParser :: u -> s -> m (Maybe (a, u))}

data Macro = Macro
  { name :: String,
    parser :: forall st m s. (Stream s m Char) => Parser s st m String,
    shown :: forall b a. (Show a, Num b, Show b) => a -> b -> String
  }

one :: Macro
one =
  Macro
    { name = "one",
      parser = Parser (\u s -> fmap (\(c, _) -> ([c], u)) <$> uncons s),
      shown = \a b -> show a ++ show (b + 1)
    }

main :: IO ()
main = do
  print (both "ab" "c")
  print (concat [[], "x"])
  let late s = [s, []]
  print (map (map succ) (late "abc"))
  print (null ("" ++ []))
  mapM_ (print . fst) (zip ("xy" ++ []) [1 :: Int ..])
  r <- runParser (parser one) 'u' ("hello" :: String)
  print (r, name one)
  putStrLn (shown one 'c' (2 :: Int) ++ shown one (Just True) (1.5 :: Double))
