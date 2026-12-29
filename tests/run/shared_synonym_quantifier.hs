{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ViewPatterns #-}

import Data.Kind (Type)

newtype S s m a = S (s -> m (a, s))

type Step m s t = s -> m t

type Any s t = forall m. (Monad m) => Step (S Int m) s t

type Id = (Maybe :: Type -> Type)

one :: Any Int Int
one n = S (\s -> return (n + s, s + 1))

pick :: [Step m s t] -> Step m s t
pick = head

twice :: Any Int Int
twice = pick [local, one, twice]
  where
    local :: Any Int Int
    local n = if n > 3 then one n else twice (n + 1)

ends :: [String] -> Bool
ends [length -> 0, reverse -> 'x' : _] = True
ends _ = False

main :: IO ()
main = do
  case twice 1 of { S f -> f 10 >>= print }
  print (Just 1 :: Id Int)
  print (map ends [["", "abx"], ["a", "x"], []])
