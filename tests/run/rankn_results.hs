{-# LANGUAGE RankNTypes #-}

import Data.Functor.Const
-- Quantifiers in the result of a function, as in `Int -> Lens s a`.
import Data.Functor.Identity

type Lens s t a b = forall f. (Functor f) => (a -> f b) -> s -> f t

type Lens' s a = Lens s s a a

lens :: (s -> a) -> (s -> b -> t) -> Lens s t a b
lens g s f x = s x <$> f (g x)

_1 :: Lens (a, c) (b, c) a b
_1 f (a, c) = (\b -> (b, c)) <$> f a

class At m where at :: Int -> Lens' (m a) (Maybe a)

instance At [] where at n f l = (\r -> case r of Nothing -> l; Just v -> take n l ++ v : drop (n + 1) l) <$> f (if n < length l then Just (l !! n) else Nothing)

view :: Lens s t a b -> s -> a
view l s = getConst (l Const s)

over :: Lens s t a b -> (a -> b) -> s -> t
over l f = runIdentity . l (Identity . f)

cloneTwice :: Lens' s a -> Lens' a b -> Lens' s b
cloneTwice a b = a . b

newtype C r a = C {runC :: forall x. (a -> r x) -> r x}

sh :: Bool -> forall a. (Show a) => a -> forall b. (Show b) => b -> String
sh c a b = if c then show a else show b

main = do
  print (view (at 1) [1, 2, 3], over (at 1) (fmap (* 10)) [1, 2, 3], view (cloneTwice _1 _1) ((1, 2), 3))
  print (over (lens fst (\(_, b) c -> (c, b))) show (1, 2))
  putStrLn (sh True 1 'c' ++ sh False 1 'c')
  print (runC (C (\k -> k 3)) Just, map (sh True 'x') [1, 2])
