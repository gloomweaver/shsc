{-# LANGUAGE RankNTypes #-}

-- Selectors of fields with quantifiers and contexts of their own.
newtype C r a = C {runC :: forall x. (a -> r x) -> r x}

newtype L s a = L {unL :: forall f. (Functor f) => (a -> f a) -> s -> f s}

data D s = D {nD :: Int, unD :: forall b. (Show b) => b -> s -> String, zero :: forall n. (Num n) => n}

main = do
  print (runC (C (\k -> k 3)) Just)
  print (unL (L (\f (a, b) -> (\c -> (c, b)) <$> f a)) (\x -> [x, x + 1]) (1, 2))
  let d = D 1 (\b _ -> show b) 7
  print (unD d 'c' (), zero d + 1.5, map (unD d True) [(), ()])
