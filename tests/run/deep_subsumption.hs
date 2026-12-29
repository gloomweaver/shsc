{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE RankNTypes #-}

type Poly a = forall m. (Monad m) => m a

k :: (Bool -> r) -> (Maybe () -> IO ()) -> Bool -> r
k f _ = f

ex :: Poly () -> IO ()
ex = id' . zm

zm :: Maybe a -> IO ()
zm m = print (maybe 0 (const 1) m)

id' :: IO () -> IO ()
id' x = x >> putStrLn "done"

ord :: Int -> forall a. (Show a) => a -> String
ord n x = show n ++ show x

g :: (forall a. (Show a) => Int -> a -> String) -> String
g h = h 1 'c'

main = ex (return ()) >> putStrLn (g ord)
