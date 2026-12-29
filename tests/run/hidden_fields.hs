{-# LANGUAGE ExistentialQuantification #-}

data T = forall d. (Show d) => T {dev :: !d, n :: Int, m :: Int} | U {n :: Int}

f :: T -> T
f t = t {n = n t + 1}

g :: T -> String
g T {dev = d, n = k} = show d ++ show k
g (U k) = show k

main :: IO ()
main = putStrLn (g (f (T 'x' 3 4))) >> putStrLn (g (f (U 1))) >> print (m (T () 1 2))
