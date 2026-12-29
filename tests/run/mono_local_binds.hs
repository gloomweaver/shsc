{-# LANGUAGE TypeFamilies #-}

-- With `MonoLocalBinds', a local function that uses variables from outside has one type,
-- which all of its uses decide together.
class Offset a where
  size :: a -> Int

newtype Hours = Hours {hours :: Int}

instance Semigroup Hours where
  Hours a <> Hours b = Hours (a + b)

instance Monoid Hours where
  mempty = Hours 0

instance Offset Hours where
  size = hours

due :: Int -> (Bool, Bool)
due now = (soon, late)
  where
    dueIn offset = now < 10 + size offset
    soon = dueIn mempty {hours = 24}
    late = dueIn mempty

-- One that uses nothing from outside, or only what is closed itself, stays general.
closed :: Int -> (Int, String, [Bool])
closed n = (twice (+ 1) n, twice ('x' :) "", quad not' [True])
  where
    twice f = f . f
    quad f = twice (twice f)
    not' = map not

-- So does one with a signature.
signed :: Int -> (String, String)
signed n = (put 'a', put True)
  where
    put :: (Show a) => a -> String
    put x = show x ++ show n

main :: IO ()
main = do
  print (map due [5, 20, 50])
  print (closed 1)
  print (signed 3)
