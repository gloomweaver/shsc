{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RecordWildCards #-}

-- | Fields of the same name in several types.
data Dog = Dog {name :: String, age :: Int, tail' :: ()} deriving (Show, Eq)

data Cat = Cat {name :: String, lives :: Int} | Kitten {name :: String} deriving (Show)

data Fish a = Fish {name :: a, age :: Int, wet :: Bool} deriving (Show)

older :: Dog -> Dog
older d@Dog {age = n} = d {age = n + 1, name = "old", tail' = ()}

hello :: Cat -> String
hello Cat {name, lives} = name ++ show lives
hello Kitten {..} = "small " ++ name

swim :: Fish a -> Fish [a]
swim f@Fish {name = n} = f {name = [n], wet = True}

main :: IO ()
main = do
  let d = Dog {name = "Rex", age = 3, tail' = ()}
      name = "Tom"
      lives = 9
  print (older d)
  mapM_ (putStrLn . hello) [Cat {..}, Kitten {name = "Tim"}]
  print (swim (Fish {name = 'x', age = 1, wet = False}))
  print (Cat {name = "a", lives = 1}) {lives = 2}
