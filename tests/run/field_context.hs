-- The type of a field has a context over a variable of the record's own.
data Reader m = Reader {name :: Int, run :: (Monad m) => Int -> m Int}

j, c :: (Monad m) => Reader m
j = Reader {name = 1, run = journal}
c = Reader 2 (\n -> pure (n + 100))

journal :: (Monad m) => Int -> m Int
journal n = run (if n > 2 then j else c) (n - 1)

data One a = One {text :: (Show a) => a -> String} | Other {number :: (Num a, Ord a) => a -> Bool, text :: (Show a) => a -> String}

main :: IO ()
main = do
  run j 4 >>= print
  print (run c 1 :: Maybe Int)
  print (map (\r -> text r (5 :: Int)) [One show, Other (> 3) (reverse . show . (+ 10))])
  print (number (Other (> 3) show) (4 :: Int))
