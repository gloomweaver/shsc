-- Loops that build what they take apart next.
module Main where

data State = Running !Int !Int | Stopped !Int

run :: Int -> State -> Int
run lim (Running n acc)
  | n > lim = run lim (Stopped acc)
  | otherwise = run lim (Running (n + 1) (acc + n))
run _ (Stopped r) = r

digits :: Int -> (Int, [Int])
digits n0 = go (n0, [])
  where
    go (0, ds) = (length ds, ds)
    go (n, ds) = go (n `quot` 10, n `rem` 10 : ds)

main :: IO ()
main = do
  print (run 1000 (Running 0 0))
  print (digits 90125)
