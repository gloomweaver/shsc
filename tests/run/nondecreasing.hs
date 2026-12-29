{-# LANGUAGE NondecreasingIndentation #-}

-- | A `do` block may start in the column of the block around it.
main :: IO ()
main = do
  mapM_ `flip` [1, 2 :: Int] $ \x -> do
  putStrLn ("x " ++ show x)
  mapM_ `flip` "ab" $ \c -> do
  putStrLn (c : show x)
  print c
