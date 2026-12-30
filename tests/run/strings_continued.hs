{-# LANGUAGE CPP #-}
module Main where
main :: IO ()
main = do
  putStrLn "ab\n\\
    \cd  \n\\
    \ef"
  putStrLn "x \
     y"
  print (length "a\"b", '"')
