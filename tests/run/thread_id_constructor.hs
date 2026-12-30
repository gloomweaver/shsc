{-# LANGUAGE MagicHash #-}

module Main where

import qualified GHC.Conc as C
import GHC.Conc.Sync (ThreadId (..), myThreadId)

main :: IO ()
main = do
  t@(ThreadId i) <- myThreadId
  print (t == ThreadId i)
  case t of { C.ThreadId _ -> putStrLn "ok" }
