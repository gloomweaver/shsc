{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE UnboxedTuples #-}

module Main (main) where

#include <ghcplatform.h>

import Control.Monad (forM_)
import Data.Data (Data, dataTypeOf, dataTypeConstrs)
import Data.Word (Word64)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek, poke)
import GHC.Exts
import GHC.Fingerprint
import System.IO

-- What GHC's own modules ask of the libraries. These names are not from `GHC.Exts'.
data Type = Module | IO deriving (Show)

class Units (a :: TYPE r) where units :: (Int -> a) -> Int

instance Units () where units _ = 0

instance Units (# #) where units _ = 1

foreign import ccall unsafe "&ghc_unique_counter64" counter :: Ptr Word64

main :: IO ()
main = do
  print [Module, IO]
  print (HOST_OS `elem` ["linux", "darwin"], HOST_ARCH `elem` ["x86_64", "aarch64"])
  print (dataTypeConstrs (dataTypeOf NoSpecConstr))
  print (units (const ()))
  poke counter 7 >> peek counter >>= print
  let file = "/tmp/shsc-test-fingerprint"
  forM_ ["", "abc", replicate 55 'a', replicate 56 'b', concat (replicate 9000 "zażółć ")] $ \s -> do
    withFile file WriteMode $ \h -> hSetEncoding h utf8 >> hPutStr h s
    getFileHash file >>= print
  print (fingerprintString "zażółć", fingerprintFingerprints [fingerprint0, fingerprintString ""])
