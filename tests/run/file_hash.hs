module Main (main) where

import GHC.Fingerprint
import System.IO

-- The sum is of the bytes of a file, whatever its text means.
main :: IO ()
main = do
  let file = "/tmp/shsc-test-file-hash"
  withFile file WriteMode $ \h -> hSetEncoding h utf8 >> hPutStr h (concat (replicate 9000 "zażółć "))
  getFileHash file >>= print
