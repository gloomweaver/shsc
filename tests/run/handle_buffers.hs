{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RecordWildCards #-}

import Control.Exception
import Control.Monad
import Data.IORef
import Data.Word
import Foreign
import GHC.IO.Buffer
import qualified GHC.IO.BufferedIO as Buffered
import GHC.IO.Handle
import GHC.IO.Handle.Internals
import GHC.IO.Handle.Types
import System.IO

-- As bytestring reads a line.
line :: Handle -> IO [Word8]
line h = wantReadableHandle_ "line" h $ \h_@Handle__ {haByteBuffer} -> do
  flushCharReadBuffer h_
  buf <- readIORef haByteBuffer
  if isEmptyBuffer buf then fill h_ buf [] else have h_ buf []
  where
    fill h_@Handle__ {haByteBuffer = ref, haDevice = d} buf acc = do
      (r, buf') <- Buffered.fillReadBuffer d buf
      if r == 0
        then do
          writeIORef ref buf {bufR = 0, bufL = 0}
          if null acc then ioe_EOF else return (concat (reverse acc))
        else have h_ buf' acc
    have h_@Handle__ {haByteBuffer = ref} buf@Buffer {bufL = l, bufR = r, bufRaw = raw} acc = do
      bs <- mapM (readWord8Buf raw) [l .. r - 1]
      let (a, b) = break (== 10) bs
          off = l + length a
      if off /= r
        then do
          writeIORef ref (if off + 1 == r then buf {bufL = 0, bufR = 0} else buf {bufL = off + 1})
          return (concat (reverse (a : acc)))
        else fill h_ buf {bufL = 0, bufR = 0} (a : acc)

-- As text reads what there is.
chunk :: Handle -> IO String
chunk h = wantReadableHandle "chunk" h $ \h_ -> do
  buf <- readIORef (haCharBuffer h_)
  buf' <- if isEmptyBuffer buf then readTextDevice h_ buf else return buf
  s <- withBuffer buf' (\p -> peekArray (bufferElems buf') (p `advancePtr` bufL buf'))
  let k = length s `div` 2 + 1
  writeIORef (haCharBuffer h_) (bufferAdjustL (bufL buf' + k) buf')
  return (h_, take k s)

-- As the builder of bytestring writes.
put :: Handle -> [Word8] -> IO ()
put h bs = wantWritableHandle "put" h $ \h_ -> do
  buf <- readIORef (haByteBuffer h_)
  when (bufferAvailable buf < length bs) (flushWriteBuffer h_)
  buf' <- readIORef (haByteBuffer h_)
  zipWithM_ (writeWord8Buf (bufRaw buf')) [bufR buf' ..] bs
  writeIORef (haByteBuffer h_) buf' {bufR = bufR buf' + length bs}

main :: IO ()
main = do
  let f = "/tmp/shsc-hv.txt"
  withFile f WriteMode $ \h -> do
    hSetBuffering h (BlockBuffering Nothing)
    hPutStr h "start é\n"
    forM_ [1 .. 3000 :: Int] $ \i -> put h (map (fromIntegral . fromEnum) (show i ++ "\n")) >> when (i `mod` 100 == 0) (hPutStr h "€\n")
    hPutStr h "end"
  readFile f >>= \s -> print (length s, sum (map fromEnum s))
  withFile f ReadMode $ \h -> do
    hGetChar h >>= print
    line h >>= print
    hGetLine h >>= print
    let go n t =
          try (line h) >>= \r -> case r of
            Left e -> print (e :: IOException) >> return (n, t)
            Right l -> go (n + 1 :: Int) (t + sum (map fromIntegral l) :: Int)
    go 0 0 >>= print
    hIsEOF h >>= print
  withFile f ReadMode $ \h -> do
    hLookAhead h >>= print
    a <- chunk h
    b <- hGetLine h
    c <- hGetChar h
    let go n =
          try (chunk h) >>= \r -> case r of
            Left e -> print (e :: IOException) >> return n
            Right l -> go (n + sum (map fromEnum l))
    t <- go 0
    print (t + sum (map fromEnum (a ++ b ++ [c, '\n'])))
  h <- openFile f ReadMode
  hClose h
  r <- try (line h)
  print (r :: Either IOException [Word8])
  r <- try (withFile f ReadMode (\h -> put h [1]))
  print (r :: Either IOException ())
  r <- try (withFile f WriteMode line)
  print (r :: Either IOException [Word8])
  withFile f WriteMode $ \h -> do
    g <- hDuplicate h
    hPutStr h "one " >> hFlush h
    hPutStr g "two " >> hClose g
    hPutStr h "three"
  readFile f >>= putStrLn
  old <- hDuplicate stdout
  withFile "/tmp/shsc-hv2.txt" WriteMode (\h -> hDuplicateTo h stdout >> putStrLn "hidden")
  hDuplicateTo old stdout
  putStrLn "shown"
  readFile "/tmp/shsc-hv2.txt" >>= putStr
  withFile f ReadWriteMode (\h -> hTryLock h ExclusiveLock) >>= print
