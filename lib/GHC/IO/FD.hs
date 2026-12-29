{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TupleSections #-}

-- | Open files by their number.
module GHC.IO.FD (FD (..), openFile, openFileWith, mkFD, release, setNonBlockingMode, readRawBufferPtr, readRawBufferPtrNoBlock, writeRawBufferPtr, stdin, stdout, stderr) where

import Control.Exception (mask, onException)
import Data.Word (Word8)
import Foreign.C.Types (CInt, CSize)
import Foreign.Ptr
import GHC.IO.Device (IODevice (devType), IODeviceType, RawIO (read, readNonBlocking, write))
import qualified GHC.IO.Device as Device
import Shsc.Handle
import System.IO (IOMode)
import qualified System.IO as IO
import Prelude hiding (read)

stdin, stdout, stderr :: FD
stdin = FD 0 0 (Just IO.stdin)
stdout = FD 1 0 (Just IO.stdout)
stderr = FD 2 0 (Just IO.stderr)

openFile :: FilePath -> IOMode -> Bool -> IO (FD, IODeviceType)
openFile name mode _ = do
  d <- IO.openFile name mode >>= handleToFd
  (,) d <$> devType d

openFileWith :: FilePath -> IOMode -> Bool -> (FD -> IODeviceType -> IO r) -> ((forall x. IO x -> IO x) -> r -> IO s) -> IO s
openFileWith name mode b one two =
  mask
    ( \restore -> do
        (d, t) <- openFile name mode b
        r <- one d t `onException` Device.close d
        two restore r `onException` Device.close d
    )

readRawBufferPtr, readRawBufferPtrNoBlock :: String -> FD -> Ptr Word8 -> Int -> CSize -> IO Int
readRawBufferPtr _ d p at n = read d (p `plusPtr` at) 0 (fromIntegral n)
readRawBufferPtrNoBlock _ d p at n = maybe (-1) id <$> readNonBlocking d (p `plusPtr` at) 0 (fromIntegral n)

writeRawBufferPtr :: String -> FD -> Ptr Word8 -> Int -> CSize -> IO CInt
writeRawBufferPtr _ d p at n = fromIntegral n <$ write d (p `plusPtr` at) 0 (fromIntegral n)
