-- | Devices that are read and written through buffers.
module GHC.IO.BufferedIO (BufferedIO (..), readBuf, readBufNonBlocking, writeBuf, writeBufNonBlocking) where

import Data.Word
import Foreign.Ptr
import GHC.IO.Device
import Shsc.Codec hiding (newBuffer)
import Prelude hiding (read)

-- | Devices that fill and empty buffers.
class BufferedIO dev where
  newBuffer :: dev -> BufferState -> IO (Buffer Word8)
  fillReadBuffer :: dev -> Buffer Word8 -> IO (Int, Buffer Word8)
  fillReadBuffer0 :: dev -> Buffer Word8 -> IO (Maybe Int, Buffer Word8)
  emptyWriteBuffer :: dev -> Buffer Word8 -> IO (Buffer Word8)
  emptyWriteBuffer _ b = return b {bufL = 0, bufR = 0, bufState = WriteBuffer}
  flushWriteBuffer :: dev -> Buffer Word8 -> IO (Buffer Word8)
  flushWriteBuffer0 :: dev -> Buffer Word8 -> IO (Int, Buffer Word8)

readBuf :: (RawIO dev) => dev -> Buffer Word8 -> IO (Int, Buffer Word8)
readBuf d b = do
  n <- withBuffer b (\p -> read d (p `plusPtr` bufR b) (bufOffset b) (bufferAvailable b))
  return (n, bufferAddOffset n (bufferAdd n b))

readBufNonBlocking :: (RawIO dev) => dev -> Buffer Word8 -> IO (Maybe Int, Buffer Word8)
readBufNonBlocking d b = do
  r <- withBuffer b (\p -> readNonBlocking d (p `plusPtr` bufR b) (bufOffset b) (bufferAvailable b))
  return (r, maybe b (\n -> bufferAddOffset n (bufferAdd n b)) r)

writeBuf :: (RawIO dev) => dev -> Buffer Word8 -> IO (Buffer Word8)
writeBuf d b = do
  withBuffer b (\p -> write d (p `plusPtr` bufL b) (bufOffset b) (bufferElems b))
  return b {bufL = 0, bufR = 0}

writeBufNonBlocking :: (RawIO dev) => dev -> Buffer Word8 -> IO (Int, Buffer Word8)
writeBufNonBlocking d b = do
  let n = bufferElems b
  b' <- writeBuf d b
  return (n, b')
