-- | What bytes are read from and written to.
module GHC.IO.Device (RawIO (..), IODevice (..), IODeviceType (..), SeekMode (..)) where

import Data.Word
import Foreign.Ptr
import GHC.IO.Exception (unsupportedOperation)
import Shsc.IO (SeekMode (..))
import Prelude hiding (read)

data IODeviceType = Directory | Stream | RegularFile | RawDevice deriving (Eq)

-- | What bytes can be read from and written to.
class RawIO a where
  read :: a -> Ptr Word8 -> Word64 -> Int -> IO Int
  readNonBlocking :: a -> Ptr Word8 -> Word64 -> Int -> IO (Maybe Int)
  write :: a -> Ptr Word8 -> Word64 -> Int -> IO ()
  writeNonBlocking :: a -> Ptr Word8 -> Word64 -> Int -> IO Int

-- | What handles need from a device besides its bytes.
class IODevice a where
  ready :: a -> Bool -> Int -> IO Bool
  close :: a -> IO ()
  isTerminal :: a -> IO Bool
  isTerminal _ = return False
  isSeekable :: a -> IO Bool
  isSeekable _ = return False
  seek :: a -> SeekMode -> Integer -> IO Integer
  seek _ _ _ = unsupported
  tell :: a -> IO Integer
  tell _ = unsupported
  getSize :: a -> IO Integer
  getSize _ = unsupported
  setSize :: a -> Integer -> IO ()
  setSize _ _ = unsupported
  setEcho :: a -> Bool -> IO ()
  setEcho _ _ = unsupported
  getEcho :: a -> IO Bool
  getEcho _ = unsupported
  setRaw :: a -> Bool -> IO ()
  setRaw _ _ = unsupported
  devType :: a -> IO IODeviceType
  dup :: a -> IO a
  dup _ = unsupported
  dup2 :: a -> a -> IO a
  dup2 _ _ = unsupported

unsupported :: IO a
unsupported = ioError unsupportedOperation
