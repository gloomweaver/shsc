-- | Text encodings, and the ones that are in use.
module GHC.IO.Encoding (BufferCodec (..), TextEncoding (..), TextEncoder, TextDecoder, CodingProgress (..), latin1, latin1_encode, latin1_decode, utf8, utf8_bom, utf16, utf16le, utf16be, utf32, utf32le, utf32be, char8, mkTextEncoding, argvEncoding, initLocaleEncoding, getLocaleEncoding, getFileSystemEncoding, getForeignEncoding, setLocaleEncoding, setFileSystemEncoding, setForeignEncoding) where

import Data.IORef
import Data.Word (Word8)
import Shsc.Codec
import Shsc.IO (setDefaultEncoding)
import System.IO.Unsafe (unsafePerformIO)

localeRef, fileSystemRef, foreignRef :: IORef TextEncoding
localeRef = unsafePerformIO (newIORef utf8)
{-# NOINLINE localeRef #-}
fileSystemRef = unsafePerformIO (newIORef (mkUTF8 RoundtripFailure))
{-# NOINLINE fileSystemRef #-}
foreignRef = unsafePerformIO (newIORef (mkUTF8 IgnoreCodingFailure))
{-# NOINLINE foreignRef #-}

-- | The encoding that files have when they are opened.
getLocaleEncoding :: IO TextEncoding
getLocaleEncoding = readIORef localeRef

-- | Sets the encoding of the standard handles and of files opened from now on.
setLocaleEncoding :: TextEncoding -> IO ()
setLocaleEncoding e = setDefaultEncoding e >> writeIORef localeRef e

-- | The encoding of file names. Bytes that are not text survive the way there and back.
getFileSystemEncoding, getForeignEncoding, argvEncoding :: IO TextEncoding
getFileSystemEncoding = readIORef fileSystemRef
-- | The encoding of C strings.
getForeignEncoding = readIORef foreignRef
-- | The encoding of a program's arguments.
argvEncoding = getFileSystemEncoding

setFileSystemEncoding, setForeignEncoding :: TextEncoding -> IO ()
setFileSystemEncoding = writeIORef fileSystemRef
setForeignEncoding = writeIORef foreignRef

initLocaleEncoding :: TextEncoding
initLocaleEncoding = utf8

latin1_encode :: CharBuffer -> Buffer Word8 -> IO (CharBuffer, Buffer Word8)
latin1_encode i o = (\(_, a, b) -> (a, b)) <$> encodeWith (Just . (: []) . fromIntegral . fromEnum) i o

latin1_decode :: Buffer Word8 -> CharBuffer -> IO (Buffer Word8, CharBuffer)
latin1_decode i o = (\(_, a, b) -> (a, b)) <$> decodeWith byteStep i o
