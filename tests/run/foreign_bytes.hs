{-# LANGUAGE MagicHash, UnboxedTuples, UnliftedFFITypes #-}
-- C functions get the bytes of an array, not the object that holds them.
import Foreign.C.Types
import Foreign.Ptr
import GHC.Exts hiding (fromList)
import GHC.IO (IO (..))
import GHC.Word (Word8 (..))

foreign import ccall unsafe "strlen" strlen :: ByteArray# -> CSize
foreign import ccall unsafe "memcmp" memcmp :: ByteArray# -> ByteArray# -> CSize -> IO CInt
foreign import ccall unsafe "memcpy" copy :: MutableByteArray# RealWorld -> ByteArray# -> CSize -> IO (Ptr ())
foreign import ccall unsafe "memset" set :: MutableByteArray# RealWorld -> CInt -> CSize -> IO (Ptr ())

data Bytes = Bytes ByteArray#

-- | 16 bytes that something fills.
new :: (MutableByteArray# RealWorld -> IO a) -> IO Bytes
new f = IO $ \s0 -> case newByteArray# 16# s0 of
  (# s1, m #) -> case f m of
    IO g -> case g s1 of
      (# s2, _ #) -> case unsafeFreezeByteArray# m s2 of (# s, b #) -> (# s, Bytes b #)

bytes :: Bytes -> [Word8]
bytes (Bytes b) = [W8# (indexWord8Array# b i) | I# i <- [0 .. 15]]

main :: IO ()
main = do
  Bytes a <- new $ \m -> set m 65 16 >> IO (\s -> (# writeWord8Array# m 5# (wordToWord8# 0##) s, () #))
  print (bytes (Bytes a), strlen a)
  Bytes b <- new (\m -> set m 0 16 >> copy m a 4)
  print (bytes (Bytes b), strlen b)
  c <- memcmp a b 4
  d <- memcmp a b 5
  print (c, signum d)
