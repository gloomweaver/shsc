-- | MD5 sums, which name types and files.
module GHC.Fingerprint (Fingerprint (..), fingerprint0, fingerprintData, fingerprintString, fingerprintFingerprints, getFileHash) where

import Data.Bits
import Data.Char (ord)
import Data.Word
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (withArrayLen)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr
import Foreign.Storable
import Numeric (showHex)
import System.IO
import System.IO.Unsafe (unsafeDupablePerformIO)

data Fingerprint = Fingerprint {-# UNPACK #-} !Word64 {-# UNPACK #-} !Word64 deriving (Eq, Ord)

instance Show Fingerprint where
  show (Fingerprint a b) = hex a ++ hex b
    where
      hex i = let s = showHex i "" in replicate (16 - length s) '0' ++ s

fingerprint0 :: Fingerprint
fingerprint0 = Fingerprint 0 0

fingerprintString :: String -> Fingerprint
fingerprintString = md5 . concatMap (bytes 4 . fromIntegral . ord)

fingerprintFingerprints :: [Fingerprint] -> Fingerprint
fingerprintFingerprints = md5 . concatMap (\(Fingerprint a b) -> bytes 8 a ++ bytes 8 b)

fingerprintData :: Ptr Word8 -> Int -> IO Fingerprint
fingerprintData p n = hashing $ \s -> end s 0 p n

getFileHash :: FilePath -> IO Fingerprint
getFileHash f = withBinaryFile f ReadMode $ \h -> allocaBytes size $ \p -> hashing $ \s ->
  let go done = do
        n <- hGetBuf h p size
        if n < size then end s done p n else blocks s p (fromIntegral (n `quot` 64)) >> go (done + n)
   in go 0
  where
    size = 65536

-- | The bytes of a number, the highest first.
bytes :: Int -> Word64 -> [Word8]
bytes n w = [fromIntegral (w `shiftR` (8 * i)) | i <- [n - 1, n - 2 .. 0]]

md5 :: [Word8] -> Fingerprint
md5 l = unsafeDupablePerformIO (withArrayLen l (flip fingerprintData))

-- | Gives the action the state of a new sum, and what it is in the end.
hashing :: (Ptr Word32 -> IO ()) -> IO Fingerprint
hashing f = allocaBytes 16 $ \s -> do
  mapM_ (uncurry (pokeElemOff s)) (zip [0 ..] [0x67452301, 0xefcdab89, 0x98badcfe, 0x10325476])
  f s
  Fingerprint <$> word s 0 <*> word s 2
  where
    word s i = (\a b -> fromIntegral (byteSwap32 a) `shiftL` 32 .|. fromIntegral (byteSwap32 b)) <$> peekElemOff s i <*> peekElemOff s (i + 1)

-- | Adds the last @n@ bytes, after @done@ others, and the padding.
end :: Ptr Word32 -> Int -> Ptr Word8 -> Int -> IO ()
end s done p n = do
  blocks s p (fromIntegral (n `quot` 64))
  let rest = n `rem` 64
      len = if rest < 56 then 64 else 128
  allocaBytes 128 $ \b -> do
    fillBytes b 0 128
    copyBytes b (p `plusPtr` (n - rest)) rest
    pokeElemOff b rest 0x80
    mapM_ (uncurry (pokeElemOff b)) (zip [len - 1, len - 2 ..] (bytes 8 (fromIntegral (done + n) * 8)))
    blocks s b (fromIntegral (len `quot` 64))

foreign import ccall unsafe "hs_md5_blocks" blocks :: Ptr Word32 -> Ptr Word8 -> Word64 -> IO ()
