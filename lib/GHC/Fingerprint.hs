-- | MD5 sums, which name types and files.
module GHC.Fingerprint (Fingerprint (..), fingerprint0, fingerprintData, fingerprintString, fingerprintFingerprints, getFileHash) where

import Data.Bits
import Data.Char (ord)
import Data.List (foldl')
import Data.Word
import Foreign.Ptr
import Foreign.Storable
import Numeric (showHex)
import System.IO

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
fingerprintData p n = md5 <$> mapM (peekElemOff p) [0 .. n - 1]

getFileHash :: FilePath -> IO Fingerprint
getFileHash f = do
  h <- openBinaryFile f ReadMode
  s <- hGetContents h
  r <- return $! md5 (map (fromIntegral . ord) s)
  hClose h
  return r

-- | The bytes of a number, the highest first.
bytes :: Int -> Word64 -> [Word8]
bytes n w = [fromIntegral (w `shiftR` (8 * i)) | i <- [n - 1, n - 2 .. 0]]

data S = S !Word32 !Word32 !Word32 !Word32

md5 :: [Word8] -> Fingerprint
md5 = go 0 (S 0x67452301 0xefcdab89 0x98badcfe 0x10325476)
  where
    go :: Int -> S -> [Word8] -> Fingerprint
    go n s xs = case splitAt 64 xs of
      (b, rest)
        | length b == 64 -> let s' = block s (word32s b) in s' `seq` go (n + 64) s' rest
        | otherwise ->
            let len = n + length b
                pad = 0x80 : replicate ((55 - length b) `mod` 64) 0
                end = b ++ pad ++ reverse (bytes 8 (fromIntegral len * 8))
             in finish (chunks s end)
    chunks s [] = s
    chunks s ys = let (a, r) = splitAt 64 ys in chunks (block s (word32s a)) r
    finish (S a b c d) = Fingerprint (join a b) (join c d)
    join a b = fromIntegral (byteSwap32 a) `shiftL` 32 .|. fromIntegral (byteSwap32 b)

word32s :: [Word8] -> [Word32]
word32s (a : b : c : d : r) = (w a .|. w b `shiftL` 8 .|. w c `shiftL` 16 .|. w d `shiftL` 24) : word32s r
  where
    w = fromIntegral
word32s _ = []

block :: S -> [Word32] -> S
block s0@(S a0 b0 c0 d0) m = case foldl' step s0 (zip3 [0 ..] shifts sines) of
  S a b c d -> S (a0 + a) (b0 + b) (c0 + c) (d0 + d)
  where
    step (S a b c d) (i, r, k) =
      let (f, g) = pick i b c d
       in S d (b + (a + f + k + m !! g) `rotateL` r) b c
    pick :: Int -> Word32 -> Word32 -> Word32 -> (Word32, Int)
    pick i b c d
      | i < 16 = ((b .&. c) .|. (complement b .&. d), i)
      | i < 32 = ((d .&. b) .|. (complement d .&. c), (5 * i + 1) .&. 15)
      | i < 48 = (b `xor` c `xor` d, (3 * i + 5) .&. 15)
      | otherwise = (c `xor` (b .|. complement d), (7 * i) .&. 15)

shifts :: [Int]
shifts = concatMap (concat . replicate 4) [[7, 12, 17, 22], [5, 9, 14, 20], [4, 11, 16, 23], [6, 10, 15, 21]]

sines :: [Word32]
sines = [floor (4294967296 * abs (sin i) :: Double) | i <- [1 .. 64]]
