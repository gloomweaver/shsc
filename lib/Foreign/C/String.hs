-- | Text for C. It is stored as UTF-8.
module Foreign.C.String (CString, CStringLen, peekCString, peekCStringLen, newCString, newCStringLen, withCString, withCStringLen, charIsRepresentable, castCharToCChar, castCCharToChar, castCharToCUChar, castCUCharToChar, castCharToCSChar, castCSCharToChar, peekCAString, peekCAStringLen, newCAString, newCAStringLen, withCAString, withCAStringLen, CWString, CWStringLen, peekCWString, peekCWStringLen, newCWString, newCWStringLen, withCWString, withCWStringLen) where

import Data.Char (chr, ord)
import Data.Word (Word8)
import Foreign.C.Types
import Shsc.Base (utf8)
import Shsc.Foreign

-- | The address of a text in C, which ends with a zero byte.
type CString = Ptr CChar

-- | The address of a text in C, and how many bytes it has.
type CStringLen = (Ptr CChar, Int)

type CWString = Ptr CWchar

type CWStringLen = (Ptr CWchar, Int)

encode :: String -> [Word8]
encode = concatMap (map fromIntegral . utf8)

-- | Bytes that are not UTF-8 become U+FFFD.
decode :: [Word8] -> String
decode [] = []
decode (b : bs)
  | b < 0x80 = chr (fromIntegral b) : decode bs
  | b >= 0xc2 && b < 0xe0 = more 1 0x80 (n - 0xc0)
  | b >= 0xe0 && b < 0xf0 = more 2 0x800 (n - 0xe0)
  | b >= 0xf0 && b < 0xf5 = more 3 0x10000 (n - 0xf0)
  | otherwise = bad
  where
    n = fromIntegral b :: Int
    bad = '\xfffd' : decode bs
    more k least start
      | length cs == k && all (\c -> c >= 0x80 && c < 0xc0) cs && r >= least && r < 0x110000 && not (r >= 0xd800 && r < 0xe000) = chr r : decode rest
      | otherwise = bad
      where
        (cs, rest) = splitAt k bs
        r = foldl (\a c -> a * 64 + fromIntegral c - 0x80) start cs

peekCAString :: CString -> IO String
-- | Copies a text from C.
peekCString :: CString -> IO String
peekCString p = fmap decode (peekArray0 0 (castPtr p))
peekCAString p = fmap (map castCCharToChar) (peekArray0 0 p)

peekCAStringLen :: CStringLen -> IO String
-- | Copies a text of a known length from C.
peekCStringLen :: CStringLen -> IO String
peekCStringLen (p, n) = fmap decode (peekArray n (castPtr p))
peekCAStringLen (p, n) = fmap (map castCCharToChar) (peekArray n p)

newCAString :: String -> IO CString
-- | Copies a text to new memory, which has to be freed with 'free'.
newCString :: String -> IO CString
newCString s = fmap castPtr (newArray0 0 (encode s))
newCAString s = newArray0 0 (map castCharToCChar s)

newCStringLen, newCAStringLen :: String -> IO CStringLen
newCStringLen s = let b = encode s in fmap (\p -> (castPtr p, length b)) (newArray b)
newCAStringLen s = fmap (\p -> (p, length s)) (newArray (map castCharToCChar s))

withCAString :: String -> (CString -> IO a) -> IO a
-- | Copies a text to memory that lasts only as long as the function runs, for passing it to
-- C.
withCString :: String -> (CString -> IO a) -> IO a
withCString s f = withArray0 0 (encode s) (f . castPtr)
withCAString s f = withArray0 0 (map castCharToCChar s) f

withCAStringLen :: String -> (CStringLen -> IO a) -> IO a
-- | Like 'withCString', with the length instead of a zero byte at the end.
withCStringLen :: String -> (CStringLen -> IO a) -> IO a
withCStringLen s f = withArrayLen (encode s) (\n p -> f (castPtr p, n))
withCAStringLen s f = withArrayLen (map castCharToCChar s) (\n p -> f (p, n))

charIsRepresentable :: Char -> IO Bool
charIsRepresentable c = return (c < '\xd800' || c > '\xdfff')

castCharToCChar :: Char -> CChar
castCharToCChar = fromIntegral . ord

castCCharToChar :: CChar -> Char
castCCharToChar c = chr (fromIntegral (fromIntegral c :: Word8))

castCharToCUChar :: Char -> CUChar
castCharToCUChar = fromIntegral . ord

castCUCharToChar :: CUChar -> Char
castCUCharToChar = chr . fromIntegral

castCharToCSChar :: Char -> CSChar
castCharToCSChar = fromIntegral . ord

castCSCharToChar :: CSChar -> Char
castCSCharToChar c = chr (fromIntegral (fromIntegral c :: Word8))

peekCWString :: CWString -> IO String
peekCWString p = fmap (map (chr . fromIntegral)) (peekArray0 0 p)

peekCWStringLen :: CWStringLen -> IO String
peekCWStringLen (p, n) = fmap (map (chr . fromIntegral)) (peekArray n p)

newCWString :: String -> IO CWString
newCWString = newArray0 0 . map (fromIntegral . ord)

newCWStringLen :: String -> IO CWStringLen
newCWStringLen s = fmap (\p -> (p, length s)) (newArray (map (fromIntegral . ord) s))

withCWString :: String -> (CWString -> IO a) -> IO a
withCWString = withArray0 0 . map (fromIntegral . ord)

withCWStringLen :: String -> (CWStringLen -> IO a) -> IO a
withCWStringLen s f = withArrayLen (map (fromIntegral . ord) s) (\n p -> f (p, n))
