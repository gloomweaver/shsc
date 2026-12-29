-- | C strings in any text encoding.
module GHC.Foreign (peekCString, peekCStringLen, newCString, newCStringLen, newCStringLen0, withCString, withCStringLen, withCStringLen0, withCStringsLen, charIsRepresentable, CString, CStringLen) where

import Control.Exception (IOException, bracket, try)
import Data.Word (Word8)
import Foreign.C.String (CString, CStringLen)
import Foreign.ForeignPtr (newForeignPtr_)
import Foreign.Marshal.Alloc (free, mallocBytes)
import Foreign.Marshal.Array (lengthArray0, peekArray, pokeArray, reallocArray, withArrayLen)
import Foreign.Ptr
import Shsc.Codec

-- | The text up to the zero byte.
peekCString :: TextEncoding -> CString -> IO String
peekCString e p = lengthArray0 0 p >>= \n -> peekCStringLen e (p, n)

peekCStringLen :: TextEncoding -> CStringLen -> IO String
peekCStringLen (TextEncoding _ mk _) (p, n) = do
  codec <- mk
  raw <- newForeignPtr_ (castPtr p :: Ptr Word8)
  to <- newCharBuffer (max 1 (min 1024 (n + 1))) WriteBuffer
  let go from
        | isEmptyBuffer from = close codec >> return []
        | otherwise = do
            (why, from', to') <- encode codec from to
            (from2, to2) <-
              if isEmptyBuffer from' || why == OutputUnderflow
                then return (from', to')
                else if isFullBuffer to' then return (from', to') else recover codec from' to'
            cs <- withBuffer to2 (\q -> peekArray (bufferElems to2) q)
            -- In order, since the state of the codec changes.
            (cs ++) <$> go from2
  go (emptyBuffer raw n ReadBuffer) {bufR = n}

-- | Memory for a C string, which has to be freed.
newCString :: TextEncoding -> String -> IO CString
newCString e s = fst <$> new True e s

newCStringLen, newCStringLen0 :: TextEncoding -> String -> IO CStringLen
-- | The length does not count a zero byte, and there is none.
newCStringLen = new False
-- | Like 'newCStringLen', with a zero byte that the length does not count.
newCStringLen0 = new True

withCString :: TextEncoding -> String -> (CString -> IO a) -> IO a
withCString e s f = bracket (newCString e s) free f

withCStringLen, withCStringLen0 :: TextEncoding -> String -> (CStringLen -> IO a) -> IO a
withCStringLen e s = bracket (newCStringLen e s) (free . fst)
withCStringLen0 e s = bracket (newCStringLen0 e s) (free . fst)

withCStringsLen :: TextEncoding -> [String] -> (Int -> Ptr CString -> IO a) -> IO a
withCStringsLen e strings f = go [] strings
  where
    go cs (s : ss) = withCString e s (\c -> go (c : cs) ss)
    go cs [] = withArrayLen (reverse cs) f

-- | If the encoding has the character.
charIsRepresentable :: TextEncoding -> Char -> IO Bool
charIsRepresentable e c = either no (== [c]) <$> try (withCStringLen e [c] (peekCStringLen e))
  where
    no :: IOException -> Bool
    no _ = False

-- | Like GHC this starts with one byte for each character and doubles that.
new :: Bool -> TextEncoding -> String -> IO CStringLen
new zero (TextEncoding _ _ mk) s = do
  codec <- mk
  let text = if zero then s ++ "\0" else s
      n = length text
  from <- newCharBuffer (max 1 n) ReadBuffer
  let go p size = do
        withBuffer from (\q -> pokeArray q text)
        raw <- newForeignPtr_ (castPtr p :: Ptr Word8)
        r <- fill from {bufR = n} (emptyBuffer raw size WriteBuffer)
        case r of
          Just k -> close codec >> return (p, if zero then k - 1 else k)
          Nothing -> reallocArray p (2 * size) >>= \p' -> go p' (2 * size)
      fill i o
        | isEmptyBuffer i = return (Just (bufferElems o))
        | otherwise = do
            (why, i', o') <- encode codec i o
            if isEmptyBuffer i'
              then return (Just (bufferElems o'))
              else if why == OutputUnderflow then return Nothing else recover codec i' o' >>= \(i2, o2) -> if bufL i2 == bufL i' && isFullBuffer o2 then return Nothing else fill i2 o2
  p <- mallocBytes (max 1 n)
  go p (max 1 n)
