{-# LANGUAGE ExistentialQuantification #-}

-- | Buffers, and how text is turned into bytes in them. Files are read and
-- written by the runtime; this is for strings in memory and for libraries
-- that bring encodings of their own.
module Shsc.Codec where

import Data.Bits
import Data.Char (chr, ord, toUpper)
import Data.IORef
import Data.Word
import Shsc.Base (IOErrorType (..), IOException (..))
import Shsc.Foreign

-- Buffers

type RawBuffer e = ForeignPtr e

data BufferState = ReadBuffer | WriteBuffer deriving (Eq)

-- | Elements from `bufL` up to `bufR` are in use.
data Buffer e = Buffer
  { bufRaw :: !(RawBuffer e),
    bufState :: BufferState,
    bufSize :: !Int,
    bufOffset :: !Word64,
    bufL :: !Int,
    bufR :: !Int
  }

type CharBufElem = Char

type RawCharBuffer = RawBuffer Char

type CharBuffer = Buffer Char

charSize :: Int
charSize = 4

bufferElems, bufferAvailable :: Buffer e -> Int
bufferElems b = bufR b - bufL b
bufferAvailable b = bufSize b - bufR b

isEmptyBuffer, isFullBuffer, isFullCharBuffer, isWriteBuffer :: Buffer e -> Bool
isEmptyBuffer b = bufL b == bufR b
isFullBuffer b = bufR b == bufSize b
isFullCharBuffer = isFullBuffer
isWriteBuffer b = bufState b == WriteBuffer

emptyBuffer :: RawBuffer e -> Int -> BufferState -> Buffer e
emptyBuffer raw n s = Buffer raw s n 0 0 0

-- | Bytes, elements.
newBuffer :: Int -> Int -> BufferState -> IO (Buffer e)
newBuffer bytes n s = do
  p <- mallocForeignPtrBytes bytes
  return (emptyBuffer p n s)

newByteBuffer :: Int -> BufferState -> IO (Buffer Word8)
newByteBuffer n = newBuffer n n

newCharBuffer :: Int -> BufferState -> IO CharBuffer
newCharBuffer n = newBuffer (n * charSize) n

bufferAdjustL, bufferAdd, bufferRemove, bufferAddOffset :: Int -> Buffer e -> Buffer e
bufferAdjustL l b
  | l == bufR b = b {bufL = 0, bufR = 0}
  | otherwise = b {bufL = l}
bufferAdd n b = b {bufR = bufR b + n}
bufferRemove n b = bufferAdjustL (bufL b + n) b
bufferAddOffset n b = b {bufOffset = bufOffset b + fromIntegral n}

bufferAdjustOffset :: Word64 -> Buffer e -> Buffer e
bufferAdjustOffset o b = b {bufOffset = o}

bufferOffset :: Buffer e -> Word64
bufferOffset = bufOffset

withRawBuffer :: RawBuffer e -> (Ptr e -> IO a) -> IO a
withRawBuffer = withForeignPtr

withBuffer :: Buffer e -> (Ptr e -> IO a) -> IO a
withBuffer = withForeignPtr . bufRaw

readWord8Buf :: RawBuffer Word8 -> Int -> IO Word8
readWord8Buf p i = withForeignPtr p (`peekByteOff` i)

writeWord8Buf :: RawBuffer Word8 -> Int -> Word8 -> IO ()
writeWord8Buf p i x = withForeignPtr p (\q -> pokeByteOff q i x)

peekCharBuf :: RawCharBuffer -> Int -> IO Char
peekCharBuf p i = withForeignPtr p (`peekElemOff` i)

readCharBuf :: RawCharBuffer -> Int -> IO (Char, Int)
readCharBuf p i = withForeignPtr p (`readCharBufPtr` i)

readCharBufPtr :: Ptr CharBufElem -> Int -> IO (Char, Int)
readCharBufPtr p i = do
  c <- peekElemOff p i
  return (c, i + 1)

writeCharBuf :: RawCharBuffer -> Int -> Char -> IO Int
writeCharBuf p i c = withForeignPtr p (\q -> writeCharBufPtr q i c)

writeCharBufPtr :: Ptr CharBufElem -> Int -> Char -> IO Int
writeCharBufPtr p i c = pokeElemOff p i c >> return (i + 1)

-- | Moves what is in use to the start.
slideContents :: Buffer Word8 -> IO (Buffer Word8)
slideContents b = do
  let n = bufferElems b
  withBuffer b (\p -> moveBytes p (p `plusPtr` bufL b) n)
  return b {bufL = 0, bufR = n}

summaryBuffer :: Buffer a -> String
summaryBuffer b = "buf" ++ show (bufSize b) ++ "(" ++ show (bufL b) ++ "-" ++ show (bufR b) ++ ")"

checkBuffer :: Buffer a -> IO ()
checkBuffer b
  | 0 <= bufL b && bufL b <= bufR b && bufR b <= bufSize b = return ()
  | otherwise = ioError (userError ("buffer invariant violation: " ++ summaryBuffer b))

-- Codecs

data CodingProgress = InputUnderflow | OutputUnderflow | InvalidSequence deriving (Eq, Show)

type CodeBuffer from to = Buffer from -> Buffer to -> IO (CodingProgress, Buffer from, Buffer to)

type DecodeBuffer = CodeBuffer Word8 Char

type EncodeBuffer = CodeBuffer Char Word8

-- | Turns as much as it can from one buffer into another. `recover` gets past
-- something invalid.
data BufferCodec from to state = BufferCodec
  { encode :: CodeBuffer from to,
    recover :: Buffer from -> Buffer to -> IO (Buffer from, Buffer to),
    close :: IO (),
    getState :: IO state,
    setState :: state -> IO ()
  }

type TextDecoder state = BufferCodec Word8 CharBufElem state

type TextEncoder state = BufferCodec CharBufElem Word8 state

-- | How text is stored as bytes.
data TextEncoding = forall dstate estate. TextEncoding
  { textEncodingName :: String,
    mkTextDecoder :: IO (TextDecoder dstate),
    mkTextEncoder :: IO (TextEncoder estate)
  }

instance Show TextEncoding where show = textEncodingName

-- | What to do with bytes or characters that an encoding does not have.
data CodingFailureMode = ErrorOnCodingFailure | IgnoreCodingFailure | TransliterateCodingFailure | RoundtripFailure deriving (Show)

codingFailureModeSuffix :: CodingFailureMode -> String
codingFailureModeSuffix m = case m of
  ErrorOnCodingFailure -> ""
  IgnoreCodingFailure -> "//IGNORE"
  TransliterateCodingFailure -> "//TRANSLIT"
  RoundtripFailure -> "//ROUNDTRIP"

isSurrogate :: Char -> Bool
isSurrogate c = c >= '\xD800' && c <= '\xDFFF'

codingError :: String -> String -> IO a
codingError loc s = ioError (IOError Nothing InvalidArgument loc s Nothing Nothing)

recoverDecode :: CodingFailureMode -> Buffer Word8 -> Buffer Char -> IO (Buffer Word8, Buffer Char)
recoverDecode m i o = do
  b <- readWord8Buf (bufRaw i) (bufL i)
  let i' = i {bufL = bufL i + 1}
      put c = writeCharBuf (bufRaw o) (bufR o) c >>= \r -> return (i', o {bufR = r})
  case m of
    ErrorOnCodingFailure -> codingError "recoverDecode" ("cannot decode byte sequence starting from " ++ show b)
    IgnoreCodingFailure -> return (i', o)
    TransliterateCodingFailure -> put '\xFFFD'
    RoundtripFailure -> put (chr (if b < 128 then fromIntegral b else 0xDC00 + fromIntegral b))

recoverEncode :: CodingFailureMode -> Buffer Char -> Buffer Word8 -> IO (Buffer Char, Buffer Word8)
recoverEncode m i o = do
  c <- peekCharBuf (bufRaw i) (bufL i)
  let i' = i {bufL = bufL i + 1}
      wrong = codingError "recoverEncode" ("cannot encode character '\\" ++ show (ord c) ++ "'")
  case m of
    ErrorOnCodingFailure -> wrong
    IgnoreCodingFailure -> return (i', o)
    TransliterateCodingFailure
      | c == '?' -> return (i', o)
      -- What takes its place is encoded next.
      | otherwise -> writeCharBuf (bufRaw i) (bufL i) '?' >> return (i, o)
    RoundtripFailure
      | c >= '\xDC80' && c < '\xDD00' ->
          if isFullBuffer o
            then return (i, o)
            else writeWord8Buf (bufRaw o) (bufR o) (fromIntegral (ord c - 0xDC00)) >> return (i', o {bufR = bufR o + 1})
      | otherwise -> wrong

-- | One character: bytes that it takes, or why there is none.
data Step = Step !Int !Char | More | Wrong

-- | Decodes with a function that is given a way to look at the bytes, and how many there are.
decodeWith :: ((Int -> IO Word8) -> Int -> IO Step) -> DecodeBuffer
decodeWith step i o = go (bufL i) (bufR o)
  where
    go l r
      | l >= bufR i = done InputUnderflow l r
      | r >= bufSize o = done OutputUnderflow l r
      | otherwise =
          step (\k -> readWord8Buf (bufRaw i) (l + k)) (bufR i - l) >>= \s -> case s of
            Step n c -> writeCharBuf (bufRaw o) r c >>= go (l + n)
            More -> done InputUnderflow l r
            Wrong -> done InvalidSequence l r
    done why l r = return (why, bufferAdjustL l i, o {bufR = r})

encodeWith :: (Char -> Maybe [Word8]) -> EncodeBuffer
encodeWith bytes i o = go (bufL i) (bufR o)
  where
    go l r
      | l >= bufR i = done InputUnderflow l r
      | otherwise =
          peekCharBuf (bufRaw i) l >>= \c -> case bytes c of
            _ | r >= bufSize o -> done OutputUnderflow l r
            Nothing -> done InvalidSequence l r
            Just bs
              | r + length bs > bufSize o -> done OutputUnderflow l r
              | otherwise -> sequence_ (zipWith (writeWord8Buf (bufRaw o)) [r ..] bs) >> go (l + 1) (r + length bs)
    done why l r = return (why, bufferAdjustL l i, o {bufR = r})

decodeUtf8Step :: (Int -> IO Word8) -> Int -> IO Step
decodeUtf8Step at n = do
  a <- at 0
  let c = fromIntegral a :: Int
      rest k low high x
        | n <= 1 = return More
        | otherwise = do
            b <- fromIntegral <$> at 1
            if b < low || b > high then return Wrong else more 2 k (x `shiftL` 6 .|. (b .&. 63))
      more j k x
        | j == k = return (Step k (chr x))
        | j >= n = return More
        | otherwise = do
            b <- fromIntegral <$> at j
            if b .&. 0xc0 /= (0x80 :: Int) then return Wrong else more (j + 1) k (x `shiftL` 6 .|. (b .&. 63))
  if c < 0x80
    then return (Step 1 (chr c))
    else
      if c >= 0xc2 && c <= 0xdf
        then rest 2 0x80 0xbf (c .&. 31)
        else
          if c >= 0xe0 && c <= 0xef
            then rest 3 (if c == 0xe0 then 0xa0 else 0x80) (if c == 0xed then 0x9f else 0xbf) (c .&. 15)
            else
              if c >= 0xf0 && c <= 0xf4
                then rest 4 (if c == 0xf0 then 0x90 else 0x80) (if c == 0xf4 then 0x8f else 0xbf) (c .&. 7)
                else return Wrong

encodeUtf8Char :: Char -> Maybe [Word8]
encodeUtf8Char ch
  | isSurrogate ch = Nothing
  | c < 0x80 = Just [fromIntegral c]
  | c < 0x800 = Just [0xc0 .|. top 6, low 0]
  | c < 0x10000 = Just [0xe0 .|. top 12, low 6, low 0]
  | otherwise = Just [0xf0 .|. top 18, low 12, low 6, low 0]
  where
    c = ord ch
    top k = fromIntegral (c `shiftR` k)
    low k = 0x80 .|. fromIntegral (c `shiftR` k .&. 63)

-- | A number from so many bytes, the big end first or last.
number :: Bool -> Int -> (Int -> IO Word8) -> Int -> IO Int
number big n at from = go 0 0
  where
    go k x
      | k == n = return x
      | otherwise = at (from + (if big then k else n - 1 - k)) >>= \b -> go (k + 1) (x `shiftL` 8 .|. fromIntegral b)

unNumber :: Bool -> Int -> Int -> [Word8]
unNumber big n x = [fromIntegral (x `shiftR` (8 * k)) | k <- if big then [n - 1, n - 2 .. 0] else [0 .. n - 1]]

decodeUtf16Step, decodeUtf32Step :: Bool -> (Int -> IO Word8) -> Int -> IO Step
decodeUtf16Step big at n
  | n < 2 = return More
  | otherwise =
      number big 2 at 0 >>= \a ->
        if a < 0xd800 || a > 0xdfff
          then return (Step 2 (chr a))
          else
            if n < 4
              then return More
              else
                number big 2 at 2 >>= \b ->
                  return
                    ( if a < 0xdc00 && b >= 0xdc00 && b <= 0xdfff
                        then Step 4 (chr (0x10000 + (a - 0xd800) `shiftL` 10 + (b - 0xdc00)))
                        else Wrong
                    )
decodeUtf32Step big at n
  | n < 4 = return More
  | otherwise = number big 4 at 0 >>= \a -> return (if a > 0x10ffff || (a >= 0xd800 && a <= 0xdfff) then Wrong else Step 4 (chr a))

encodeUtf16Char, encodeUtf32Char :: Bool -> Char -> Maybe [Word8]
encodeUtf16Char big ch
  | isSurrogate ch = Nothing
  | c < 0x10000 = Just (unNumber big 2 c)
  | otherwise = Just (unNumber big 2 (0xd800 + (c - 0x10000) `shiftR` 10) ++ unNumber big 2 (0xdc00 + c .&. 0x3ff))
  where
    c = ord ch
encodeUtf32Char big ch = if isSurrogate ch then Nothing else Just (unNumber big 4 (ord ch))

-- | A codec without a state.
simple :: CodeBuffer from to -> (Buffer from -> Buffer to -> IO (Buffer from, Buffer to)) -> IO (BufferCodec from to ())
simple f r = return (BufferCodec f r (return ()) (return ()) (const (return ())))

encodingWith :: String -> ((Int -> IO Word8) -> Int -> IO Step) -> (Char -> Maybe [Word8]) -> CodingFailureMode -> TextEncoding
encodingWith name step bytes m =
  TextEncoding
    { textEncodingName = name,
      mkTextDecoder = simple (decodeWith step) (recoverDecode m),
      mkTextEncoder = simple (encodeWith bytes) (recoverEncode m)
    }

-- | With a mark at the start: the mark to write, and the marks to look for with
-- the decoder that each stands for. The first one is for text without a mark.
encodingWithMark :: String -> [Word8] -> [([Word8], (Int -> IO Word8) -> Int -> IO Step)] -> (Char -> Maybe [Word8]) -> CodingFailureMode -> TextEncoding
encodingWithMark name mark marks bytes m =
  TextEncoding
    { textEncodingName = name,
      mkTextDecoder = do
        known <- newIORef Nothing
        let size = length mark
            go i o =
              readIORef known >>= \k -> case k of
                Just n -> decodeWith (snd (marks !! n)) i o
                Nothing
                  | bufferElems i < size -> return (InputUnderflow, i, o)
                  | otherwise -> do
                      start <- mapM (\j -> readWord8Buf (bufRaw i) (bufL i + j)) [0 .. size - 1]
                      let found = [n | (n, (s, _)) <- zip [0 ..] marks, s == start]
                          n = case found of x : _ -> x; [] -> 0
                      writeIORef known (Just n)
                      decodeWith (snd (marks !! n)) (if null found then i else bufferRemove size i) o
        return (BufferCodec go (recoverDecode m) (return ()) (readIORef known) (writeIORef known)),
      mkTextEncoder = do
        done <- newIORef False
        let go i o =
              readIORef done >>= \d ->
                if d
                  then encodeWith bytes i o
                  else
                    if bufferAvailable o < length mark
                      then return (OutputUnderflow, i, o)
                      else do
                        writeIORef done True
                        sequence_ (zipWith (writeWord8Buf (bufRaw o)) [bufR o ..] mark)
                        encodeWith bytes i (bufferAdd (length mark) o)
        return (BufferCodec go (recoverEncode m) (return ()) (readIORef done) (writeIORef done))
    }

mkUTF8, mkUTF8_bom, mkUTF16, mkUTF16le, mkUTF16be, mkUTF32, mkUTF32le, mkUTF32be, mkLatin1, mkLatin1_checked, mkAscii :: CodingFailureMode -> TextEncoding
mkUTF8 = encodingWith "UTF-8" decodeUtf8Step encodeUtf8Char
mkUTF8_bom = encodingWithMark "UTF-8BOM" bom [(bom, decodeUtf8Step)] encodeUtf8Char
  where
    bom = [0xef, 0xbb, 0xbf]
mkUTF16 = encodingWithMark "UTF-16" [0xfe, 0xff] [([0xfe, 0xff], decodeUtf16Step True), ([0xff, 0xfe], decodeUtf16Step False)] (encodeUtf16Char True)
mkUTF16le = encodingWith "UTF16-LE" (decodeUtf16Step False) (encodeUtf16Char False)
mkUTF16be = encodingWith "UTF-16BE" (decodeUtf16Step True) (encodeUtf16Char True)
mkUTF32 = encodingWithMark "UTF-32" [0, 0, 0xfe, 0xff] [([0, 0, 0xfe, 0xff], decodeUtf32Step True), ([0xff, 0xfe, 0, 0], decodeUtf32Step False)] (encodeUtf32Char True)
mkUTF32le = encodingWith "UTF-32LE" (decodeUtf32Step False) (encodeUtf32Char False)
mkUTF32be = encodingWith "UTF-32BE" (decodeUtf32Step True) (encodeUtf32Char True)
mkLatin1 = encodingWith "ISO-8859-1" byteStep (Just . (: []) . fromIntegral . ord)
mkLatin1_checked = encodingWith "ISO-8859-1" byteStep (upTo 255)
mkAscii = encodingWith "ASCII" (\at n -> byteStep at n >>= \s -> return (case s of Step _ c | c > '\x7f' -> Wrong; _ -> s)) (upTo 127)

byteStep :: (Int -> IO Word8) -> Int -> IO Step
byteStep at _ = Step 1 . chr . fromIntegral <$> at 0

upTo :: Int -> Char -> Maybe [Word8]
upTo n c = if ord c > n then Nothing else Just [fromIntegral (ord c)]

char8, utf8_bom, utf16, utf16le, utf16be, utf32, utf32le, utf32be :: TextEncoding
-- | One byte for each character, only up to code point 255.
latin1 :: TextEncoding
latin1 = mkLatin1_checked ErrorOnCodingFailure
char8 = mkLatin1 ErrorOnCodingFailure

-- | The usual encoding, and the one that files have unless you set another.
utf8 :: TextEncoding
utf8 = mkUTF8 ErrorOnCodingFailure

utf8_bom = mkUTF8_bom ErrorOnCodingFailure

utf16 = mkUTF16 ErrorOnCodingFailure

utf16le = mkUTF16le ErrorOnCodingFailure

utf16be = mkUTF16be ErrorOnCodingFailure

utf32 = mkUTF32 ErrorOnCodingFailure

utf32le = mkUTF32le ErrorOnCodingFailure

utf32be = mkUTF32be ErrorOnCodingFailure

-- | The encoding of the system's language settings.
localeEncoding :: TextEncoding
localeEncoding = utf8

-- | An encoding by its name, such as @"UTF-16LE"@.
mkTextEncoding :: String -> IO TextEncoding
mkTextEncoding s = case (lookup name table, lookup suffix modes) of
  (Just e, Just m) -> return (e m)
  _ -> ioError (IOError Nothing NoSuchThing "mkTextEncoding" ("unknown encoding:" ++ s) Nothing Nothing)
  where
    (start, suffix) = break (== '/') s
    name = filter (/= '-') (map toUpper start)
    modes = [(codingFailureModeSuffix m, m) | m <- [ErrorOnCodingFailure, IgnoreCodingFailure, TransliterateCodingFailure, RoundtripFailure]]
    table =
      [ ("UTF8", mkUTF8),
        ("UTF8BOM", mkUTF8_bom),
        ("UTF16", mkUTF16),
        ("UTF16LE", mkUTF16le),
        ("UTF16BE", mkUTF16be),
        ("UTF32", mkUTF32),
        ("UTF32LE", mkUTF32le),
        ("UTF32BE", mkUTF32be),
        ("LATIN1", mkLatin1_checked),
        ("ISO88591", mkLatin1_checked),
        ("ASCII", mkAscii),
        ("USASCII", mkAscii),
        ("BINARY", mkLatin1)
      ]

-- | The numbers of the runtime. 8 more means a mark at the start.
encodingNumbers :: [(String, Int)]
encodingNumbers = [("UTF-8", 0), ("ISO-8859-1", 1), ("UTF16-LE", 2), ("UTF-16BE", 3), ("UTF-32LE", 4), ("UTF-32BE", 5), ("UTF-8BOM", 8), ("UTF-16", 11), ("UTF-32", 13)]

encodingOf :: Int -> Maybe TextEncoding
encodingOf n = case n of
  0 -> Just utf8
  2 -> Just utf16le
  3 -> Just utf16be
  4 -> Just utf32le
  5 -> Just utf32be
  8 -> Just utf8_bom
  11 -> Just utf16
  13 -> Just utf32
  _ -> Nothing
