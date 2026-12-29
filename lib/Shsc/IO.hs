{-# LANGUAGE MagicHash #-}

-- | Files beyond reading and writing text: positions, encodings, blocks of
-- bytes, temporary files.
module Shsc.IO where

import Foreign.C.String
import Shsc.Base hiding (utf8)
import Shsc.Codec
import Shsc.Foreign
import Prelude ()

foreign import prim "c:hs_open_fd" openFd# :: Int# -> Int# -> World# -> Ret# Addr#

foreign import prim "c:hs_open_temp" openTemp# :: Addr# -> Int# -> Int# -> World# -> Ret# Addr#

foreign import prim "c:hs_file_read" read# :: Addr# -> Addr# -> Int# -> Int# -> World# -> Ret# Int#

foreign import prim "c:hs_file_write" write# :: Addr# -> Addr# -> Int# -> World# -> Ret# Int#

foreign import prim "c:hs_tell" tell# :: Addr# -> World# -> Ret# Int#

foreign import prim "c:hs_seek" seek# :: Addr# -> Int# -> Int# -> World# -> Ret# Int#

foreign import prim "c:hs_file" file# :: Addr# -> Int# -> World# -> Ret# Int#

foreign import prim "c:hs_set_size" setSize# :: Addr# -> Int# -> World# -> Ret# Int#

foreign import prim "c:hs_set_text" setText# :: Addr# -> Int# -> Int# -> Int# -> World# -> Ret# Int#

foreign import prim "c:hs_default_text" defaultText# :: Int# -> World# -> Ret# Int#

foreign import prim "c:hs_duplicate" duplicate# :: Addr# -> World# -> Ret# Addr#

foreign import prim "c:hs_duplicate_to" duplicateTo# :: Addr# -> Addr# -> World# -> Ret# Int#

foreign import prim "c:hs_lock" lock# :: Addr# -> Int# -> Int# -> World# -> Ret# Int#

foreign import prim "c:hs_ready" ready# :: Addr# -> Int# -> World# -> Ret# Int#

int# :: (World# -> Ret# Int#) -> IO Int
int# f = IO (\w -> case f w of Ret# n -> Ret# (I# n))

failing :: String -> Handle -> IO Int -> IO Int
failing loc h io = open loc h >> io >>= \n -> if n < 0 then errnoError loc (Just (show h)) else return n

-- | Fails for a closed handle.
open :: String -> Handle -> IO ()
open loc h = void (getProp h 0 >>= \s -> checked loc h (if s == -2 || s == -4 then s else 0))

data Newline = LF | CRLF deriving (Eq, Ord, Show, Read)

data NewlineMode = NewlineMode {inputNL :: Newline, outputNL :: Newline} deriving (Eq, Ord, Show, Read)

nativeNewline :: Newline
nativeNewline = LF

noNewlineTranslation, universalNewlineMode, nativeNewlineMode :: NewlineMode
noNewlineTranslation = NewlineMode LF LF
universalNewlineMode = NewlineMode CRLF LF
nativeNewlineMode = NewlineMode LF LF

-- | What was set, as the runtime stores it: encoding, input and output newlines.
setText :: Handle -> Int -> Newline -> Newline -> IO ()
setText (Handle _ a) (I# e) i o = void (int# (setText# a e (nl i) (nl o)))
  where
    nl CRLF = 1#
    nl LF = 0#

hSetNewlineMode :: Handle -> NewlineMode -> IO ()
hSetNewlineMode h (NewlineMode i o) = getProp h 4 >>= \e -> setText h e i o

-- | Sets the encoding of a file.
hSetEncoding :: Handle -> TextEncoding -> IO ()
hSetEncoding h enc = case lookup (textEncodingName enc) encodingNumbers of
  Just e -> getProp h 5 >>= \n -> setText h e (if n `elem` [1, 3] then CRLF else LF) (if n >= 2 then CRLF else LF)
  Nothing -> ioFail UnsupportedOperation "hSetEncoding" ("files cannot have the encoding " ++ textEncodingName enc) h

-- | The encoding of a file, or 'Nothing' for a binary one.
hGetEncoding :: Handle -> IO (Maybe TextEncoding)
hGetEncoding h = fmap encodingOf (getProp h 4)

-- | Turns the conversion of text on or off.
hSetBinaryMode :: Handle -> Bool -> IO ()
hSetBinaryMode h b = setText h (if b then 1 else 0) LF LF

-- | Like 'openFile', with one character for each byte.
openBinaryFile :: FilePath -> IOMode -> IO Handle
openBinaryFile f m = openAs "openBinaryFile" f m >>= \h -> hSetBinaryMode h True >> return h

-- | Like 'withFile', with one character for each byte.
withBinaryFile :: FilePath -> IOMode -> (Handle -> IO r) -> IO r
withBinaryFile name mode = bracket (openAs "withBinaryFile" name mode >>= \h -> hSetBinaryMode h True >> return h) hClose

-- | For files that are opened from now on, and for the standard ones.
setDefaultEncoding :: TextEncoding -> IO ()
setDefaultEncoding enc = case lookup (textEncodingName enc) encodingNumbers of
  Just (I# e) -> void (int# (defaultText# e))
  Nothing -> ioError (IOError Nothing UnsupportedOperation "setLocaleEncoding" ("files cannot have the encoding " ++ textEncodingName enc) Nothing Nothing)

-- | Another handle for the same open file.
hDuplicate :: Handle -> IO Handle
hDuplicate h@(Handle name a) = open "hDuplicate" h >> IO (\w -> case duplicate# a w of Ret# b -> case isNull# b of 0# -> Ret# (Handle name b); _ -> unIO (errnoError "hDuplicate" (Just name)) w)

-- | Makes the second handle stand for the file of the first one.
hDuplicateTo :: Handle -> Handle -> IO ()
hDuplicateTo h@(Handle _ a) (Handle _ b) = open "hDuplicateTo" h >> void (failing "hDuplicateTo" h (int# (duplicateTo# a b)))

data LockMode = SharedLock | ExclusiveLock

-- | Locks a file for other programs too, and waits until that is possible.
hLock :: Handle -> LockMode -> IO ()
hLock h m = void (lockWith "hLock" 0 h m)

-- | Like 'hLock', but gives up when another program has the lock.
hTryLock :: Handle -> LockMode -> IO Bool
hTryLock h m = (== 1) <$> lockWith "hTryLock" 1 h m

-- | Gives the lock back.
hUnlock :: Handle -> IO ()
hUnlock h@(Handle _ a) = void (failing "hUnlock" h (int# (lock# a 2# 0#)))

lockWith :: String -> Int -> Handle -> LockMode -> IO Int
lockWith loc (I# try) h@(Handle _ a) m = failing loc h (int# (lock# a (case m of SharedLock -> 0#; ExclusiveLock -> 1#) try))

-- Positions

-- | What a position is counted from: the start, where it is now, or the end.
data SeekMode = AbsoluteSeek | RelativeSeek | SeekFromEnd deriving (Eq, Ord, Ix, Enum, Read, Show)

data HandlePosn = HandlePosn Handle Integer

instance Eq HandlePosn where HandlePosn h p == HandlePosn i q = h == i && p == q

instance Show HandlePosn where showsPrec p (HandlePosn h pos) = showsPrec p h . showString " at position " . shows pos

hGetPosn :: Handle -> IO HandlePosn
hGetPosn h = fmap (HandlePosn h) (hTell h)

hSetPosn :: HandlePosn -> IO ()
hSetPosn (HandlePosn h i) = hSeek h AbsoluteSeek i

-- | Moves to another position in a file.
hSeek :: Handle -> SeekMode -> Integer -> IO ()
hSeek h@(Handle _ a) m n = case (fromEnum m, fromInteger n) of
  (I# k, I# o) -> void (failing "hSeek" h (int# (seek# a k o)))

-- | The size of a file in bytes.
hFileSize :: Handle -> IO Integer
-- | The position in a file, in bytes.
hTell :: Handle -> IO Integer
hTell h@(Handle _ a) = fmap toInteger (failing "hTell" h (int# (tell# a)))
hFileSize h@(Handle _ a) =
  open "hFileSize" h >> int# (file# a 0#) >>= \n ->
    if n == -2 then ioFail InappropriateType "hFileSize" "not a regular file" h else fmap toInteger (failing "hFileSize" h (return n))

-- | Cuts a file off or makes it longer.
hSetFileSize :: Handle -> Integer -> IO ()
hSetFileSize h@(Handle _ a) n = case fromInteger n of I# k -> void (failing "hSetFileSize" h (int# (setSize# a k)))

-- | Is there something to read now?
hReady :: Handle -> IO Bool
-- | Can it move to another position?
hIsSeekable :: Handle -> IO Bool
hIsSeekable h@(Handle _ a) = open "hIsSeekable" h >> fmap (/= 0) (int# (file# a 1#))

-- | Is it a terminal?
hIsTerminalDevice :: Handle -> IO Bool
hIsTerminalDevice h@(Handle _ a) = open "hIsTerminalDevice" h >> fmap (/= 0) (int# (file# a 2#))

-- | Is it open?
hIsOpen :: Handle -> IO Bool
hIsOpen h = fmap (\s -> s /= -2 && s /= -4) (getProp h 0)

-- | Is it closed?
hIsClosed :: Handle -> IO Bool
hIsClosed h = fmap (== -2) (getProp h 0)

-- | Can it be read from?
hIsReadable :: Handle -> IO Bool
hIsReadable h = open "hIsReadable" h >> fmap (== 0) (getProp h 0)

-- | Can it be written to?
hIsWritable :: Handle -> IO Bool
hIsWritable h = open "hIsWritable" h >> fmap (/= 0) (getProp h 6)

-- | Does the terminal show what is typed?
hGetEcho :: Handle -> IO Bool
hGetEcho h = fmap (/= 0) (getProp h 2)

hReady h = hWaitForInput h 0

-- | Waits for input for this many milliseconds at most, and tells if there is some.
hWaitForInput :: Handle -> Int -> IO Bool
hWaitForInput h@(Handle _ a) (I# ms) =
  open "hWaitForInput" h >> int# (ready# a ms) >>= \n -> case n of
    -1 -> ioFail EOF "hWaitForInput" "end of file" h
    _ -> fmap (/= 0) (checked "hWaitForInput" h n)

hShow :: Handle -> IO String
hShow h = return ("{" ++ show h ++ "}")

-- | The file descriptor.
handleFd :: Handle -> IO Int
handleFd (Handle _ a) = int# (file# a 3#)

fdHandle :: String -> Int -> IOMode -> IO Handle
fdHandle name (I# fd) m = case fromEnum m of I# k -> IO (\w -> case openFd# fd k w of Ret# a -> Ret# (Handle name a))

-- Blocks of bytes

readWith :: Int -> String -> Handle -> Ptr a -> Int -> IO Int
readWith (I# how) loc h@(Handle _ a) (Ptr p) n@(I# k)
  | n < 0 = ioFail InvalidArgument loc ("illegal buffer size " ++ showsPrec 9 n "") h
  | otherwise = int# (read# a p k how) >>= checked loc h

hGetBufSome, hGetBufNonBlocking, hPutBufNonBlocking :: Handle -> Ptr a -> Int -> IO Int
-- | Reads this many bytes into memory. The result is smaller only at the end of the file.
hGetBuf :: Handle -> Ptr a -> Int -> IO Int
hGetBuf = readWith 0 "hGetBuf"
hGetBufSome = readWith 1 "hGetBufSome"
hGetBufNonBlocking = readWith 2 "hGetBufNonBlocking"
hPutBufNonBlocking h p n = hPutBuf h p n >> return n

-- | Writes this many bytes from memory.
hPutBuf :: Handle -> Ptr a -> Int -> IO ()
hPutBuf h@(Handle _ a) (Ptr p) n@(I# k)
  | n < 0 = ioFail InvalidArgument "hPutBuf" ("illegal buffer size " ++ showsPrec 9 n "") h
  | otherwise = void (int# (write# a p k) >>= checked "hPutBuf" h)

-- Temporary files

openTempFileWithDefaultPermissions, openBinaryTempFileWithDefaultPermissions :: FilePath -> String -> IO (FilePath, Handle)
-- | Makes a new file in a folder, with a name like the given one. Nobody deletes it for you.
openTempFile :: FilePath -> String -> IO (FilePath, Handle)
openTempFile = temp "openTempFile" 0 False

-- | Like 'openTempFile', with one character for each byte.
openBinaryTempFile :: FilePath -> String -> IO (FilePath, Handle)
openBinaryTempFile = temp "openBinaryTempFile" 0 True

openTempFileWithDefaultPermissions = temp "openTempFileWithDefaultPermissions" 0o666 False

openBinaryTempFileWithDefaultPermissions = temp "openBinaryTempFileWithDefaultPermissions" 0o666 True

temp :: String -> Int -> Bool -> FilePath -> String -> IO (FilePath, Handle)
temp loc (I# perm) binary dir template
  | '/' `elem` template = ioError (userError ("openTempFile': Template string must not contain path separator characters: " ++ template))
  | otherwise =
      withCStringLen
        ext
        ( \(_, I# n) ->
            withCString
              path
              ( \p@(Ptr a) ->
                  IO
                    ( \w -> case openTemp# a n perm w of
                        Ret# f -> case isNull# f of
                          0# -> unIO (peekCString p >>= \name -> let h = Handle name f in hSetBinaryMode h binary >> return (name, h)) w
                          _ -> unIO (errnoError loc (Just path)) w
                    )
              )
        )
  where
    (base, ext) = case break (== '.') (reverse template) of
      (rev, []) -> (reverse rev, [])
      (rev, _ : rest) -> (reverse rest, '.' : reverse rev)
    path = (if null dir then "" else if last dir == '/' then dir else dir ++ "/") ++ base ++ "XXXXXX" ++ ext
