{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

-- | The insides of handles as GHC shows them, for libraries that work on the
-- buffers. A `Handle__` here is a view that `withHandle` makes: its byte
-- buffer is the one of the runtime, and what was taken from it or put into it
-- goes back when the action ends. No other thread runs in between, unless the
-- action waits.
module Shsc.Handle where

import Control.Exception (bracket_, onException)
import Data.IORef
import Data.Int (Int32)
import Data.Typeable (Typeable, cast)
import Data.Word (Word32, Word64, Word8)
import Foreign.C.Types (CInt)
import Foreign.ForeignPtr
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (copyBytes, moveBytes)
import Foreign.Ptr hiding (Ptr)
import Foreign.Storable
import GHC.ForeignPtr (unsafeForeignPtrToPtr)
import GHC.IO.BufferedIO (BufferedIO (emptyWriteBuffer, fillReadBuffer, fillReadBuffer0, flushWriteBuffer0), readBuf, readBufNonBlocking, writeBuf, writeBufNonBlocking)
import qualified GHC.IO.BufferedIO as Buffered
import GHC.IO.Device
import GHC.IO.Exception (unsupportedOperation)
import GHC.Ptr (Ptr (..))
import Shsc.Base (Addr#, BufferMode (..), Handle (..), IO (..), IOErrorType (..), IOMode (..), Int (..), Int#, Ret# (..), World#, getProp, hClose, hFlush, hold#, ioFail, setProp)
import qualified Shsc.Base as B
import Shsc.Codec hiding (close)
import Shsc.Conc (MVar, newMVar)
import Shsc.IO hiding (open)
import Prelude hiding (read)

foreign import prim "c:hs_view_get" viewGet# :: Addr# -> Int# -> World# -> Ret# Int#

foreign import prim "c:hs_view_put" viewPut# :: Addr# -> Int# -> Int# -> Int# -> World# -> Ret# Int#

foreign import prim "c:hs_fd_read" fdRead# :: Addr# -> Addr# -> Int# -> World# -> Ret# Int#

foreign import prim "c:hs_decode" decode# :: Addr# -> Addr# -> Int# -> World# -> Ret# Int#

foreign import prim "c:hs_decoded" decoded# :: Addr# -> Int# -> World# -> Ret# Int#

foreign import prim "c:hs_encode" encode# :: Addr# -> Addr# -> Int# -> World# -> Ret# Int#

foreign import prim "c:hs_unread" unread# :: Addr# -> Addr# -> Int# -> World# -> Ret# Int#

-- Devices

-- | The only kind of device there is: an open file. `fdFD` is its number.
data FD = FD {fdFD :: !CInt, fdIsNonBlocking :: !Int, fdHandleOf :: Maybe Handle}

instance Show FD where show = show . fdFD

-- | The handle of a device, made when it has none yet.
fdToFile :: FD -> IO Handle
fdToFile d = maybe (fdHandle ("<fd:" ++ show d ++ ">") (fromIntegral (fdFD d)) ReadWriteMode) return (fdHandleOf d)

instance RawIO FD where
  read d (Ptr p) _ (I# n) = do
    h@(Handle _ a) <- fdToFile d
    int# (fdRead# a p n) >>= B.checked "read" h
  readNonBlocking d p o n = do
    ok <- ready d False 0
    if ok then (\k -> if k == 0 then Nothing else Just k) <$> read d p o n else return (Just 0)
  write d p _ n = do
    h <- fdToFile d
    hPutBuf h p n
    hFlush h
  writeNonBlocking d p o n = write d p o n >> return n

instance IODevice FD where
  ready d _ ms = fdToFile d >>= \h -> hWaitForInput h ms
  close d = fdToFile d >>= hClose
  isTerminal d = fdToFile d >>= hIsTerminalDevice
  isSeekable d = fdToFile d >>= hIsSeekable
  seek d m n = fdToFile d >>= \h -> hSeek h m n >> hTell h
  tell d = fdToFile d >>= hTell
  getSize d = fdToFile d >>= hFileSize
  setSize d n = fdToFile d >>= \h -> hSetFileSize h n
  setEcho d b = fdToFile d >>= \h -> B.hSetEcho h b
  getEcho d = fdToFile d >>= hGetEcho
  devType d = (\s -> if s then RegularFile else Stream) <$> isSeekable d

instance BufferedIO FD where
  newBuffer _ = newByteBuffer 8192
  fillReadBuffer = readBuf
  fillReadBuffer0 = readBufNonBlocking
  flushWriteBuffer = writeBuf
  flushWriteBuffer0 = writeBufNonBlocking

-- Handles

data HandleType = ClosedHandle | SemiClosedHandle | ReadHandle | WriteHandle | AppendHandle | ReadWriteHandle deriving (Eq)

instance Show HandleType where
  show t = case t of
    ClosedHandle -> "closed"
    SemiClosedHandle -> "semi-closed"
    ReadHandle -> "readable"
    WriteHandle -> "writable"
    AppendHandle -> "writable (append)"
    ReadWriteHandle -> "readable and writable"

isReadableHandleType, isWritableHandleType, isReadWriteHandleType, isAppendHandleType :: HandleType -> Bool
isReadableHandleType t = t == ReadHandle || t == ReadWriteHandle
isWritableHandleType t = t `elem` [AppendHandle, WriteHandle, ReadWriteHandle]
isReadWriteHandleType = (== ReadWriteHandle)
isAppendHandleType = (== AppendHandle)

data BufferList e = BufferListNil | BufferListCons (RawBuffer e) (BufferList e)

data Handle__ = forall dev. (RawIO dev, IODevice dev, BufferedIO dev, Typeable dev) => Handle__
  { haDevice :: !dev,
    haType :: HandleType,
    haByteBuffer :: !(IORef (Buffer Word8)),
    haBufferMode :: BufferMode,
    haCharBuffer :: !(IORef CharBuffer),
    haBuffers :: !(IORef (BufferList Char)),
    haCodec :: Maybe TextEncoding,
    haInputNL :: Newline,
    haOutputNL :: Newline,
    haOtherSide :: Maybe (MVar Handle__),
    haHandle :: Handle,
    -- | Not a view but only a picture of the handle, which closes nothing.
    haLent :: Bool,
    -- | How many characters the last reading gave.
    haDecoded :: !(IORef Int)
  }

view :: Handle -> Int -> IO Int
view (Handle _ a) (I# k) = int# (viewGet# a k)

viewPut :: Handle -> Int -> Int -> Int -> IO ()
viewPut (Handle _ a) (I# l) (I# r) (I# o) = () <$ int# (viewPut# a l r o)

-- | The buffer of the runtime, for reading or writing.
byteBuffer :: Handle -> BufferState -> IO (Buffer Word8)
byteBuffer h s = do
  size <- view h 5
  p <- view h (if s == ReadBuffer then 0 else 3)
  raw <- newForeignPtr_ (nullPtr `plusPtr` p)
  (l, r) <- if s == ReadBuffer then (,) <$> view h 1 <*> view h 2 else (,) 0 <$> view h 4
  return (Buffer raw s size 0 l r)

handleType :: Handle -> IO HandleType
handleType h = do
  s <- getProp h 0
  w <- getProp h 6
  return
    ( case s of
        -2 -> ClosedHandle
        -4 -> SemiClosedHandle
        0
          | w /= 0 -> ReadWriteHandle
          | otherwise -> ReadHandle
        _ -> WriteHandle
    )

-- | A view of the handle.
open__ :: Handle -> BufferState -> IO Handle__
open__ h s = do
  t <- handleType h
  fd <- if t == ClosedHandle then return (-1) else handleFd h
  bytes <- byteBuffer h s >>= newIORef
  chars <- newCharBuffer (if s == ReadBuffer then 2048 else 0) s >>= \b -> newIORef b {bufSize = 2048}
  mode <- B.hGetBuffering h
  spare <- newIORef BufferListNil
  codec <- getProp h 4
  nl <- getProp h 5
  decoded <- newIORef 0
  return
    Handle__
      { haDevice = FD (fromIntegral fd) 0 (Just h),
        haType = t,
        haByteBuffer = bytes,
        haBufferMode = mode,
        haCharBuffer = chars,
        haBuffers = spare,
        haCodec = encodingOf codec,
        haInputNL = if odd nl then CRLF else LF,
        haOutputNL = if nl >= 2 then CRLF else LF,
        haOtherSide = Nothing,
        haHandle = h,
        haLent = False,
        haDecoded = decoded
      }

-- | Tells the runtime how much of its buffer was used.
putBytes :: Handle__ -> IO ()
putBytes h_ = do
  let h@(Handle _ a) = haHandle h_
  b <- readIORef (haByteBuffer h_)
  own <- view h (if isWriteBuffer b then 3 else 0)
  l <- view h 1
  r <- view h 2
  o <- view h 4
  let mine = unsafeForeignPtrToPtr (bufRaw b) == nullPtr `plusPtr` own
      from p = p `plusPtr` bufL b
  if isWriteBuffer b
    then
      if mine && bufL b == 0
        then viewPut h l r (bufR b)
        else do
          viewPut h l r (if mine then 0 else o)
          withBuffer b (\p -> hPutBuf h (from p) (bufferElems b))
    else
      if mine
        then viewPut h (bufL b) (bufR b) o
        else withBuffer b (\p -> case (from p, bufferElems b) of (Ptr q, I# n) -> viewPut h 0 0 o >> int# (unread# a q n) >>= B.checked "read" h >> return ())

getBytes :: Handle__ -> IO ()
getBytes h_ = do
  b <- readIORef (haByteBuffer h_)
  byteBuffer (haHandle h_) (bufState b) >>= writeIORef (haByteBuffer h_)

-- | Runs something on the handle itself in the middle of a view.
throughHandle :: Handle__ -> IO a -> IO a
throughHandle h_ io = putBytes h_ >> io >>= \x -> getBytes h_ >> return x

-- | Characters that were read but not used are read again later.
flushCharReadBuffer :: Handle__ -> IO ()
flushCharReadBuffer h_ = do
  b <- readIORef (haCharBuffer h_)
  n <- readIORef (haDecoded h_)
  if isWriteBuffer b || isEmptyBuffer b
    then return ()
    else do
      let left = bufferElems b
          Handle _ a = haHandle h_
      throughHandle h_ $
        if left <= n
          then case n - left of I# k -> () <$ int# (decoded# a k)
          else
            -- Only a return that a line feed might have followed.
            allocaBytes 1 (\p@(Ptr q) -> poke p (13 :: Word8) >> int# (unread# a q 1#) >> return ())
      writeIORef (haCharBuffer h_) b {bufL = 0, bufR = 0}
      writeIORef (haDecoded h_) 0

flushCharBuffer, flushByteReadBuffer, flushByteWriteBuffer, flushWriteBuffer, flushBuffer :: Handle__ -> IO ()
flushCharBuffer = flushCharReadBuffer
flushByteReadBuffer _ = return ()
flushByteWriteBuffer = flushWriteBuffer
flushWriteBuffer h_ = do
  b <- readIORef (haByteBuffer h_)
  if isWriteBuffer b then throughHandle h_ (hFlush (haHandle h_)) else return ()
flushBuffer h_ = flushCharReadBuffer h_ >> flushWriteBuffer h_

-- | Some more characters; fails at the end of the file.
readTextDevice, readTextDeviceNonBlocking :: Handle__ -> CharBuffer -> IO CharBuffer
readTextDevice h_ b = do
  let Handle _ a = haHandle h_
      room = bufferAvailable b
  n <-
    withBuffer
      b
      ( \p -> case (p `plusPtr` (bufR b * charSize), room) of
          (Ptr q, I# k) -> throughHandle h_ (int# (decode# a q k))
      )
  writeIORef (haDecoded h_) n
  if n == 0 then ioe_EOF else return (bufferAdd n b)
readTextDeviceNonBlocking = readTextDevice

-- | Writes characters without changing newlines.
writeCharBuffer :: Handle__ -> CharBuffer -> IO ()
writeCharBuffer h_ b =
  withBuffer
    b
    ( \p -> case (p `plusPtr` (bufL b * charSize), bufferElems b) of
        (Ptr q, I# n) -> throughHandle h_ (int# (encode# a q n) >>= B.checked "hPutStr" h >> return ())
    )
  where
    h@(Handle _ a) = haHandle h_

-- | Raw buffer, size, how many characters; whether to write them out and
-- whether the buffer can be used again.
commitBuffer' :: RawCharBuffer -> Int -> Int -> Bool -> Bool -> Handle__ -> IO CharBuffer
commitBuffer' raw size count flush release h_ = do
  writeCharBuffer h_ (Buffer raw WriteBuffer size 0 0 count)
  if flush || haBufferMode h_ == NoBuffering then flushWriteBuffer h_ else return ()
  if release then modifyIORef (haBuffers h_) (BufferListCons raw) else return ()
  return (emptyBuffer raw size WriteBuffer)

withView :: BufferState -> String -> Handle -> (Handle__ -> IO (Handle__, a)) -> IO a
withView s loc h f =
  bracket_ (holding 1#) (holding 0#) $ do
    h_ <- open__ h s
    let done x = if haType h_ == ClosedHandle then return () else flushCharReadBuffer x >> putBytes x
    (new, r) <- f h_ `B.catch` (\e -> done h_ >> ioError (augmentIOError e loc h)) `onException` done h_
    t <- handleType h
    if t == ClosedHandle then return () else done new
    case haType new of
      ClosedHandle | t /= ClosedHandle -> hClose h
      SemiClosedHandle -> setProp h 0 (-4)
      _ -> return ()
    return r
  where
    holding n = IO (\w -> case hold# n w of Ret# _ -> Ret# ())

withHandle :: String -> Handle -> (Handle__ -> IO (Handle__, a)) -> IO a
withHandle loc h f = do
  t <- handleType h
  withView (if t == WriteHandle then WriteBuffer else ReadBuffer) loc h f

withHandle_ :: String -> Handle -> (Handle__ -> IO a) -> IO a
withHandle_ loc h f = withHandle loc h (\h_ -> (,) h_ <$> f h_)

withAllHandles__ :: String -> Handle -> (Handle__ -> IO Handle__) -> IO ()
withAllHandles__ loc h f = withHandle loc h (\h_ -> flip (,) () <$> f h_)

wantReadableHandle, wantWritable :: String -> Handle -> (Handle__ -> IO (Handle__, a)) -> IO a
wantReadableHandle loc h f = getProp h 0 >>= B.checked loc h >> withView ReadBuffer loc h f
wantWritable loc h f = do
  w <- getProp h 6
  s <- getProp h 0
  _ <- B.checked loc h (if s == -2 || s == -4 then s else 0)
  if w == 0 then ioFail IllegalOperation loc "handle is not open for writing" h else return ()
  withView WriteBuffer loc h f

wantReadableHandle_, wantWritableHandle, wantSeekableHandle :: String -> Handle -> (Handle__ -> IO a) -> IO a
wantReadableHandle_ loc h f = wantReadableHandle loc h (\h_ -> (,) h_ <$> f h_)
wantWritableHandle loc h f = wantWritable loc h (\h_ -> (,) h_ <$> f h_)
wantSeekableHandle loc h f = do
  ok <- hIsSeekable h
  if ok then withHandle_ loc h f else ioFail IllegalOperation loc "handle is not seekable" h

-- | Closes the handle; an exception on the way comes back as a value.
hClose_help :: Handle__ -> IO (Handle__, Maybe B.SomeException)
hClose_help h_ = do
  r <- B.try (if haLent h_ || haType h_ == ClosedHandle then return () else flushCharReadBuffer h_ >> putBytes h_ >> hClose (haHandle h_))
  return (h_ {haType = ClosedHandle}, either Just (const Nothing) r)

hLookAhead_ :: Handle__ -> IO Char
hLookAhead_ h_ = flushCharReadBuffer h_ >> throughHandle h_ (B.hLookAhead (haHandle h_))

augmentIOError :: B.IOException -> String -> Handle -> B.IOException
augmentIOError e loc h =
  e {B.ioe_handle = Just h, B.ioe_location = loc, B.ioe_filename = maybe (Just (show h)) Just (B.ioe_filename e)}

failWith :: IOErrorType -> String -> IO a
failWith t s = ioError (B.IOError Nothing t "" s Nothing Nothing)

ioe_EOF, ioe_closedHandle, ioe_semiclosedHandle, ioe_notReadable, ioe_notWritable :: IO a
ioe_EOF = failWith EOF ""
ioe_closedHandle = failWith IllegalOperation "handle is closed"
ioe_semiclosedHandle = failWith IllegalOperation "handle is semi-closed"
ioe_notReadable = failWith IllegalOperation "handle is not open for reading"
ioe_notWritable = failWith IllegalOperation "handle is not open for writing"

ioe_bufsiz :: Int -> IO a
ioe_bufsiz n = failWith InvalidArgument ("illegal buffer size " ++ showsPrec 9 n [])

-- | A handle for a device, which has to be an `FD`.
mkFileHandle :: (Typeable dev) => dev -> FilePath -> IOMode -> Maybe TextEncoding -> NewlineMode -> IO Handle
mkFileHandle d name mode enc nl = case cast d of
  Just fd -> fdToHandle' (fdFD fd) Nothing False name mode False >>= \h -> dress h enc nl >> return h
  Nothing -> ioError unsupportedOperation

dress :: Handle -> Maybe TextEncoding -> NewlineMode -> IO ()
dress h enc nl = maybe (hSetBinaryMode h True) (hSetEncoding h) enc >> hSetNewlineMode h nl

-- | Descriptor, kind of device, whether it is a socket, name, mode, whether
-- it is binary.
fdToHandle' :: CInt -> Maybe IODeviceType -> Bool -> FilePath -> IOMode -> Bool -> IO Handle
fdToHandle' fd _ _ name mode binary = do
  h <- fdHandle name (fromIntegral fd) mode
  if binary then hSetBinaryMode h True else return ()
  return h

-- | GHC has an `MVar` in each handle. This one holds a picture of the handle.
lend :: Handle -> MVar Handle__
lend h = B.unsafePerformIO (handleType h >>= \t -> open__ h (if t == WriteHandle then WriteBuffer else ReadBuffer) >>= \h_ -> newMVar h_ {haLent = True})

pattern FileHandle :: FilePath -> MVar Handle__ -> Handle
pattern FileHandle name m <- (\h -> (show h, lend h) -> (name, m))

pattern DuplexHandle :: FilePath -> MVar Handle__ -> MVar Handle__ -> Handle
pattern DuplexHandle name r w <- (const Nothing -> Just (name, r, w))

{-# COMPLETE FileHandle #-}

{-# COMPLETE FileHandle, DuplexHandle #-}

-- | Makes a handle of something that is open. Files are locked by the runtime.
mkFD :: CInt -> IOMode -> Maybe (IODeviceType, t, u) -> Bool -> Bool -> IO (FD, IODeviceType)
mkFD n _ known _ nonBlocking = do
  let d = FD n (fromEnum nonBlocking) Nothing
  t <- maybe (devType d) (\(t, _, _) -> return t) known
  return (d, t)

release :: FD -> IO ()
release _ = return ()

setNonBlockingMode :: FD -> Bool -> IO FD
setNonBlockingMode d b = return d {fdIsNonBlocking = fromEnum b}

mkHandleFromFD :: FD -> IODeviceType -> FilePath -> IOMode -> Bool -> Maybe TextEncoding -> IO Handle
mkHandleFromFD d t name mode _ enc = fdToHandle' (fdFD d) (Just t) False name mode False >>= \h -> dress h enc noNewlineTranslation >> return h

handleToFd :: Handle -> IO FD
handleToFd h = handleFd h >>= \n -> return (FD (fromIntegral n) 0 (Just h))
