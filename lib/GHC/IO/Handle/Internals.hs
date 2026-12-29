{-# LANGUAGE RankNTypes #-}

-- | Work on the buffers of a handle. No other thread runs in the meantime unless the action waits.
module GHC.IO.Handle.Internals (withHandle, withHandle', withHandle_, withHandle_', withHandle__', withAllHandles__, wantWritableHandle, wantReadableHandle, wantReadableHandle_, wantSeekableHandle, mkHandle, mkFileHandle, mkFileHandleNoFinalizer, mkDuplexHandle, mkDuplexHandleNoFinalizer, addHandleFinalizer, openTextEncoding, closeTextCodecs, initBufferState, dEFAULT_CHAR_BUFFER_SIZE, flushBuffer, flushWriteBuffer, flushCharReadBuffer, flushCharBuffer, flushByteReadBuffer, flushByteWriteBuffer, readTextDevice, writeCharBuffer, readTextDeviceNonBlocking, decodeByteBuf, augmentIOError, ioe_closedHandle, ioe_semiclosedHandle, ioe_EOF, ioe_notReadable, ioe_notWritable, ioe_finalizedHandle, ioe_bufsiz, hClose_impl, hClose_help, hLookAhead_, HandleFinalizer, handleFinalizer, debugIO, traceIO) where

import Control.Concurrent.MVar
import Data.Typeable (Typeable)
import Debug.Trace (traceIO)
import Shsc.Codec
import Shsc.Handle
import System.IO

type HandleFinalizer = FilePath -> MVar Handle__ -> IO ()

-- These are given the picture of a handle that 'FileHandle' makes.

withHandle' :: String -> Handle -> MVar Handle__ -> (Handle__ -> IO (Handle__, a)) -> IO a
withHandle' loc h _ = withHandle loc h

withHandle_' :: String -> Handle -> MVar Handle__ -> (Handle__ -> IO a) -> IO a
withHandle_' loc h _ = withHandle_ loc h

withHandle__' :: String -> Handle -> MVar Handle__ -> (Handle__ -> IO Handle__) -> IO ()
withHandle__' loc h _ = withAllHandles__ loc h

mkHandle :: (Typeable dev) => dev -> FilePath -> HandleType -> Bool -> Maybe TextEncoding -> NewlineMode -> Maybe HandleFinalizer -> Maybe (MVar Handle__) -> IO Handle
mkHandle d name t _ enc nl _ _ = mkFileHandle d name mode enc nl
  where
    mode = case t of
      WriteHandle -> WriteMode
      AppendHandle -> AppendMode
      ReadWriteHandle -> ReadWriteMode
      _ -> ReadMode

mkFileHandleNoFinalizer :: (Typeable dev) => dev -> FilePath -> IOMode -> Maybe TextEncoding -> NewlineMode -> IO Handle
mkFileHandleNoFinalizer = mkFileHandle

mkDuplexHandle, mkDuplexHandleNoFinalizer :: (Typeable dev) => dev -> FilePath -> Maybe TextEncoding -> NewlineMode -> IO Handle
mkDuplexHandle d name = mkFileHandle d name ReadWriteMode
mkDuplexHandleNoFinalizer = mkDuplexHandle

-- | Handles are closed by hand or when the program ends.
addHandleFinalizer :: Handle -> HandleFinalizer -> IO ()
addHandleFinalizer _ _ = return ()

handleFinalizer :: FilePath -> MVar Handle__ -> IO ()
handleFinalizer _ _ = return ()

openTextEncoding :: Maybe TextEncoding -> HandleType -> (forall es ds. Maybe (TextEncoder es) -> Maybe (TextDecoder ds) -> IO a) -> IO a
openTextEncoding Nothing _ f = f Nothing Nothing
openTextEncoding (Just (TextEncoding _ d e)) t f = do
  d' <- if isReadableHandleType t then Just <$> d else return Nothing
  e' <- if isWritableHandleType t then Just <$> e else return Nothing
  f e' d'

closeTextCodecs :: Handle__ -> IO ()
closeTextCodecs _ = return ()

initBufferState :: HandleType -> BufferState
initBufferState ReadHandle = ReadBuffer
initBufferState _ = WriteBuffer

dEFAULT_CHAR_BUFFER_SIZE :: Int
dEFAULT_CHAR_BUFFER_SIZE = 2048

decodeByteBuf :: Handle__ -> CharBuffer -> IO CharBuffer
decodeByteBuf = readTextDevice

ioe_finalizedHandle :: FilePath -> Handle__
ioe_finalizedHandle name = ioError (userError (name ++ ": handle is finalized")) `seq` error (name ++ ": handle is finalized")

hClose_impl :: Handle -> IO ()
hClose_impl = hClose

debugIO :: String -> IO ()
debugIO _ = return ()
