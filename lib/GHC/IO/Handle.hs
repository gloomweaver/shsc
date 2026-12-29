-- | Everything about handles except opening them.
module GHC.IO.Handle (Handle, BufferMode (..), mkFileHandle, mkDuplexHandle, hFileSize, hSetFileSize, hIsEOF, isEOF, hLookAhead, hSetBuffering, hSetBinaryMode, hSetEncoding, hGetEncoding, hFlush, hFlushAll, hDuplicate, hDuplicateTo, hClose, hClose_help, LockMode (..), hLock, hTryLock, HandlePosition, HandlePosn (..), hGetPosn, hSetPosn, SeekMode (..), hSeek, hTell, hIsOpen, hIsClosed, hIsReadable, hIsWritable, hGetBuffering, hIsSeekable, hSetEcho, hGetEcho, hShow, hWaitForInput, hGetChar, hGetLine, hGetContents, hGetContents', hPutChar, hPutStr, hGetBuf, hGetBufNonBlocking, hPutBuf, hPutBufNonBlocking, hIsTerminalDevice, hSetNewlineMode, NewlineMode (..), Newline (..), nativeNewline, noNewlineTranslation, universalNewlineMode, nativeNewlineMode) where

import GHC.IO.Handle.Internals (mkDuplexHandle)
import Shsc.Handle (hClose_help, mkFileHandle)
import Shsc.IO (HandlePosn (..), LockMode (..), hDuplicate, hDuplicateTo, hLock, hTryLock)
import System.IO

type HandlePosition = Integer

-- | Writes out what is waiting, and gives back what was read ahead.
hFlushAll :: Handle -> IO ()
hFlushAll h = hIsWritable h >>= \w -> if w then hFlush h else return ()
