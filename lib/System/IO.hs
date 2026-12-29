{-# LANGUAGE NoImplicitPrelude #-}

-- | Reading and writing files.
module System.IO (IO, FilePath, Handle, IOMode (..), BufferMode (..), stdin, stdout, stderr, withFile, openFile, hClose, readFile, readFile', writeFile, appendFile, hSetBuffering, hGetBuffering, hFlush, hIsEOF, isEOF, hLookAhead, hSetEcho, hGetEcho, hGetChar, hGetLine, hGetContents, hGetContents', hPutChar, hPutStr, hPutStrLn, hPrint, interact, putChar, putStr, putStrLn, print, getChar, getLine, getContents, getContents', readIO, readLn, hSetBinaryMode, hSetEncoding, TextEncoding, utf8, latin1, char8, utf8_bom, utf16, utf16le, utf16be, utf32, utf32le, utf32be, localeEncoding, mkTextEncoding, hGetEncoding, hFileSize, hSetFileSize, SeekMode (..), hSeek, hTell, hIsSeekable, hIsTerminalDevice, hShow, HandlePosn, hGetPosn, hSetPosn, hGetBuf, hGetBufSome, hGetBufNonBlocking, hPutBuf, hPutBufNonBlocking, openBinaryFile, withBinaryFile, openTempFile, openBinaryTempFile, openTempFileWithDefaultPermissions, openBinaryTempFileWithDefaultPermissions, nativeNewlineMode, hReady, hWaitForInput, fixIO, hIsOpen, hIsClosed, hIsReadable, hIsWritable, hSetNewlineMode, NewlineMode (..), Newline (..), noNewlineTranslation, universalNewlineMode, nativeNewline) where

import Control.Monad.Fix
import Shsc.Base hiding (utf8)
import Shsc.Codec
import Shsc.IO

-- | The whole input, read at once.
getContents' :: IO String
getContents' = hGetContents' stdin

-- | The contents of a file, read at once. Unlike with 'readFile', the file can be written
-- right after.
readFile' :: FilePath -> IO String
readFile' name = openFile name ReadMode >>= hGetContents'

-- | Runs an action that can refer to its own result, which must not be evaluated too early.
fixIO :: (a -> IO a) -> IO a
fixIO = mfix
