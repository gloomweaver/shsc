{-# LANGUAGE NoImplicitPrelude #-}

module System.IO (IO, FilePath, Handle, IOMode (..), BufferMode (..), stdin, stdout, stderr, withFile, openFile, hClose, readFile, readFile', writeFile, appendFile, hSetBuffering, hGetBuffering, hFlush, hIsEOF, isEOF, hLookAhead, hSetEcho, hGetEcho, hGetChar, hGetLine, hGetContents, hGetContents', hPutChar, hPutStr, hPutStrLn, hPrint, interact, putChar, putStr, putStrLn, print, getChar, getLine, getContents, getContents', readIO, readLn, hSetBinaryMode, hSetEncoding, TextEncoding, utf8, latin1, char8, utf8_bom, utf16, utf16le, utf16be, utf32, utf32le, utf32be, localeEncoding, mkTextEncoding, hGetEncoding, hFileSize, hSetFileSize, SeekMode (..), hSeek, hTell, hIsSeekable, hIsTerminalDevice, hShow, HandlePosn, hGetPosn, hSetPosn, hGetBuf, hGetBufSome, hGetBufNonBlocking, hPutBuf, hPutBufNonBlocking, openBinaryFile, withBinaryFile, openTempFile, openBinaryTempFile, openTempFileWithDefaultPermissions, openBinaryTempFileWithDefaultPermissions, nativeNewlineMode, hReady, hWaitForInput, fixIO, hIsOpen, hIsClosed, hIsReadable, hIsWritable, hSetNewlineMode, NewlineMode (..), Newline (..), noNewlineTranslation, universalNewlineMode, nativeNewline) where

import Control.Monad.Fix
import Shsc.Base hiding (utf8)
import Shsc.IO

getContents' :: IO String
getContents' = hGetContents' stdin

readFile' :: FilePath -> IO String
readFile' name = openFile name ReadMode >>= hGetContents'

fixIO :: (a -> IO a) -> IO a
fixIO = mfix
