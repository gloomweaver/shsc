{-# LANGUAGE NoImplicitPrelude #-}

module System.IO (IO, FilePath, Handle, IOMode (..), BufferMode (..), stdin, stdout, stderr, withFile, openFile, hClose, readFile, readFile', writeFile, appendFile, hSetBuffering, hGetBuffering, hFlush, hIsEOF, isEOF, hLookAhead, hSetEcho, hGetEcho, hGetChar, hGetLine, hGetContents, hGetContents', hPutChar, hPutStr, hPutStrLn, hPrint, interact, putChar, putStr, putStrLn, print, getChar, getLine, getContents, getContents', readIO, readLn, hSetBinaryMode, hSetEncoding, TextEncoding, utf8, latin1, hReady, hWaitForInput, fixIO, hIsOpen, hIsClosed, hIsReadable, hIsWritable, hSetNewlineMode, NewlineMode (..), Newline (..), noNewlineTranslation, universalNewlineMode, nativeNewline) where

import Control.Monad.Fix
import Shsc.Base hiding (utf8)

data TextEncoding = TextEncoding String

instance Show TextEncoding where show (TextEncoding n) = n

utf8, latin1 :: TextEncoding
utf8 = TextEncoding "UTF-8"
latin1 = TextEncoding "ISO-8859-1"

data Newline = LF | CRLF deriving (Eq, Ord, Show, Read)

data NewlineMode = NewlineMode {inputNL :: Newline, outputNL :: Newline} deriving (Eq, Ord, Show, Read)

nativeNewline :: Newline
nativeNewline = LF

noNewlineTranslation, universalNewlineMode :: NewlineMode
noNewlineTranslation = NewlineMode LF LF
universalNewlineMode = NewlineMode CRLF LF

hSetNewlineMode :: Handle -> NewlineMode -> IO ()
hSetNewlineMode _ _ = return ()

hSetBinaryMode :: Handle -> Bool -> IO ()
hSetBinaryMode _ _ = return ()

hSetEncoding :: Handle -> TextEncoding -> IO ()
hSetEncoding _ _ = return ()

hGetEcho :: Handle -> IO Bool
hGetEcho h = fmap (/= 0) (getProp h 2)

hReady :: Handle -> IO Bool
hReady h = fmap not (hIsEOF h)

hWaitForInput :: Handle -> Int -> IO Bool
hWaitForInput h _ = hReady h

hIsOpen, hIsClosed, hIsReadable, hIsWritable :: Handle -> IO Bool
hIsOpen h = fmap (\s -> s /= -2 && s /= -4) (getProp h 0)
hIsClosed h = fmap (== -2) (getProp h 0)
hIsReadable h = fmap (== 0) (getProp h 0)
hIsWritable h = fmap (== -3) (getProp h 0)

getContents' :: IO String
getContents' = hGetContents' stdin

readFile' :: FilePath -> IO String
readFile' name = openFile name ReadMode >>= hGetContents'

fixIO :: (a -> IO a) -> IO a
fixIO = mfix
