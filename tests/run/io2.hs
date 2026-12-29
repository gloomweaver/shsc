module Main where

import Control.Exception
import Control.Monad
import Foreign.Marshal.Alloc
import Foreign.Marshal.Array
import Data.Word
import System.Environment
import System.IO
import System.IO.Error

main :: IO ()
main = do
  (f, h) <- openTempFile "/tmp" "shsc.txt"
  print (take 9 f, reverse (take 4 (reverse f)))
  b <- hGetBuffering h
  print (b == LineBuffering)
  hPutStr h "hello\nworld\nλ → x\n"
  hFlush h
  hTell h >>= print
  hFileSize h >>= print
  hSeek h AbsoluteSeek 6
  hGetLine h >>= putStrLn
  hTell h >>= print
  hLookAhead h >>= print
  hTell h >>= print
  hSeek h SeekFromEnd (-2)
  hGetChar h >>= print
  hIsEOF h >>= print
  hGetChar h >>= print
  hIsEOF h >>= print
  hSeek h AbsoluteSeek 0
  hPutStr h "J"
  hSeek h RelativeSeek 1
  hGetChar h >>= print
  hSetFileSize h 12
  hClose h
  readFile f >>= putStr
  sizes <- forM [("utf8", utf8), ("latin1", latin1), ("16le", utf16le), ("16be", utf16be), ("32le", utf32le), ("32be", utf32be)] $ \(n, e) -> do
    withFile f WriteMode $ \o -> hSetEncoding o e >> hPutStr o (if n == "latin1" then "aé\n" else "aé€𝄞\n")
    bytes <- withBinaryFile f ReadMode $ \i -> hGetContents i >>= \s -> length s `seq` return s
    s <- withFile f ReadMode $ \i -> hSetEncoding i e >> hGetContents i >>= \s -> length s `seq` return s
    return (n, bytes, s)
  mapM_ print sizes
  withFile f WriteMode $ \o -> hSetNewlineMode o (NewlineMode CRLF CRLF) >> hPutStr o "one\ntwo\n"
  withBinaryFile f ReadMode $ \i -> hGetContents i >>= print
  withFile f ReadMode $ \i -> hSetNewlineMode i universalNewlineMode >> replicateM 2 (hGetLine i) >>= print
  withBinaryFile f WriteMode $ \o -> withArray [1 .. 200 :: Word8] $ \p -> replicateM_ 100 (hPutBuf o p 200)
  withBinaryFile f ReadMode $ \i -> allocaArray 30000 $ \p -> do
    n <- hGetBuf i p 5
    xs <- peekArray n p
    m <- hGetBuf i p 30000
    ys <- peekArray m p
    k <- hGetBuf i p 10
    print (n, xs :: [Word8], m, sum (map fromIntegral ys) :: Int, k)
  r <- tryJust (guard . isDoesNotExistError) (openFile "/nonexistent/x" ReadMode)
  print (either (const "none") show r)
  r <- try (hGetLine h) :: IO (Either IOException String)
  print (either ioeGetErrorType (const userErrorType) r)
  hIsTerminalDevice h' >>= print
  setEnv "SHSC_X" "some text"
  lookupEnv "SHSC_X" >>= print
  unsetEnv "SHSC_X"
  lookupEnv "SHSC_X" >>= print
  r <- try (getEnv "SHSC_X")
  putStrLn (either (\e -> show (e :: IOException)) id r)
  withArgs ["a", "b"] getArgs >>= print
  withProgName "me" getProgName >>= print
  print (ioeSetErrorType (userError "x") doesNotExistErrorType)
  where
    h' = stdin
