import Control.Exception
import Control.Monad
import Data.Word
import Foreign
import GHC.Foreign as F
import GHC.IO.Encoding
import GHC.IO.Encoding.Failure
import GHC.IO.Encoding.UTF16 (mkUTF16le)
import GHC.IO.Encoding.UTF8 (mkUTF8)
import System.IO

bytes :: TextEncoding -> String -> IO [Word8]
bytes e s = F.withCStringLen e s (\(p, n) -> peekArray n (castPtr p))

back :: TextEncoding -> [Word8] -> IO String
back e bs = withArrayLen bs (\n p -> F.peekCStringLen e (castPtr p, n))

try' :: (Show a) => IO a -> IO ()
try' io =
  try io >>= \r -> case r of
    Left e -> putStrLn ("failed: " ++ show (e :: IOException))
    Right x -> print x

main :: IO ()
main = do
  let s = "aé\8364\120120?"
  forM_ [utf8, utf8_bom, utf16, utf16le, utf16be, utf32, utf32le, utf32be] $ \e -> do
    print e
    b <- bytes e s
    print b
    back e b >>= print
  forM_ [latin1, char8] $ \e -> print e >> try' (bytes e "aé") >> try' (bytes e s) >> try' (back e [65, 200, 255])
  let modes = [ErrorOnCodingFailure, IgnoreCodingFailure, TransliterateCodingFailure, RoundtripFailure]
      wrong = [65, 255, 66, 0xe2, 0x82, 67, 0xed, 0xa0, 0x80, 0xc0, 0x80, 0xf5, 68, 0xe2, 0x82]
  forM_ modes $ \m -> do
    putStrLn (show m ++ codingFailureModeSuffix m)
    try' (back (mkUTF8 m) wrong)
    try' (bytes (mkUTF8 m) "a\55296b\56575c")
    try' (back (mkUTF16le m) [65, 0, 0, 0xd8, 66, 0, 0, 0xdc, 67])
    try' (bytes (mkUTF16le m) "a\55296b\56575c")
  forM_ ["UTF-8", "utf8", "UTF-8//ROUNDTRIP", "UTF-8//IGNORE", "utf-16le//TRANSLIT", "nonsense"] $ \n -> try' (mkTextEncoding n)
  getFileSystemEncoding >>= print
  getLocaleEncoding >>= print
  F.newCString utf8 "xyz" >>= \p -> F.peekCString utf8 p >>= print >> free p
  try' (F.charIsRepresentable latin1 '\8364')
  try' (F.charIsRepresentable utf8 '\8364')
  F.withCStringsLen utf8 ["ab", "c"] (\n p -> peekArray n p >>= mapM (F.peekCString utf8)) >>= print
  print (length (replicate 5000 '\8364')) >> (bytes utf8 (replicate 5000 '\8364') >>= \b -> print (length b) >> back utf8 b >>= print . length)
  -- files
  forM_ [utf16, utf8_bom, utf32, latin1] $ \e -> do
    withFile "/tmp/shsc-enc.txt" WriteMode (\h -> hSetEncoding h e >> hPutStr h "aé")
    withBinaryFile "/tmp/shsc-enc.txt" ReadMode (\h -> hGetContents h >>= print)
    withFile "/tmp/shsc-enc.txt" ReadMode (\h -> hSetEncoding h e >> hGetContents h >>= print)
  -- locks
  try' (readFile "/tmp/shsc-enc.txt" >>= \t -> writeFile "/tmp/shsc-enc.txt" "x" >> return t)
  try' (withFile "/tmp/shsc-enc2.txt" WriteMode (\_ -> readFile "/tmp/shsc-enc2.txt" >>= putStrLn))
  try' (withFile "/tmp/shsc-enc2.txt" ReadMode (\_ -> readFile "/tmp/shsc-enc2.txt" >>= putStrLn))
  try' (withFile "/tmp/shsc-enc2.txt" WriteMode (\_ -> appendFile "/tmp/shsc-enc2.txt" "x"))
  try' (appendFile "/tmp/shsc-enc2.txt" "yes" >> readFile "/tmp/shsc-enc2.txt")
  setLocaleEncoding latin1
  writeFile "/tmp/shsc-enc3.txt" "é"
  withBinaryFile "/tmp/shsc-enc3.txt" ReadMode (\h -> hGetContents h >>= print)
