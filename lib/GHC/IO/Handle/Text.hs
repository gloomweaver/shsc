-- | Text and blocks of bytes.
module GHC.IO.Handle.Text (hWaitForInput, hGetChar, hGetLine, hGetContents, hGetContents', hPutChar, hPutStr, hPutStrLn, commitBuffer', hGetBuf, hGetBufSome, hGetBufNonBlocking, hPutBuf, hPutBufNonBlocking, memcpy) where

import Foreign.C.Types (CSize)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr
import Shsc.Handle (commitBuffer')
import System.IO

memcpy :: Ptr a -> Ptr a -> CSize -> IO (Ptr ())
memcpy to from n = castPtr to <$ copyBytes to from (fromIntegral n)
