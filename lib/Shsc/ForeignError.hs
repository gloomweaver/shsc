{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}

-- | What `Foreign.C.Error` needs from below.
module Shsc.ForeignError where

import Shsc.Base
import Shsc.Foreign (setErrno#)

lastErrno :: IO Int
lastErrno = IO (\w -> case errno# w of Ret# n -> Ret# (I# n))

clearErrno :: IO ()
clearErrno = IO (\w -> case setErrno# 0# w of Ret# _ -> Ret# ())

errnoIOError :: String -> Int -> Maybe String -> IOError
errnoIOError loc n@(I# n#) = IOError Nothing (errnoKind n) loc (unpackCString# (strerror# n#)) (Just n)
