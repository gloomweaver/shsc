{-# LANGUAGE PatternSynonyms #-}

-- | The insides of handles. See 'withHandle' in "GHC.IO.Handle.Internals" for what they are good for.
module GHC.IO.Handle.Types (Handle, pattern FileHandle, pattern DuplexHandle, Handle__ (..), showHandle, checkHandleInvariants, BufferList (..), HandleType (..), isReadableHandleType, isWritableHandleType, isReadWriteHandleType, isAppendHandleType, BufferMode (..), BufferCodec (..), NewlineMode (..), Newline (..), nativeNewline, noNewlineTranslation, universalNewlineMode, nativeNewlineMode) where

import Shsc.Codec (BufferCodec (..))
import Shsc.Handle
import System.IO

showHandle :: FilePath -> String -> String
showHandle name = showString "{handle: " . showString name . showString "}"

checkHandleInvariants :: Handle__ -> IO ()
checkHandleInvariants _ = return ()
