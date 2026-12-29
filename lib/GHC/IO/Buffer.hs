-- | Buffers of bytes and of characters.
module GHC.IO.Buffer (Buffer (..), BufferState (..), CharBuffer, CharBufElem, RawBuffer, RawCharBuffer, newByteBuffer, newCharBuffer, newBuffer, emptyBuffer, bufferRemove, bufferAdd, slideContents, bufferAdjustL, bufferAddOffset, bufferAdjustOffset, isEmptyBuffer, isFullBuffer, isFullCharBuffer, isWriteBuffer, bufferElems, bufferAvailable, bufferOffset, summaryBuffer, withBuffer, withRawBuffer, checkBuffer, readWord8Buf, writeWord8Buf, peekCharBuf, readCharBuf, writeCharBuf, readCharBufPtr, writeCharBufPtr, charSize) where

import Shsc.Codec
