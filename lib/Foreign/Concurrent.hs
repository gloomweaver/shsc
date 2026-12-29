module Foreign.Concurrent (newForeignPtr, addForeignPtrFinalizer) where

import Shsc.Foreign hiding (addForeignPtrFinalizer, newForeignPtr)

newForeignPtr :: Ptr a -> IO () -> IO (ForeignPtr a)
newForeignPtr p f = newForeignPtr_ p >>= \fp -> addForeignPtrFinalizer fp f >> return fp

addForeignPtrFinalizer :: ForeignPtr a -> IO () -> IO ()
addForeignPtrFinalizer = addForeignPtrConcFinalizer
