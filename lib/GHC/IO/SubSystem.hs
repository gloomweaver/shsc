-- | GHC has two ways to do input and output on Windows. Here there is one.
module GHC.IO.SubSystem (IoSubSystem (..), conditional, (<!>), isWindowsNativeIO, ioSubSystem, whenIoSubSystem, withIoSubSystem, withIoSubSystem') where

import Control.Monad (when)
import GHC.Generics (Generic)

infixl 7 <!>

data IoSubSystem = IoPOSIX | IoNative deriving (Eq, Show, Enum, Generic)

-- | The first for POSIX, the second for Windows.
conditional, (<!>) :: a -> a -> a
conditional posix _ = posix
(<!>) = conditional

isWindowsNativeIO :: Bool
isWindowsNativeIO = False

ioSubSystem :: IoSubSystem
ioSubSystem = IoPOSIX

whenIoSubSystem :: IoSubSystem -> IO () -> IO ()
whenIoSubSystem s = when (s == ioSubSystem)

withIoSubSystem :: (IoSubSystem -> IO a) -> IO a
withIoSubSystem f = f ioSubSystem

withIoSubSystem' :: (IoSubSystem -> a) -> a
withIoSubSystem' f = f ioSubSystem
