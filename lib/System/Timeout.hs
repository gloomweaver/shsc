module System.Timeout (Timeout, timeout) where

import Control.Exception
import Shsc.Conc

newtype Timeout = Timeout ThreadId deriving (Eq)

instance Show Timeout where show _ = "<<timeout>>"

instance Exception Timeout where
  toException = asyncExceptionToException
  fromException = asyncExceptionFromException

timeout :: Int -> IO a -> IO (Maybe a)
timeout n f
  | n < 0 = fmap Just f
  | n == 0 = return Nothing
  | otherwise = do
      pid <- myThreadId
      handleJust
        (\(Timeout t) -> if t == pid then Just () else Nothing)
        (\_ -> return Nothing)
        ( bracket
            (forkIOWithUnmask (\unmask -> unmask (threadDelay n >> throwTo pid (Timeout pid))))
            (uninterruptibleMask_ . killThread)
            (\_ -> fmap Just f)
        )
