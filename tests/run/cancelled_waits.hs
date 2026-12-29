-- | An exception ends the wait of a masked thread, but does not take away what the
-- thread got before.
import Control.Concurrent
import Control.Exception
import Control.Monad

main :: IO ()
main = do
  -- The value and the exception come before the waiting thread runs again.
  v <- newEmptyMVar
  got <- newEmptyMVar
  t <- mask_ (forkIO ((try (takeMVar v) >>= putMVar got . fmap (: "taken")) >> void (try (threadDelay 5000000) >>= putMVar got . either (\e -> Left (e :: AsyncException)) (const (Right "slept")))))
  yield
  threadDelay 1000
  mask_ (putMVar v 'x' >> throwTo t ThreadKilled)
  takeMVar got >>= print
  takeMVar got >>= print
  -- The parent of two threads is stopped, and waits for both.
  done <- newEmptyMVar
  forM_ [0, 1, 1000 :: Int] $ \d -> do
    p <- mask $ \restore -> forkIO $ do
      r <- try (restore (both d))
      putMVar done (r :: Either AsyncException [Int])
    threadDelay d
    uninterruptibleMask_ (killThread p >> takeMVar done) >>= putStrLn . either show (const "ThreadKilled came late")

both :: Int -> IO [Int]
both d = do
  done <- newEmptyMVar
  left <- newMVar (2 :: Int)
  mask $ \restore -> do
    ts <- forM [1, 2] $ \n -> forkIO $ uninterruptibleMask_ $
      (restore (threadDelay (n * d) >> threadDelay 3000000 >> pure n) >>= putMVar done) `catch` \e -> const (putMVar done 0) (e :: SomeException)
    let one = takeMVar done >>= \r -> modifyMVar_ left (pure . subtract 1) >> pure r
        stop = uninterruptibleMask_ $ do
          n <- readMVar left
          _ <- forkIO (mapM_ killThread ts)
          replicateM_ n (takeMVar done)
    replicateM 2 one `onException` stop
