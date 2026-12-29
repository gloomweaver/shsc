module Main where
import Control.Concurrent
import Control.Exception
import Control.Monad
import qualified Data.ByteString.Char8 as B
import Data.Time
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import System.Directory
import System.Exit
import System.IO
import System.Posix.Files
import System.Posix.Process
import System.Posix.Signals
import System.Process
import System.Timeout

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  s <- readProcess "tr" ["a-z", "A-Z"] "hello\n"
  putStr s
  let big = concat (replicate 40000 "0123456789\n")
  b <- readProcess "cat" [] big
  print (length b, b == big)
  r <- readProcessWithExitCode "sh" ["-c", "echo out; echo err >&2; exit 3"] ""
  print r
  print =<< try' (readProcess "no-such-program" [] "")
  code <- withCreateProcess (proc "sleep" ["5"]) $ \_ _ _ p -> timeout 100000 (waitForProcess p) <* terminateProcess p
  print code
  -- signals
  got <- newEmptyMVar
  _ <- installHandler sigUSR1 (Catch (putMVar got "usr1")) Nothing
  raiseSignal sigUSR1
  takeMVar got >>= putStrLn
  -- fork
  pid <- forkProcess (putStrLn "child" >> exitWith (ExitFailure 7))
  getProcessStatus True False pid >>= print
  -- directory
  tmp <- getTemporaryDirectory
  let d = tmp ++ "/shsc-sys-test"
  createDirectoryIfMissing True (d ++ "/a/b")
  writeFile (d ++ "/a/f") "x"
  listDirectory (d ++ "/a") >>= print . length
  st <- getFileStatus (d ++ "/a/f")
  print (fileSize st, isRegularFile st, isDirectory st)
  removeDirectoryRecursive d
  doesDirectoryExist d >>= print
  -- network
  srv <- socket AF_INET Stream defaultProtocol
  bind srv (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  listen srv 5
  port <- socketPort srv
  _ <- forkIO $ forever $ do
    (c, _) <- accept srv
    forkIO $ do
      let go = recv c 1000 >>= \x -> unless (B.null x) (sendAll c (B.map succ x) >> go)
      go
      close c
  rs <- forM [1 .. 5 :: Int] $ \i -> do
    v <- newEmptyMVar
    _ <- forkIO $ do
      c <- socket AF_INET Stream defaultProtocol
      connect c (SockAddrInet port (tupleToHostAddress (127, 0, 0, 1)))
      sendAll c (B.pack ("abc" ++ show i))
      recv c 1000 >>= putMVar v
      close c
    return v
  mapM takeMVar rs >>= print
  as <- getAddrInfo (Just defaultHints {addrSocketType = Stream}) (Just "127.0.0.1") (Just "80")
  print (map addrAddress as)
  -- time
  print (addDays 30 (fromGregorian 2024 2 1), diffUTCTime (UTCTime (fromGregorian 2024 1 2) 5) (UTCTime (fromGregorian 2024 1 1) 0))
  putStrLn (formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S" (UTCTime (fromGregorian 2024 1 2) 3661))
  t <- getCurrentTime
  z <- getZonedTime
  print (t > UTCTime (fromGregorian 2024 1 1) 0)
  where
    try' :: IO a -> IO (Either String a)
    try' m = either (\e -> Left (takeWhile (/= ':') (show (e :: IOException)))) Right <$> try m
