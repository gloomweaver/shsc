{-# LANGUAGE OverloadedStrings #-}
import "text" Data.Text (Text)
import qualified "text" Data.Text as T
import qualified "text" Data.Text.IO as T
import qualified "vector" Data.Vector.Unboxed as V
import qualified "bytestring" Data.ByteString.Char8 as B
import qualified "unordered-containers" Data.HashMap.Strict as H
import "megaparsec" Text.Megaparsec
import "megaparsec" Text.Megaparsec.Char
import qualified "megaparsec" Text.Megaparsec.Char.Lexer as L
import "QuickCheck" Test.QuickCheck
import "time" Data.Time
import "async" Control.Concurrent.Async
import "random" System.Random
import "process" System.Process
import "directory" System.Directory
import "unix" System.Posix.Process (getProcessID)
import "network" Network.Socket
import qualified "network" Network.Socket.ByteString as N
import Data.Void

type P = Parsec Void Text
expr, term, fac :: P Integer
expr = do { t <- term; rest t } where rest a = (do { _ <- char '+'; b <- term; rest (a + b) }) <|> pure a
term = do { t <- fac; rest t } where rest a = (do { _ <- char '*'; b <- fac; rest (a * b) }) <|> pure a
fac = L.decimal <|> (char '(' *> expr <* char ')')

main :: IO ()
main = do
  T.putStrLn (T.toUpper "größe ✓" <> " " <> T.replace "a" "b" "banana")
  print (V.sum (V.map (* 2) (V.enumFromTo 1 (1000000 :: Int))))
  B.putStrLn (B.unwords (B.split ',' "a,b,c"))
  print (H.lookup ("k" :: Text) (H.fromList [("k", 1 :: Int), ("l", 2)]))
  print (runParser (expr <* eof) "" "2*(3+4)+1")
  putStr (either errorBundlePretty show (runParser (expr <* eof) "in" "2*(3+"))
  quickCheck (\xs -> reverse (reverse xs) == (xs :: [Int]))
  print (addDays 30 (fromGregorian 2026 12 29))
  now <- getCurrentTime
  print (formatTime defaultTimeLocale "%Y" now >= "2026")
  tz <- getCurrentTimeZone
  putStrLn (if null (timeZoneName tz) then "no zone" else "zone")
  (a, b) <- concurrently (pure 1) (pure (2 :: Int))
  print (a + b :: Int)
  print (fst (uniformR (1, 6 :: Int) (mkStdGen 42)))
  readProcess "tr" ["a-z", "A-Z"] "piped\n" >>= putStr
  createDirectoryIfMissing True "d/e" >> doesDirectoryExist "d/e" >>= print
  removeDirectoryRecursive "d" >> getHomeDirectory >>= print . null
  p <- getProcessID
  print (p > 1)
  s <- socket AF_INET Stream defaultProtocol
  bind s (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1))) >> listen s 1
  addr <- getSocketName s
  _ <- async (do { (c, _) <- accept s; m <- N.recv c 100; N.sendAll c (B.reverse m); close c })
  c <- socket AF_INET Stream defaultProtocol
  connect c addr >> N.sendAll c "hello" >> N.recv c 100 >>= B.putStrLn
