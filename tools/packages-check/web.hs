{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -threaded #-}
-- | A server and a client in one program, and tests with hspec.
import qualified "zlib" Codec.Compression.GZip as Z
import "async" Control.Concurrent.Async (mapConcurrently)
import Control.Exception (evaluate, throwIO, try)
import qualified "bytestring" Data.ByteString.Char8 as B
import qualified "bytestring" Data.ByteString.Lazy.Char8 as L
import "http-client" Network.HTTP.Client
import "http-types" Network.HTTP.Types
import qualified "wai" Network.Wai as W
import qualified "warp" Network.Wai.Handler.Warp as Warp
import "hspec" Test.Hspec
import "hspec-core" Test.Hspec.Core.Runner (Config (..), defaultConfig, hspecWithResult, ColorMode (..), summaryExamples, summaryFailures)
import "QuickCheck" Test.QuickCheck (property)

app :: W.Application
app q answer = case W.pathInfo q of
  ["hello"] -> answer (W.responseLBS ok200 [("Content-Type", "text/plain"), ("X-Shsc", "yes")] "Hello, web!")
  ["echo"] -> W.strictRequestBody q >>= answer . W.responseLBS created201 [] . L.reverse
  ["query"] -> answer (W.responseLBS ok200 [] (L.pack (show (W.queryString q))))
  ["big"] -> answer (W.responseLBS ok200 [] (L.replicate 300000 'x'))
  ["stream"] -> answer (W.responseStream ok200 [] (\write flush -> mapM_ (\n -> write (foldMap (\_ -> mempty) [n :: Int]) >> flush) [1 .. 3]))
  _ -> answer (W.responseLBS notFound404 [] "nothing here")

main :: IO ()
main = Warp.testWithApplication (pure app) $ \port -> do
  m <- newManager defaultManagerSettings
  let get path = parseRequest ("http://127.0.0.1:" ++ show port ++ path) >>= (`httpLbs` m)
  r <- get "/hello"
  print (responseStatus r, responseVersion r, lookup "X-Shsc" (responseHeaders r), responseBody r)
  q <- parseRequest ("POST http://127.0.0.1:" ++ show port ++ "/echo")
  p <- httpLbs q { requestBody = RequestBodyLBS "abc def" } m
  print (statusCode (responseStatus p), responseBody p)
  get "/query?a=1&b=x%20y&c" >>= L.putStrLn . responseBody
  get "/none" >>= print . statusCode . responseStatus
  b <- get "/big"
  print (L.length (responseBody b))
  rs <- mapConcurrently (\n -> responseBody <$> get ("/query?n=" ++ show n)) [1 .. 20 :: Int]
  L.putStrLn (last rs)
  strict <- parseUrlThrow ("http://127.0.0.1:" ++ show port ++ "/none")
  e <- try (httpLbs strict m)
  putStrLn $ case e of
    Left (HttpExceptionRequest _ (StatusCodeException s _)) -> "thrown: " ++ show (responseStatus s)
    Left _ -> "another exception"
    Right _ -> "no exception"
  -- Each has a stream of its own.
  print [L.length (Z.decompress (Z.compress x)) | x <- [L.pack (show [1 .. 9000 :: Int]), L.replicate 100000 'x', ""]]
  print (Z.decompress (Z.compress "abc"), L.length (Z.compress (L.replicate 100000 'x')))
  s <- hspecWithResult defaultConfig { configColorMode = ColorNever, configPrintCpuTime = False } $ do
    describe "reverse" $ do
      it "gives back the list when done twice" $ property (\xs -> reverse (reverse xs) == (xs :: [Int]))
      it "keeps the length" $ length (reverse "abc") `shouldBe` 3
      it "throws nothing" $ evaluate (sum (reverse [1, 2, 3 :: Int])) `shouldReturn` 6
      it "has something to do" pending
    describe "errors" $ it "are seen" $ (throwIO (userError "x") :: IO ()) `shouldThrow` anyIOException
  print (summaryExamples s, summaryFailures s)
