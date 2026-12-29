{-# LANGUAGE TemplateHaskell, DataKinds, TypeOperators, DeriveAnyClass, DerivingStrategies, OverloadedStrings #-}
-- | A server made with servant, called over HTTP.
module Main where
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.ByteString.Lazy.Char8 as L
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Network.HTTP.Client hiding (Proxy)
import Network.HTTP.Types hiding (Header)
import Network.Wai.Handler.Warp (testWithApplication)
import Pow
import Servant

data Item = Item { name :: Text, count :: Int }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

type API = "items" :> Get '[JSON] [Item]
      :<|> "items" :> ReqBody '[JSON] Item :> PostCreated '[JSON] Int
      :<|> "items" :> Capture "at" Int :> Get '[JSON] Item
      :<|> "hello" :> QueryParam "name" Text :> QueryFlag "loud" :> Header "X-Who" Text :> Get '[PlainText] Text
      :<|> "secret" :> BasicAuth "realm" Text :> Get '[PlainText] Text
      :<|> "items" :> Capture "at" Int :> PutNoContent
      :<|> "h" :> Get '[JSON] (Headers '[Header "X-N" Int] Text)

server :: IORef [Item] -> Server API
server r = list :<|> add :<|> one :<|> hello :<|> pure . ("hi " <>) :<|> (\_ -> pure NoContent) :<|> pure (addHeader 5 "body")
  where
    list = liftIO (readIORef r)
    add i = liftIO (atomicModifyIORef' r (\l -> (l ++ [i], length l + 1)))
    one n = do
      l <- list
      case drop n l of
        i : _ | n >= 0 -> pure i
        _ -> throwError err404 { errBody = "no item " <> L.pack (show n) }
    hello n loud who = pure ((if loud then T.toUpper else id) ("hello " <> maybe "you" id n) <> maybe "" (" from " <>) who)

app :: IORef [Item] -> Application
app r = serveWithContext (Proxy :: Proxy API) (check :. EmptyContext) (server r)
  where check = BasicAuthCheck (\(BasicAuthData u p) -> pure (if p == "pw" then Authorized (T.pack (show u)) else BadPassword))

main :: IO ()
main = do
  print (($$(powT 5) :: Integer -> Integer) 2, ($$(powT 2) :: Double -> Double) 1.5, $$(safeIndex 1 ['a', 'b']))
  r <- newIORef [Item "tea" 3]
  m <- newManager defaultManagerSettings
  testWithApplication (pure (app r)) $ \port -> do
    let go meth path hs body f = do
          q <- parseRequest ("http://127.0.0.1:" ++ show port ++ path)
          a <- httpLbs (f q { method = meth, requestHeaders = hs, requestBody = RequestBodyLBS body }) m
          putStrLn (path ++ " " ++ show (statusCode (responseStatus a)) ++ " " ++ show (lookup "X-N" (responseHeaders a)) ++ " " ++ L.unpack (responseBody a))
        json = [(hContentType, "application/json")]
    go "GET" "/items" [] "" id
    go "POST" "/items" json "{\"name\":\"milk\",\"count\":2}" id
    go "POST" "/items" json "{\"name\":\"milk\"}" id
    go "POST" "/items" [(hContentType, "text/plain")] "x" id
    go "GET" "/items/1" [] "" id
    go "GET" "/items/7" [] "" id
    go "GET" "/items/x" [] "" id
    go "GET" "/hello?name=ann&loud" [("X-Who", "bob")] "" id
    go "GET" "/hello" [] "" id
    go "GET" "/secret" [] "" id
    go "GET" "/secret" [] "" (applyBasicAuth "me" "pw")
    go "PUT" "/items/0" [] "" id
    go "PATCH" "/items" [] "" id
    go "GET" "/h" [] "" id
    go "GET" "/none" [] "" id
