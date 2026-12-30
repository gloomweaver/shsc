{-# LANGUAGE DataKinds, TypeOperators, DeriveAnyClass, DerivingStrategies, OverloadedStrings, ApplicativeDo #-}
-- | A client that servant derives from the type of an API, against a server of the same type.
module Main where
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (FromJSON, ToJSON)
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Network.Wai.Handler.Warp (testWithApplication)
import Servant
import Servant.Client

data Item = Item { name :: Text, count :: Int }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

type API = "items" :> Get '[JSON] [Item]
      :<|> "items" :> ReqBody '[JSON] Item :> PostCreated '[JSON] Int
      :<|> "items" :> Capture "at" Int :> Get '[JSON] Item
      :<|> "hello" :> QueryParam "name" Text :> QueryFlag "loud" :> Get '[PlainText] Text

api :: Proxy API
api = Proxy

server :: IORef [Item] -> Server API
server r = liftIO (readIORef r) :<|> add :<|> one :<|> hello
  where
    add i = liftIO (atomicModifyIORef' r (\l -> (l ++ [i], length l + 1)))
    one n = liftIO (readIORef r) >>= \l -> case drop n l of
      i : _ -> pure i
      _ -> throwError err404 { errBody = "no such item" }
    hello n loud = pure ((if loud then T.toUpper else id) ("hello " <> maybe "you" id n))

items :: ClientM [Item]
new :: Item -> ClientM Int
item :: Int -> ClientM Item
greet :: Maybe Text -> Bool -> ClientM Text
items :<|> new :<|> item :<|> greet = client api

-- A field with a context on the type's own variable.
data Runner m = Runner { runIt :: (Monad m) => Int -> m Int, label :: String }

twice :: Monad m => Runner m -> Int -> m Int
twice r n = runIt r n >>= runIt r

-- Needs only Applicative.
newtype Both a = Both ([String], a) deriving stock Show
instance Functor Both where fmap f (Both (l, a)) = Both (l, f a)
instance Applicative Both where { pure a = Both ([], a); Both (l, f) <*> Both (m, a) = Both (l ++ m, f a) }

both :: Both Int
both = do
  x <- Both (["x"], 1)
  y <- Both (["y"], 2)
  pure (x * 10 + y)

main :: IO ()
main = do
  r <- newIORef [Item "tea" 3]
  m <- newManager defaultManagerSettings
  testWithApplication (pure (serve api (server r))) $ \port -> do
    let env = mkClientEnv m (BaseUrl Http "127.0.0.1" port "")
        run :: Show a => ClientM a -> IO ()
        run c = runClientM c env >>= either failed print
        failed (FailureResponse _ q) = putStrLn ("failed: " ++ show (responseStatusCode q) ++ " " ++ show (responseBody q))
        failed e = putStrLn ("other error: " ++ takeWhile (/= ' ') (show e))
    run items
    run (new (Item "milk" 2))
    run (item 1)
    run (item 7)
    run (greet (Just "ann & bob") True)
    run (greet Nothing False)
    run (new (Item "x" 1) >> fmap length items)
  twice (Runner (\n -> print n >> pure (n + 1)) "r") 5 >>= print
  print both
