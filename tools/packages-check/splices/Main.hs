{-# LANGUAGE TemplateHaskell, QuasiQuotes, DeriveGeneric, DeriveAnyClass, OverloadedStrings, DataKinds, TypeOperators #-}
{-# OPTIONS_GHC -threaded #-}
-- | Template Haskell, JSON, and a web API with its links.
module Main where
import Data.Aeson
import Data.Aeson.TH
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy.Char8 as L
import qualified Data.Text as T
import GHC.Generics (Generic)
import Network.HTTP.Client hiding (Proxy)
import Network.Wai.Handler.Warp (testWithApplication)
import Network.HTTP.Types
import qualified Network.Wai as W
import Servant.API
import Servant.Links
import Data.Proxy
import Gen
import Language.Haskell.TH (location, loc_module, stringE)

data Pet = Pet { _Name :: String, _Age :: Int, _Tags :: [T.Text] } deriving (Show, Eq)
getters ''Pet
data Shape = Circle { radius :: Double } | Square { side :: Double, label :: Maybe String } | Dot deriving (Show, Eq, Generic, ToJSON, FromJSON)
data Opt = Opt { optA :: Int, optBc :: Maybe Bool, optÖl :: Maybe Int } deriving (Show, Eq)
deriveJSON defaultOptions { fieldLabelModifier = camelTo2 '_' . drop 3, omitNothingFields = True } ''Opt
deriveJSON defaultOptions { fieldLabelModifier = drop 1 } ''Pet

type API = "pet" :> Capture "name" String :> QueryParam "age" Int :> Get '[JSON] Pet
  :<|> "shape" :> ReqBody '[JSON] Shape :> Post '[JSON] [Shape]

app :: W.Application
app q answer = case (W.pathInfo q, W.queryString q) of
  (["pet", n], [("age", Just k)]) | Just v <- decodeStrict k -> json (Pet (T.unpack n) v ["x"])
  (["shape"], _) -> W.strictRequestBody q >>= \b -> maybe bad (\s -> json [s, Dot]) (decode b)
  _ -> bad
  where
    json :: ToJSON a => a -> IO W.ResponseReceived
    json = answer . W.responseLBS ok200 [("Content-Type", "application/json")] . encode
    bad = answer (W.responseLBS badRequest400 [] "no age")

main :: IO ()
main = do
  print ($(power 5) (2 :: Int), $$(tpower 3) 3, $(sel 2 3) ('a', 'b', 'c'))
  putStrLn [str|quoted
  text|]
  putStrLn $(location >>= stringE . loc_module)
  let p = Pet "Rex" 3 ["good", "dög"]
  print (getName p, getAge p)
  L.putStrLn (encode p)
  L.putStrLn (encode [Opt 1 Nothing Nothing, Opt 2 (Just True) (Just 3)])
  print (decode "{\"a\": 5, \"bc\": false, \"\\u00f6l\": 7}" :: Maybe Opt)
  print (eitherDecode "{\"Name\": \"A\", \"Age\": \"x\", \"Tags\": []}" :: Either String Pet)
  L.putStrLn (encode [Circle 1.5, Square 2 (Just "s"), Dot])
  print (decode (encode [Circle 1.5, Square 2 Nothing, Dot]) :: Maybe [Shape])
  print (decode "{\"a\":[1,2.5e3,null,true,\"\\u00e9\\n\"],\"b\":{}}" :: Maybe Value)
  print (KM.size <$> (decode "{\"a\":1,\"b\":2}" :: Maybe Object))
  testWithApplication (pure app) $ \port -> do
    m <- newManager defaultManagerSettings
    let ask l change = do
          r <- parseRequest ("http://127.0.0.1:" ++ show port ++ "/" ++ show (linkURI l)) >>= (`httpLbs` m) . change
          pure (statusCode (responseStatus r), responseBody r)
        api = Proxy :: Proxy API
        pet = safeLink api (Proxy :: Proxy ("pet" :> Capture "name" String :> QueryParam "age" Int :> Get '[JSON] Pet))
        shape = safeLink api (Proxy :: Proxy ("shape" :> ReqBody '[JSON] Shape :> Post '[JSON] [Shape]))
    print (linkURI (pet "Tom & Co" (Just 4)))
    ask (pet "Tom" (Just 4)) id >>= print . fmap (eitherDecode :: L.ByteString -> Either String Pet)
    ask shape (\r -> r { method = "POST", requestBody = RequestBodyLBS (encode (Circle 2)) }) >>= print
    ask (pet "Tom" Nothing) id >>= print
