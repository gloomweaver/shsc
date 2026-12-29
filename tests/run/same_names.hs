{-# LANGUAGE DataKinds, TemplateHaskell #-}

-- Types with the same name in two modules are not the same at run time either.
import Control.Exception (Exception, catch, throwIO, SomeException)
import Data.Typeable
import Language.Haskell.TH.Syntax (liftData)
import qualified Same.A as A
import qualified Same.B as B

instance Exception A.T
instance Exception B.T

-- The names of its constructors are found by the module of the type.
made :: A.T
made = $(liftData (A.Pair (A.MkT 3) [Nothing, Just True]))

main :: IO ()
main = do
  print (cast (A.MkT 1) :: Maybe B.T)
  print (cast (A.MkT 1) :: Maybe A.T)
  print (typeOf (A.MkT 1) == typeOf (B.MkT True), typeOf (Just (B.MkT True)))
  let c = typeRepTyCon (typeOf (A.MkT 1))
  print (tyConModule c, tyConName c)
  (throwIO (A.MkT 2) `catch` \e -> putStrLn ("B " ++ show (e :: B.T)))
    `catch` \e -> putStrLn ("A " ++ show (e :: A.T))
  print made
  print (typeRep (Proxy :: Proxy "a|b"))
