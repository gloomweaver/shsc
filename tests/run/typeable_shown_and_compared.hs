{-# LANGUAGE GADTs, PatternSynonyms #-}
-- Types inside a tuple are shown with brackets, and however a representation was made, it equals
-- the others of its type.
import Data.Typeable
import Type.Reflection (someTypeRep, SomeTypeRep (..), pattern App)
import qualified Type.Reflection as R
main :: IO ()
main = do
  print (typeOf ('a', Just 'b'))
  print (typeOf (Just ('a', [Just 'b'], Left 1 :: Either Int (Maybe Int))))
  print (typeOf (id :: Maybe Int -> Maybe Int, [id :: (Int -> Int) -> Int -> Int]))
  print (typeRep (Proxy :: Proxy ((,) Int)), typeRep (Proxy :: Proxy (,,)), typeRep (Proxy :: Proxy []))
  print (typeOf [(1 :: Int, (Just (), 'c'))])
  print (showsPrec 11 (typeOf (Just 'c')) "", showsPrec 11 (typeOf ('c', 'd')) "")
  let m = typeRep (Proxy :: Proxy (Maybe Int))
      f = typeOf (id :: Int -> Int)
  print (mkFunTy (typeOf (1 :: Int)) (typeOf (1 :: Int)) == f, funResultTy f (typeOf (1 :: Int)) == Just (typeOf (1 :: Int)))
  print (SomeTypeRep (App (R.typeRep :: R.TypeRep Maybe) (R.typeRep :: R.TypeRep Int)) == m, m == typeOf (Just 'c'), m == typeOf [1 :: Int])
  print (part m, typeRepFingerprint m == typeRepFingerprint (typeOf (Just (1 :: Int))), typeRepFingerprint m == typeRepFingerprint f)
  print (compare m m, compare m f == compare f m, typeOf (Left 'a' :: Either Char Int) == typeOf (Right 'a' :: Either Int Char))
  where
    part r = case r of
      SomeTypeRep (App g x) -> (SomeTypeRep g == typeRep (Proxy :: Proxy Maybe), SomeTypeRep x == typeOf (1 :: Int))
      _ -> (False, False)
