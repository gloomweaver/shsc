{-# LANGUAGE DataKinds, PolyKinds, MagicHash, UnboxedTuples, ExistentialQuantification, BangPatterns, KindSignatures, FlexibleInstances, TypeFamilies, UndecidableInstances, StandaloneKindSignatures, UnliftedFFITypes #-}
import Data.Kind
import GHC.Exts
type Describe :: TYPE r -> Constraint
class Describe (a :: TYPE r) where describe :: a -> String
instance Describe (a :: Type) where describe _ = "lifted"
instance Describe (a :: TYPE ('BoxedRep 'Unlifted)) where describe _ = "unlifted"
instance (Int# ~ a) => Describe (a :: TYPE 'IntRep) where describe x = "int " ++ show (I# x)
instance (Word# ~ a) => Describe (a :: TYPE 'WordRep) where describe x = "word " ++ show (W# x)
instance (Double# ~ a) => Describe (a :: TYPE 'DoubleRep) where describe x = "double " ++ show (D# x)

data Box = forall a. Box a
inBox :: Box -> String
inBox (Box a) = describe a

main :: IO ()
main = do
  let !(I# i) = 3
      !(D# d) = 2.5
  mapM_ putStrLn [describe 'x', describe (Just ()), describe i, describe 7##, describe d, inBox (Box True)]
  case unpackArr of A arr -> putStrLn (describe arr)

data A = A ByteArray#
unpackArr :: A
unpackArr = A (case runRW# (\s -> case newByteArray# 8# s of (# s1, m #) -> unsafeFreezeByteArray# m s1) of (# _, b #) -> b)
