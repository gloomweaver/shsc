{-# LANGUAGE TypeFamilyDependencies, DataKinds, FlexibleContexts, AllowAmbiguousTypes #-}
import Data.Kind
data P = Ps | Rn
data Pass (p :: P)
type family X p a = (r :: Type) | r -> a
type family Anno a
data L l e = L l e
type instance X (Pass p) a = L (Anno a) a
data Field p = Field Int
data Pat p = Pat Int
type instance Anno (Field p) = Bool
type instance Anno (Pat p) = Char
class Un p where tag :: Field p -> Int
instance Un (Pass 'Ps) where tag (Field n) = n
instance Un (Pass 'Rn) where tag (Field n) = - n
sel :: Un p => X p (Field p) -> (X p (Field p) -> Field p) -> Int
sel x f = tag (f x)
both :: L Bool (Field (Pass 'Rn)) -> Int
both x = sel x (\(L b e) -> if b then e else Field 0)
main :: IO ()
main = print (both (L True (Field 3)))
