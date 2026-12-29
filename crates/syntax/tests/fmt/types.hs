{-# LANGUAGE GHC2024, TypeFamilies, UnboxedTuples, MagicHash, PatternSynonyms, DefaultSignatures, DerivingVia, LinearTypes #-}
module Types (pattern   P, T(..,Q), type (+), type(:+:)(L,
   R)) where
import safe Data.List (sort)
import Data.Seq (pattern Nil, Seq(..), type (><))

data (f:+:g) a=L (f a)|R (g a)
data a:*:b=a:*:b
type f~>g=forall x.f x->g x

class k`Has`v where
  type family Key k::Type
  type Key k=Int
  data family Store k
  default look::(Show k,k~v)=>k->v
  look::k->v

instance Has[a]a where
  type instance Key [a]=a
  newtype Store[a]=S a deriving Show
  look(x:_)=x

type family F a b where
  F Int '[]='True
  F (a:+:b) (x':xs)='[a,b,x]
  forall x y. F x (y -> y)=[ x
    , y]
type family Open (a::Type)=r|r->a
type family Long (a::Type)
     (b::Type)::Type where
type instance Open Int=Bool
data family D a::Type->Type
data instance D Int a where { DI::a->D Int a }
type role T nominal _
type G='(Int,3):*:"x"+ 'P.Just 2
type Q='[ 'A,'B]
type H=forall{k}(a::k) {j::k}.Proxy @k a->a %1->(#Int,a%b #)
type Sum a b c = a + b * c +
  Rest a

data Vec n a where
  Cons::forall n a.
    Show a=>a->Vec n a->Vec('S n)a

f::a~b=>(a,'A')->'B
f(#s,x #)=case g s of(# #)->(#s,'a',x #)
h=(#1#,
   2 #)
k=(#1,#)
g = \cases
  0(Just x)|x>1->'x'
           |True->'y'
  _ _->f @'[Int,Bool] @"name" @3

newtype Age=Age Int
  deriving stock(Show,Eq)
  deriving(Num,Ord)via Int
deriving via(Sum Int)instance Semigroup Age

pattern P::Int->T
{-# INLINE P #-}
pattern P x<-(f->x)where
  P x=g x
pattern x:>y=(x,y)
pattern A,B::T
pattern Rec{a,b}=(a,
  b)
{-# COMPLETE P,(:>) #-}
