data Eq a => T a b = A a !Int | a :+: [b] | R { x, y :: Int, z :: !(Maybe a) } | (:*) a b | B
  deriving (Eq, Show)
newtype N f a = N { unN :: f a } deriving stock Eq deriving newtype (Num, Ord)
data V
type S a = (a, [a]) -> Either a () -> (->) a [] 
class (Eq a, Show a) => C a where
  infix 4 ==>
  m, n :: a -> b -> a
  (==>) :: a -> a -> Bool
  m x = undefined
  a ==> b = True
class Multi a b | a -> b, b -> a
instance (Show a, C b) => C (T a b) where
  m = undefined
deriving instance Show V
data E = forall a. Show a => E a | forall b. F b
data G a where
  I :: Int -> G Int
  P, Q :: forall a b. (Eq a) => G a -> !(G b) -> G (a, b)
  Rec :: { fld :: Int } -> G ()
default (Integer, Double)
foreign import ccall unsafe "sin" csin :: Double -> Double
h :: forall a m. (Monad m) => (forall b. b -> b) -> m a
h = undefined
