-- | What the modules behind `import C "header.h" as X` are written with.
module Shsc.C (module Shsc.C, module Shsc.Foreign, module Foreign.C.Types, Bool, Int, Word, Double, Float, String, IO, Eq, Show, Num, Fractional, (>>=), (>>), return, realToFrac) where

import Foreign.C.String (peekCString, withCString)
import Foreign.C.Types
import Shsc.Foreign
import System.IO.Unsafe (unsafePerformIO)

-- | The result of a C function as a plain value: @hyp x y = pureC (M.hypot x y)@.
--
-- Only for functions that depend on nothing but their arguments and change
-- nothing, such as those of @math.h@. Such a call happens when its value is
-- needed, which may be never, or more than once. A function that reads memory
-- which may change, keeps state or has an effect belongs in 'IO'.
pureC :: IO a -> a
pureC = unsafePerformIO

-- | What can be passed for a @const char *@: a 'String', which C sees as UTF-8
-- until the function returns, or a pointer.
class CStr s where
  withCStr :: s -> (Ptr CChar -> IO r) -> IO r

instance (a ~ Char) => CStr [a] where
  withCStr = withCString

instance (a ~ CChar) => CStr (Ptr a) where
  withCStr p f = f p

-- | A struct that a function writes to the given place.
result :: (Storable a) => (Ptr a -> IO ()) -> IO a
result f = alloca (\p -> f p >> peek p)

text :: Ptr CChar -> String
text p = unsafePerformIO (peekCString p)

peekBool :: Ptr b -> Int -> IO Bool
peekBool p i = fmap (/= (0 :: CBool)) (peekByteOff p i)

pokeBool :: Ptr b -> Int -> Bool -> IO ()
pokeBool p i b = pokeByteOff p i (if b then 1 else 0 :: CBool)

-- | An array inside of a struct. Missing elements become zero bytes.
peekMany :: (Storable a) => Int -> Ptr b -> Int -> IO [a]
peekMany n p i = peekArray n (p `plusPtr` i)

pokeMany :: (Storable a) => Int -> Ptr b -> Int -> [a] -> IO ()
pokeMany n p i xs = fillBytes q 0 (n * size xs) >> pokeArray q (take n xs)
  where
    q = p `plusPtr` i

size :: (Storable a) => [a] -> Int
size l = sizeOf (head l)

-- | The same for @n@ arrays of @m@ elements.
peekRows :: (Storable a) => Int -> Int -> Ptr b -> Int -> IO [[a]]
peekRows n m p i = fmap (go n) (peekMany (n * m) p i)
  where
    go 0 _ = []
    go k xs = let (a, b) = splitAt m xs in a : go (k - 1) b

pokeRows :: (Storable a) => Int -> Int -> Ptr b -> Int -> [[a]] -> IO ()
pokeRows n m p i xs = pokeMany (n * m) p i (concat [take m (row ++ repeat zero) | row <- take n (xs ++ repeat [])])
  where
    zero = unsafePerformIO (alloca (\q -> fillBytes q 0 (size (concat xs)) >> peek q))

noValue :: String -> a
noValue t = errorWithoutStackTrace (t ++ " has parts that Haskell cannot hold; use pointers to it")

-- | Constants like @((void *)0)@ or @((destructor)-1)@ fit both kinds of pointers.
class Address p where
  address :: Int -> p

instance Address (Ptr a) where
  address n = nullPtr `plusPtr` n

instance Address (FunPtr a) where
  address n = castPtrToFunPtr (nullPtr `plusPtr` n)
