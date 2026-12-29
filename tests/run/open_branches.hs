{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- Branches of a pattern with equalities whose type only the outside tells, and
-- overlapping instances for lists of types.
module Main where

import Data.Kind (Type)

data SBool (b :: Bool) where
  STrue :: SBool 'True
  SFalse :: SBool 'False

type family If (c :: Bool) (a :: Type) (b :: Type) :: Type where
  If 'True a b = a
  If 'False a b = b

-- `go` has no signature, and its branches give `Either String a` and `a`.
check :: forall b a r. SBool b -> Either String a -> (If b (Either String a) a -> r) -> Maybe r
check b e use = fmap use (go ())
  where
    go () = case b of
      STrue -> return e
      SFalse -> case e of
        Left _ -> Nothing
        Right v -> return v

-- The same below `>>=`, where the type of `r` is open as well.
checkBind :: forall b a r. SBool b -> Either String a -> (If b (Either String a) a -> r) -> Maybe r
checkBind b e use = fmap use (go (const e))
  where
    go f = do
      r <- Just (f 'x')
      case b of
        STrue -> return r
        SFalse -> case r of
          Left _ -> Nothing
          Right v -> return v

type family (.++) (l1 :: [Type]) (l2 :: [Type]) where
  '[] .++ a = a
  (a ': as) .++ b = a ': (as .++ b)

data Context (t :: [Type]) where
  Empty :: Context '[]
  (:.) :: x -> Context xs -> Context (x ': xs)

infixr 5 :.

append :: Context l1 -> Context l2 -> Context (l1 .++ l2)
append Empty a = a
append (a :. as) b = a :. append as b

class Has (context :: [Type]) (val :: Type) where
  get :: Context context -> val

instance {-# OVERLAPPABLE #-} (Has xs val) => Has (notIt ': xs) val where
  get (_ :. xs) = get xs

instance {-# OVERLAPPING #-} Has (val ': xs) val where
  get (x :. _) = x

withDefault :: (Has (c .++ '[Bool]) Bool) => Context c -> Bool
withDefault c = get (append c (True :. Empty))

main :: IO ()
main = do
  print (check STrue (Left "x" :: Either String Int) (either id show))
  print (check SFalse (Left "x" :: Either String Int) (+ 1), check SFalse (Right 'c') succ)
  print (checkBind STrue (Left "x" :: Either String Int) (either id show))
  print (checkBind SFalse (Left "x" :: Either String Int) (+ 1), checkBind SFalse (Right 'c') succ)
  print (withDefault Empty, withDefault ('c' :. False :. Empty))
