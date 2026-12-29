{-# LANGUAGE TypeFamilies #-}

-- | A superclass that says what a type family is tells which type is meant.
class Box p where
  type Key p
  open :: proxy p -> Key p -> Int

newtype KeyOf p = KeyOf Int

class (Key p ~ KeyOf p) => Lock p where
  size :: proxy p -> Int

data P p = P

data Small = Small

data Big = Big

instance Lock Small where size _ = 1

instance Lock Big where size _ = 100

turn :: (Lock p) => Key p -> Int
turn k@(KeyOf n) = n * size (proxy k)
  where
    proxy :: KeyOf p -> P p
    proxy _ = P

instance Box Small where
  type Key Small = KeyOf Small
  open _ = turn

instance Box Big where
  type Key Big = KeyOf Big
  open _ = turn

main :: IO ()
main = print (open (P :: P Small) (KeyOf 3), open (P :: P Big) (KeyOf 3), turn (KeyOf 4 :: KeyOf Big))
