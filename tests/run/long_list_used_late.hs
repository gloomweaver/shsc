-- Also with -O.
module Main where

-- A long list whose elements are made in several steps. In between, memory may be
-- collected, and then all that was made before must be known to be in use.
data Item = Item String (Int, Int) | None

items :: Int -> [(Int, Item)]
items k =
  map
    (\(s, a, b) -> (length s, if a > b then None else Item (reverse s) (a, b)))
    [ ("word0" ++ show (k + 0), k * 0, k * 0 + 0),
      ("word1" ++ show (k + 1), k * 1, k * 1 + 1),
      ("word2" ++ show (k + 2), k * 2, k * 2 + 2),
      ("word3" ++ show (k + 3), k * 3, k * 3 + 3),
      ("word4" ++ show (k + 4), k * 4, k * 4 + 4),
      ("word5" ++ show (k + 5), k * 5, k * 5 + 5),
      ("word6" ++ show (k + 6), k * 6, k * 6 + 6),
      ("word7" ++ show (k + 7), k * 0, k * 0 + 7),
      ("word8" ++ show (k + 8), k * 1, k * 1 + 8),
      ("word9" ++ show (k + 9), k * 2, k * 2 + 9),
      ("word10" ++ show (k + 10), k * 3, k * 3 + 10),
      ("word11" ++ show (k + 11), k * 4, k * 4 + 11),
      ("word12" ++ show (k + 12), k * 5, k * 5 + 12),
      ("word13" ++ show (k + 13), k * 6, k * 6 + 13),
      ("word14" ++ show (k + 14), k * 0, k * 0 + 14),
      ("word15" ++ show (k + 15), k * 1, k * 1 + 15),
      ("word16" ++ show (k + 16), k * 2, k * 2 + 16),
      ("word17" ++ show (k + 17), k * 3, k * 3 + 17),
      ("word18" ++ show (k + 18), k * 4, k * 4 + 18),
      ("word19" ++ show (k + 19), k * 5, k * 5 + 19),
      ("word20" ++ show (k + 20), k * 6, k * 6 + 20),
      ("word21" ++ show (k + 21), k * 0, k * 0 + 21),
      ("word22" ++ show (k + 22), k * 1, k * 1 + 22),
      ("word23" ++ show (k + 23), k * 2, k * 2 + 23),
      ("word24" ++ show (k + 24), k * 3, k * 3 + 24),
      ("word25" ++ show (k + 25), k * 4, k * 4 + 25),
      ("word26" ++ show (k + 26), k * 5, k * 5 + 26),
      ("word27" ++ show (k + 27), k * 6, k * 6 + 27),
      ("word28" ++ show (k + 28), k * 0, k * 0 + 28),
      ("word29" ++ show (k + 29), k * 1, k * 1 + 29),
      ("word30" ++ show (k + 30), k * 2, k * 2 + 30),
      ("word31" ++ show (k + 31), k * 3, k * 3 + 31),
      ("word32" ++ show (k + 32), k * 4, k * 4 + 32),
      ("word33" ++ show (k + 33), k * 5, k * 5 + 33),
      ("word34" ++ show (k + 34), k * 6, k * 6 + 34),
      ("word35" ++ show (k + 35), k * 0, k * 0 + 35),
      ("word36" ++ show (k + 36), k * 1, k * 1 + 36),
      ("word37" ++ show (k + 37), k * 2, k * 2 + 37),
      ("word38" ++ show (k + 38), k * 3, k * 3 + 38),
      ("word39" ++ show (k + 39), k * 4, k * 4 + 39),
      ("word40" ++ show (k + 40), k * 5, k * 5 + 40),
      ("word41" ++ show (k + 41), k * 6, k * 6 + 41),
      ("word42" ++ show (k + 42), k * 0, k * 0 + 42),
      ("word43" ++ show (k + 43), k * 1, k * 1 + 43),
      ("word44" ++ show (k + 44), k * 2, k * 2 + 44),
      ("word45" ++ show (k + 45), k * 3, k * 3 + 45),
      ("word46" ++ show (k + 46), k * 4, k * 4 + 46),
      ("word47" ++ show (k + 47), k * 5, k * 5 + 47),
      ("word48" ++ show (k + 48), k * 6, k * 6 + 48),
      ("word49" ++ show (k + 49), k * 0, k * 0 + 49),
      ("word50" ++ show (k + 50), k * 1, k * 1 + 50),
      ("word51" ++ show (k + 51), k * 2, k * 2 + 51),
      ("word52" ++ show (k + 52), k * 3, k * 3 + 52),
      ("word53" ++ show (k + 53), k * 4, k * 4 + 53),
      ("word54" ++ show (k + 54), k * 5, k * 5 + 54),
      ("word55" ++ show (k + 55), k * 6, k * 6 + 55),
      ("word56" ++ show (k + 56), k * 0, k * 0 + 56),
      ("word57" ++ show (k + 57), k * 1, k * 1 + 57),
      ("word58" ++ show (k + 58), k * 2, k * 2 + 58),
      ("word59" ++ show (k + 59), k * 3, k * 3 + 59)
    ]
{-# NOINLINE items #-}

size :: (Int, Item) -> Int
size (n, None) = n
size (n, Item s (a, b)) = n + length s + b - a

main :: IO ()
main = print (sum [sum (map size (items k)) | k <- [1 .. 30000]])
