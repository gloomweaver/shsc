import Boot.A
import Boot.B

main :: IO ()
main = do
  let f = Forest [Leaf, Node (Forest [Leaf, Leaf])]
  print (sizeB f)
  putStrLn (describe f)
  print (inner (Box 2), Box 1 == Box 1)
  print (firstOf [] inner (Box 5) + 1)
