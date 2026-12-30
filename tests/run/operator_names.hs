-- Names with all characters of operators, used from another module.
module Main (main) where

import Operators.Names

main :: IO ()
main = do
  print (5 @?= (3 + 0))
  print (5 @=? (3 + 1))
  print (5 @@ (3 + 2))
  print (5 !@# (3 + 3))
  print (5 $%& (3 + 4))
  print (5 *+. (3 + 5))
  print (5 ./< (3 + 6))
  print (5 .=> (3 + 7))
  print (5 ?^| (3 + 8))
  print (5 |-~ (3 + 9))
  print (5 \\/ (3 + 11))
  print (5 →@ (3 + 12))
  print (5 ⊕ (3 + 13))
  print (5 <@> (3 + 14))
  print (5 %% (3 + 15))
  print (7 :@ 2, (@.) (7 :@ 2))
