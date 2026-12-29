{-# LANGUAGE BangPatterns #-}
module Style(area,  Shape(..)
            , main) where
import qualified Data.Map as M
import Data.List(sortBy,foldl')



-- | A shape.
data Shape = Circle   { radius::Double }   -- round
           | Square Double
     deriving (Eq,Show)

area::Shape->Double
area (Circle r)=pi*r^2
area (Square  a) =  a*a

total :: [ Shape ]
      -> Double
total xs = foldl' (\ !acc s->acc+area s) 0 xs

classify n
    | n<0 , even n = "negative"
      -- the rest
    | otherwise =
          let k = n `mod`3
              names = [ "a"
                      , "b", "c"
                      ]
          in  names!!k

main :: IO ()
main=do
        let m = M.fromList [(1,"one"),( 2,"two" )]
            g x | x>1 = -x
                | otherwise = x
        case M.lookup 1 m of
             Nothing->return ()
             Just s -> do putStrLn s
                          putStrLn (s ++
                                    "!")
        if M.null m
            then print 0
        else print (subtract 1 (g(-1)), (`div` 2) 4, (+1) 2)
        -- done
   where helper = 1 {- a
                       b -}
         other=2
