{-# LANGUAGE TemplateHaskell #-}
-- | Lenses, made by splices and used.
module Main where
import "lens" Control.Lens
import qualified "containers" Data.Map as M
import Data.Char (toUpper)

data Address = Address { _street :: String, _zips :: [Int] } deriving Show
data Person = Person { _name :: String, _address :: Address, _tags :: M.Map String Int } deriving Show
data Shape = Circle Double | Box { _w, _h :: Double } deriving Show
makeLenses ''Address
makeLenses ''Person
makePrisms ''Shape

class HasSize a where size :: Lens' a Int
instance HasSize Person where size = address . zips . singular (ix 0)

main :: IO ()
main = do
  let p = Person "Ann" (Address "Main St" [1, 2, 3]) (M.fromList [("a", 1)])
  putStrLn (p ^. address . street)
  print (p & address . zips . traverse *~ 2 & name %~ map toUpper)
  print (p & tags . at "b" ?~ 5 & tags . ix "a" +~ 10)
  print (sumOf (address . zips . folded) p, p ^? tags . ix "zz", p ^.. address . zips . each . filtered odd)
  print (p ^. size, (p & size .~ 9) ^. address . zips)
  print ([Circle 1, Box 2 3, Circle 4] ^.. each . _Circle, Box 2 3 ^? _Box, _Circle # 7)
  print ((1, (2, "x")) & _2 . _1 .~ 'c' & _1 +~ 1, ["ab", "cd"] ^. ix 1 . to reverse)
  print (anyOf both even (1, 2), over (mapped . _Just) (+ 1) [Just 1, Nothing], itoListOf ifolded "hi")
  print (p & address <>~ mempty', "10" ^? _Show', [3, 1, 2] ^.. folded . to negate)
  where mempty' = Address "" []; _Show' = prism' show (\s -> case reads s of [(n, "")] -> Just (n :: Int); _ -> Nothing)
instance Semigroup Address where Address a b <> Address c d = Address (a <> c) (b <> d)
