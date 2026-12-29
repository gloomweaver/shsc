{-# LANGUAGE TemplateHaskell, QuasiQuotes #-}
module Quotes where

a x = [| x + $(lift 1) * $y |]
b c = [|| ($$c, $$(d 'c')) ||]
t = [t| Maybe $(conT ''Int) -> $u |]
p = [p| (x, Just _) |]
ds n = [d|
  data T = A | B
  f $(varP n) = $(varE n)
  |]
names = ('f, 'Just, ''Maybe, '(+), ''[], 'x', '\'')
q = [sql|select * from |x| where [1]|]
r = f $ x $y
$(pure [])
makeLenses ''T
