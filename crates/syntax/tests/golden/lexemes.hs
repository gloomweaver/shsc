{-# LANGUAGE MagicHash #-}
-- operators, comments and names
a = f.g --> notComment
b = Data.Map.lookup M.. h -- comment
c = [False ..] ++ x' ++ _y {- nested {- comment -} -} ++ z
d = (0x1F, 0o17, 0b101, 1_000, 123456789012345678901234567890)
e = (1.5, 2e10, 3.25e-2, 1e3)
f = ('a', '\'', '\n', '\DEL', '\x41', '\^A', '"')
g = "a\SO\&H\SOH\1234\"\
    \gap" ++ "λ→"
h = (1#, 2##, 3.0##, 'c'#, "s"#, x#)
	i = tab ∷ λx
