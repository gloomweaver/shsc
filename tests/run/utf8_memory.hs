{-# LANGUAGE MagicHash, ExtendedLiterals, UnboxedTuples #-}
import GHC.Encoding.UTF8
import GHC.Exts
import GHC.Word
import GHC.Int
import Foreign
import GHC.Ix
s = "a\0\233\8364\128512z"
main = do
  let a () = utf8EncodeByteArray# s
  print (utf8EncodedLength s, I# (sizeofByteArray# (a ())), utf8DecodeByteArray# (a ()) == s, utf8CountCharsByteArray# (a ()))
  p <- mallocForeignPtrBytes 40
  withForeignPtr p (\q -> utf8EncodePtr q s >> peekArray (utf8EncodedLength s) q >>= print)
  print (utf8DecodeForeignPtr p 1 (utf8EncodedLength s - 1))
  print [compare x y == utf8CompareByteArray# (utf8EncodeByteArray# x) (utf8EncodeByteArray# y) | x <- l, y <- l]
  print (W8# 0xF#Word8, W64# 7#Word64, I8# -3#Int8, I# 5#Int, W# 6#Word, W16# 0xFFFF#Word16)
  print (unsafeRangeSize ((0,1),(2,3)) :: Int, minBound :: (Bool,Bool,Char,Bool))
  where l = ["", "\0", "a", "a\0", "ab", "\233", "\8364a"]
