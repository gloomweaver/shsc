{-# LANGUAGE OverloadedStrings, PackageImports, TupleSections #-}
import qualified "text" Data.Text as T
import qualified "text" Data.Text.Lazy as TL
import qualified "text" Data.Text.Lazy.Builder as TB
import qualified "text" Data.Text.Lazy.Builder.Int as TB
import qualified "text" Data.Text.Encoding as T
import qualified "text" Data.Text.Read as T
import qualified "bytestring" Data.ByteString as BS
import qualified "bytestring" Data.ByteString.Char8 as B
import qualified "bytestring" Data.ByteString.Lazy.Char8 as BL
import qualified "bytestring" Data.ByteString.Builder as BB
import qualified "bytestring" Data.ByteString.Short as SB
import qualified "vector" Data.Vector as V
import qualified "vector" Data.Vector.Unboxed as U
import qualified "vector" Data.Vector.Storable as S
import qualified "vector" Data.Vector.Unboxed.Mutable as M
import qualified "containers" Data.Map.Strict as Map
import qualified "containers" Data.IntMap as IM
import qualified "containers" Data.Sequence as Seq
import qualified "containers" Data.Set as Set
import qualified "containers" Data.Graph as G
import qualified "containers" Data.Tree as Tr
import qualified "unordered-containers" Data.HashMap.Strict as H
import "hashable" Data.Hashable
import qualified "attoparsec" Data.Attoparsec.ByteString.Char8 as A
import "time" Data.Time
import "time" Data.Time.Clock.POSIX
import "random" System.Random
import "mtl" Control.Monad.State
import "mtl" Control.Monad.Writer
import "stm" Control.Concurrent.STM
import "directory" System.Directory
import "process" System.Process
import "primitive" Data.Primitive.ByteArray
import Control.Concurrent
import Data.List (sort)

main :: IO ()
main = do
  let t = "Grüße, Welt ✓ 𝄞 naïve"
  print (T.length t, T.reverse t, T.toUpper t, T.toCaseFold t, T.unpack (T.take 7 t), T.drop 12 t)
  print (T.encodeUtf8 t, T.decodeUtf8 (T.encodeUtf8 t) == t, T.decodeUtf8' "\xff\&abc")
  print (T.splitAt 6 t, T.takeEnd 3 t, T.breakOnEnd " " t, T.chunksOf 5 t, T.center 30 '*' t)
  print (T.replace "l" "LL" "hello world", T.count "o" "foo boo", T.justifyLeft 6 '.' "ab", T.stripSuffix "lt" "Welt")
  print (T.decodeLatin1 "caf\233", T.encodeUtf16LE "a✓", T.compareLength t 5, T.isPrefixOf "Gr" t, T.zipWith max "abc" "bab")
  print (TL.toStrict (TB.toLazyText (TB.decimal (12345 :: Int) <> TB.singleton ' ' <> TB.hexadecimal (255 :: Int))), T.signed T.decimal "-42x" :: Either String (Int, T.Text), T.double "3.25e2 z")
  print (TL.length (TL.replicate 100000 "ab✓"), TL.words "a  b c", TL.reverse "ab✓")
  print (BS.sort "hello", B.count 'l' "hello", BS.breakSubstring "lo" "hello", B.readInt "12ab", BS.isInfixOf "ell" "hello", BS.reverse "abc", BS.intercalate ", " ["a", "b"])
  print (BL.length (BL.cycle "abc" `seq` BL.take 100001 (BL.cycle "abc")), BB.toLazyByteString (BB.intDec 5 <> BB.doubleDec 1.5 <> BB.word32BE 258 <> BB.wordHex 48879), SB.toShort "abc", BS.maximum "azb", BS.unsnoc "ab", BS.findIndex (== 98) "ab")
  print (BS.foldl' (\a w -> a * 31 + fromIntegral w) (7 :: Int) (BS.replicate 1000 200), BS.isValidUtf8 "\xc3\xa9", BS.isValidUtf8 "\xc3", BS.zip "ab" "cd", BS.elemIndexEnd 97 "banana")
  print (V.fromList [3, 1, 2 :: Int] V.! 1, V.toList (V.zipWith (+) (V.enumFromN 1 5) (V.fromList [10 .. 14 :: Int])), U.sum (U.generate 1000 (\i -> i * i)), S.maximum (S.fromList [1.5, 2.5 :: Double]), U.unzip (U.fromList [(1 :: Int, 'a'), (2, 'b')]))
  print (U.modify (\v -> M.swap v 0 2) (U.fromList [1, 2, 3 :: Int]), V.imap (,) (V.fromList ("ab" :: String)), U.accumulate (+) (U.replicate 3 0) (U.fromList [(0, 1), (2, 5), (0, 3 :: Int)]), V.group (V.fromList [1, 1, 2 :: Int]) == [V.fromList [1, 1], V.fromList [2]], U.prescanl' (+) 0 (U.fromList [1, 2, 3 :: Int]))
  let m = Map.fromListWith (++) [(k `mod` 7, [k]) | k <- [1 .. 20 :: Int]]
  print (Map.lookupMin m, Map.foldrWithKey (\k v a -> k + length v + a) 0 m, Map.splitLookup 3 m, Map.elemAt 2 m, Map.alter (fmap (0 :)) 2 m Map.! 2)
  print (IM.unionWith (+) (IM.fromList [(1, 1), (-5, 2)]) (IM.fromList [(1, 10), (900, 3 :: Int)]), IM.split 1 (IM.fromList (zip [-2 .. 3] ("abcdef" :: String))), Seq.sort (Seq.fromList [3, 1, 2 :: Int]) Seq.|> 9, Seq.chunksOf 2 (Seq.fromList ("abcd" :: String)), Set.powerSet (Set.fromList ("abc" :: String)))
  print (G.topSort (G.buildG (0, 4) [(0, 1), (1, 2), (3, 2), (4, 0)]), map G.flattenSCC (G.stronglyConnComp [('a', 1, [2]), ('b', 2, [1]), ('c', 3 :: Int, [3])]))
  putStr (Tr.drawTree (Tr.Node "a" [Tr.Node "b" [], Tr.Node "c" [Tr.Node "d" []]]))
  print (sort (H.toList (H.unionWith (+) (H.fromList [(T.pack (show i), i) | i <- [1 .. 50 :: Int]]) (H.fromList [("3", 100), ("x", 7)]))))
  print (hash (5 :: Int), H.size (H.fromList [(i, ()) | i <- [1 .. 10000 :: Int]]), hash ("abc" :: BS.ByteString) == hash ("abc" :: BS.ByteString))
  print (A.parseOnly (A.sepBy (A.signed A.decimal :: A.Parser Int) (A.char ',') <* A.endOfInput) "1,-2,30", A.parseOnly A.double "2.5e-3", A.parseOnly (A.string "ab" *> A.takeWhile A.isDigit) "ab12c")
  print (fromGregorian 2024 2 29, addGregorianYearsClip 1 (fromGregorian 2024 2 29), diffDays (fromGregorian 2026 12 29) (fromGregorian 2000 1 1), toGregorian (ModifiedJulianDay 60000), posixSecondsToUTCTime 1.5e9)
  print (formatTime defaultTimeLocale "%A %e %B %Y %H:%M:%S%Q %j %V" (posixSecondsToUTCTime 1234567890.25), parseTimeM True defaultTimeLocale "%Y-%m-%d %H:%M" "2026-12-29 18:05" :: Maybe UTCTime)
  let g = mkStdGen 7
  print (take 5 (randomRs (1, 100 :: Int) g), take 3 (randoms g :: [Double]), fst (random g :: (Bool, StdGen)), fst (uniformR ('a', 'z') g))
  print (runState (mapM (\x -> state (\s -> (s * x, s + x))) [1 .. 5 :: Int]) 1, runWriter (tell ("a" :: String) >> tell "b" >> pure 'c'))
  v <- newTVarIO (0 :: Int)
  d <- newEmptyMVar
  mapM_ (\i -> forkIO (atomically (modifyTVar' v (+ i)) >> putMVar d ())) [1 .. 100]
  mapM_ (const (takeMVar d)) [1 .. 100 :: Int]
  readTVarIO v >>= print
  createDirectoryIfMissing True "cmpdir/sub" >> writeFile "cmpdir/x" "hé\n" >> copyFile "cmpdir/x" "cmpdir/y"
  listDirectory "cmpdir" >>= print . sort
  getFileSize "cmpdir/y" >>= print
  removePathForcibly "cmpdir" >> doesPathExist "cmpdir" >>= print
  readProcessWithExitCode "sh" ["-c", "cat; echo err >&2; exit 3"] "in" >>= print
  print (byteArrayFromList [1, 2, 3 :: Int], sizeofByteArray (byteArrayFromList [1, 2, 3 :: Int]), compare (byteArrayFromList ("ab" :: String)) (byteArrayFromList ("ac" :: String)))
