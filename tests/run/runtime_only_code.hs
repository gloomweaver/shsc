{-# LANGUAGE GHCForeignImportPrim, MagicHash, UnboxedTuples, UnliftedFFITypes #-}
-- Code that is only for ghc's runtime system may be there as long as nothing calls it, and
-- one value for several copies of a library.
import Data.IORef
import Foreign.Ptr
import GHC.Conc.Sync (sharedCAF)
import GHC.Exts

foreign import prim "stg_paniczh" panic# :: Addr# -> (# #)

main :: IO ()
main = do
  place <- newIORef nullPtr
  let getOrSet p = do
        old <- readIORef place
        if old == nullPtr then writeIORef place p >> pure p else pure old
  a <- sharedCAF "first" getOrSet
  b <- sharedCAF "second" getOrSet
  print (a, b)
  if length a > 100 then case panic# "never"# of (# #) -> pure () else putStrLn "no panic"
