{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | What the interactive prompt wraps around its input.
module Shsc.Interactive where

import Data.Char (isAlpha, isAlphaNum, isDigit, isUpper)
import Shsc.Base
import System.IO (hFlush, hPutStr, hPutStrLn, print, putStrLn, stderr, stdout)

foreign import prim "c:hs_repl_failed" replFailed# :: World# -> Ret# Int#

-- | Holds the results of a statement, which may be undefined themselves.
data Results a = Results a

-- | Runs the action when its value is first needed, and never again.
run :: IO a -> Results a
run (IO m) = case m world# of Ret# a -> Results a

after :: Results a -> IO b -> IO b
after r io = IO (\w -> case r of Results _ -> unIO io w)

-- | Takes the place of `runMainIO`.
start, startColour :: IO a -> IO ()
start = startWith "" "*** Exception: "
startColour = startWith "\ESC[0m" "\ESC[1;31m*** Exception:\ESC[0m "

-- | `reset` ends a colour that the exception may have cut short.
startWith :: String -> String -> IO a -> IO ()
startWith reset title m =
  set 0 (toException NonTermination)
    >> set 1 (toException BlockedIndefinitelyOnMVar)
    >> set 2 (toException BlockedIndefinitelyOnSTM)
    >> set 4 (toException UserInterrupt)
    >> catchAny (m >> flush) failed
  where
    set (I# i) e = IO (\w -> case setException# i e w of Ret# _ -> Ret# ())
    flush = quiet (hFlush stdout) >> quiet (hFlush stderr)
    quiet a = catchAny a (\_ -> return ())
    failed e = IO (\w -> case replFailed# w of Ret# _ -> Ret# ()) >> quiet (putStr reset) >> flush >> report e >> flush
    report e =
      catchAny
        ( case fromException e of
            Just UserInterrupt -> hPutStrLn stderr "Interrupted."
            _ -> hPutStr stderr title >> hPutStrLn stderr (displayException e)
        )
        report

-- | A statement whose result is not shown.
only :: IO a -> IO ()
only m = m >> return ()

give :: a -> IO a
give = return

display :: (Show a) => a -> IO ()
display = print

displayColour :: (Show a) => a -> IO ()
displayColour x = putStrLn (paint (show x))

-- | Colours what `show` gives, lazily, as results may never end.
paint :: String -> String
paint [] = []
-- Text with colours of its own stays as it is.
paint s@('\ESC' : _) = s
paint ('"' : cs) = green ('"' : string cs)
paint ('\'' : cs) | Just (a, b) <- character cs = green ('\'' : a ++ off (paint b))
paint (c : cs)
  | isDigit c = "\ESC[35m" ++ c : word digit cs
  | isUpper c = "\ESC[36m" ++ c : word letter cs
  | isAlpha c || c == '_' = c : rest cs
  | otherwise = c : paint cs
  where
    digit d = isAlphaNum d || d == '.'
    letter d = isAlphaNum d || d == '_' || d == '\''
    word p (d : ds) | p d = d : word p ds
    word _ ds = off (paint ds)
    rest (d : ds) | letter d = d : rest ds
    rest ds = paint ds

green, off :: String -> String
green s = "\ESC[32m" ++ s
off s = "\ESC[0m" ++ s

string :: String -> String
string ('\\' : c : cs) = '\\' : c : string cs
string ('"' : cs) = '"' : off (paint cs)
-- `show` never breaks a string over lines, so this was something else.
string ('\n' : cs) = off (paint ('\n' : cs))
string (c : cs) = c : string cs
string [] = off []

-- | The rest of a character literal, and what follows.
character :: String -> Maybe (String, String)
character ('\\' : c : cs) = case break (== '\'') (take 8 cs) of
  (a, _ : _) -> Just ('\\' : c : a ++ "'", drop (length a + 1) cs)
  _ -> Nothing
character (c : '\'' : cs) = Just ([c, '\''], cs)
character _ = Nothing
