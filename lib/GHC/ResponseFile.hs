-- | Files with more arguments for a program, named by `@file`.
module GHC.ResponseFile (getArgsWithResponseFiles, unescapeArgs, escapeArgs, expandResponse) where

import Control.Exception (IOException, try)
import Data.Char (isSpace)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO

-- | The arguments of the program, with those from response files in place of
-- each `@file`.
getArgsWithResponseFiles :: IO [String]
getArgsWithResponseFiles = getArgs >>= expandResponse

-- | Splits text at spaces. Quotes and backslashes protect what they do in a
-- shell.
--
-- >>> unescapeArgs "one 'two three' four\\ five"
-- ["one","two three","four five"]
unescapeArgs :: String -> [String]
unescapeArgs = filter (not . null) . start
  where
    start s = case dropWhile isSpace s of
      "" -> []
      t -> plain "" t
    plain acc s = case s of
      "" -> [reverse acc]
      '\\' : c : r -> plain (c : acc) r
      "\\" -> [reverse acc]
      '"' : r -> quoted '"' acc r
      '\'' : r -> quoted '\'' acc r
      c : r
        | isSpace c -> reverse acc : start r
        | otherwise -> plain (c : acc) r
    quoted q acc s = case s of
      "" -> [reverse acc]
      '\\' : c : r -> quoted q (c : acc) r
      c : r
        | c == q -> plain acc r
        | otherwise -> quoted q (c : acc) r

-- | One argument in each line, so that `unescapeArgs` gives them back.
escapeArgs :: [String] -> String
escapeArgs = unlines . map (concatMap escape)
  where
    escape c
      | isSpace c || c `elem` "\\'\"" = ['\\', c]
      | otherwise = [c]

-- | Replaces each `@file` by the arguments in that file. Ends the program when
-- a file cannot be read.
expandResponse :: [String] -> IO [String]
expandResponse = fmap concat . mapM expand
  where
    expand ('@' : f) = try (readFile f) >>= either (failed f) (pure . unescapeArgs)
    expand x = pure [x]
    failed :: String -> IOException -> IO [String]
    failed f e = do
      hPutStrLn stderr ("Error while expanding response file " ++ show f ++ ": " ++ show e)
      exitFailure
