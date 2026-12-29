{-# LANGUAGE Strict #-}

module Main where

-- A strict field gets a constructor with arithmetic inside of it. It has to be
-- built before it goes there, as nobody evaluates it again.
data Stream s = Stream {column :: Int, line :: Int, user :: s}

data State = State {names :: [String], lastColumn :: Int, lastLine :: Int, big :: Maybe Int}

newtype Parser a = Parser (Stream State -> Maybe (Stream State, a))

update :: (Int -> Int -> State -> State) -> Parser ()
update f = Parser $ \s -> Just (s {user = f (column s) (line s) (user s)}, ())

andThen :: Parser a -> (a -> Parser b) -> Parser b
andThen (Parser p) f = Parser $ \s -> case p s of
  Nothing -> Nothing
  Just (t, a) -> let Parser q = f a in q t

{-# NOINLINE step #-}
step :: Bool -> Parser ()
step ok =
  update (\c l st -> st {lastColumn = c - 1, lastLine = l}) `andThen` \_ ->
    if ok then push else Parser (const Nothing)

{-# NOINLINE push #-}
push :: Parser ()
push = update (\_ _ st -> st {names = show (lastColumn st) : names st})

main :: IO ()
main = do
  let Parser p = step True `andThen` \_ -> step True
  case p (Stream (length (show (line start))) 4 (user start)) of
    Just (s, ()) -> print (names (user s), lastColumn (user s), lastLine (user s), big (user s))
    Nothing -> putStrLn "nothing"
  where
    start = Stream 1 7 (State ["x"] 0 0 Nothing)
