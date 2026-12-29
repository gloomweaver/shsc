-- Snake. The arrow keys turn, Enter starts again after a game over.
-- `shsc run snake.hs` is all it needs: the import of raylib says where to get it.
module Main (main) where

import Control.Monad (forM_, unless, when)
import Foreign.C.Types (CInt)
import C "github.com/raysan5/raylib@6.2/raylib.h" as R

type Cell = (CInt, CInt)

data Game = Game
  { snake :: [Cell], -- the head comes first
    heading :: Cell,
    turns :: [Cell], -- pressed, but not made yet
    food :: Cell,
    seed :: Int,
    over :: Bool
  }

cols, rows, size :: CInt
(cols, rows, size) = (24, 18, 30)

-- The rules, all pure

newGame :: Int -> Game
newGame s = placeFood (Game [(x, 9) | x <- [8, 7, 6]] (1, 0) [] (0, 0) s False)

-- | Puts food on a free cell. Without one the board is full, and the game is over.
placeFood :: Game -> Game
placeFood g
  | null free = g {over = True}
  | otherwise = g {food = free !! (next `div` 65536 `mod` length free), seed = next}
  where
    free = [(x, y) | x <- [0 .. cols - 1], y <- [0 .. rows - 1], (x, y) `notElem` snake g]
    next = (seed g * 1103515245 + 12345) `mod` 2147483648

-- | Keeps up to two turns for the next steps. Each has to be a real turn from the
-- one before, so the snake never runs back into itself.
press :: Game -> CInt -> Game
press g key
  | over g = if key == R.KEY_ENTER then newGame (seed g) else g
  | otherwise = case lookup key arrows of
      Just (dx, dy) | length (turns g) < 2, dx * lx + dy * ly == 0 -> g {turns = turns g ++ [(dx, dy)]}
      _ -> g
  where
    (lx, ly) = last (heading g : turns g)
    arrows = [(R.KEY_UP, (0, -1)), (R.KEY_DOWN, (0, 1)), (R.KEY_LEFT, (-1, 0)), (R.KEY_RIGHT, (1, 0))]

step :: Game -> Game
step g
  | over g = g
  | hit = g {over = True}
  | eats = placeFood moved
  | otherwise = moved
  where
    (dx, dy) = head (turns g ++ [heading g])
    (x, y) = head (snake g)
    new@(nx, ny) = (x + dx, y + dy)
    eats = new == food g
    body = if eats then snake g else init (snake g)
    hit = nx < 0 || ny < 0 || nx >= cols || ny >= rows || new `elem` body
    moved = g {snake = new : body, heading = (dx, dy), turns = drop 1 (turns g)}

-- Drawing

draw :: Game -> IO ()
draw g = do
  R.beginDrawing
  R.clearBackground (R.Color 24 28 36 255)
  cell R.RED (food g)
  forM_ (drop 1 (snake g)) (cell R.GREEN)
  cell R.YELLOW (head (snake g))
  R.drawText ("Score " ++ show (length (snake g) - 3)) 10 10 20 R.RAYWHITE
  when (over g) $ do
    centered "Game over" 200 50 R.RAYWHITE
    centered "Press Enter to play again" 270 20 R.LIGHTGRAY
  R.endDrawing
  where
    cell color (x, y) = R.drawRectangle (x * size + 1) (y * size + 1) (size - 2) (size - 2) color

centered :: String -> CInt -> CInt -> R.Color -> IO ()
centered text y height color = do
  width <- R.measureText text height
  R.drawText text ((cols * size - width) `div` 2) y height color

-- The window

main :: IO ()
main = do
  R.initWindow (cols * size) (rows * size) "Snake"
  R.setTargetFPS 60
  start <- R.getRandomValue 1 1000000
  loop 1 (newGame (fromIntegral start))
  R.closeWindow

-- | Draws 60 times a second and moves the snake in every eighth frame.
loop :: Int -> Game -> IO ()
loop frame old = do
  keys <- pressedKeys
  let game = foldl press old keys
      new = if frame `mod` 8 == 0 then step game else game
  draw new
  done <- R.windowShouldClose
  unless done (loop (frame + 1) new)

-- | The keys since the last frame, in order.
pressedKeys :: IO [CInt]
pressedKeys = do
  key <- R.getKeyPressed
  if key == 0 then pure [] else (key :) <$> pressedKeys
