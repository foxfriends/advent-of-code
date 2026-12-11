import Data.Map (Map, fromList, insert, toList, (!?))
import Data.Maybe (fromMaybe)

type Grid = Map (Int, Int) Char

check :: Grid -> (Int, Int) -> Char
check grid pos = fromMaybe '#' $ grid !? pos

onBot '.' _ = True
onBot ch opt = openBot opt == openTop ch

onTop '.' _ = True
onTop ch opt = openBot ch == openTop opt

onLeft '.' _ = True
onLeft ch opt = openRight ch == openLeft opt

onRight '.' _ = True
onRight ch opt = openRight opt == openLeft ch

openBot ch = ch == '|' || ch == 'F' || ch == '7'

openTop ch = ch == '|' || ch == 'L' || ch == 'J'

openLeft ch = ch == '-' || ch == '7' || ch == 'J'

openRight ch = ch == '-' || ch == 'F' || ch == 'L'

options :: Grid -> (Int, Int) -> [Char]
options board (x, y) =
  filter (onBot $ check board (x, y + 1)) $
    filter (onTop $ check board (x, y - 1)) $
      filter (onLeft $ check board (x - 1, y)) $
        filter (onRight $ check board (x + 1, y)) $
          ['|', '-', '7', 'F', 'J', 'L']

adjacent (x, y) = [(x - 1, y), (x + 1, y), (x, y + 1), (x, y - 1)]

solve :: Grid -> (Int, Int) -> Grid
solve board pos = case options board pos of
  [ch] -> foldl solve (insert pos ch board) [p | p <- adjacent pos, check board p == '.']
  otherwise -> board

answer :: Grid -> Grid
answer board = foldl solve board [p | (p, '.') <- toList board]

value :: Grid -> Int
value board = sum $ fmap (\((x, y), ch) -> (1 + 1000 * x + y) * base ch) $ toList board
  where
    base '|' = 2
    base '-' = 3
    base 'F' = 5
    base '7' = 7
    base 'L' = 11
    base 'J' = 13
    base _ = 0

main :: IO ()
main = getContents >>= print . value . answer . fromList . toGrid . lines
  where
    toGrid :: [[Char]] -> [((Int, Int), Char)]
    toGrid l = [((x, y), ch) | (y, row) <- zip [0 ..] l, (x, ch) <- zip [0 ..] row]
