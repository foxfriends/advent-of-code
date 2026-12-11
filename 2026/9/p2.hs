import Data.Foldable (foldlM)
import Data.Map (Map, fromList, insert, toList, (!), (!?))
import Data.Maybe (fromMaybe, maybeToList)
import Debug.Trace

type Pos = (Int, Int)

data Heading = R Pos | L Pos | T Pos | B Pos | S Pos deriving (Eq, Show)

hpos (S pos) = pos
hpos (R pos) = pos
hpos (L pos) = pos
hpos (T pos) = pos
hpos (B pos) = pos

type Grid = Map Pos Char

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

goNext :: Heading -> Char -> Heading
goNext (S (x, y)) '|' = B (x, y + 1)
goNext (S (x, y)) 'J' = L (x - 1, y)
goNext (S (x, y)) '7' = L (x - 1, y)
goNext (S (x, y)) '-' = R (x + 1, y)
goNext (S (x, y)) 'L' = R (x + 1, y)
goNext (S (x, y)) 'F' = R (x + 1, y)
goNext (R (x, y)) '-' = R (x + 1, y)
goNext (R (x, y)) 'J' = T (x, y - 1)
goNext (R (x, y)) '7' = B (x, y + 1)
goNext (L (x, y)) '-' = L (x - 1, y)
goNext (L (x, y)) 'L' = T (x, y - 1)
goNext (L (x, y)) 'F' = B (x, y + 1)
goNext (T (x, y)) '|' = T (x, y - 1)
goNext (T (x, y)) '7' = L (x - 1, y)
goNext (T (x, y)) 'F' = R (x + 1, y)
goNext (B (x, y)) '|' = B (x, y + 1)
goNext (B (x, y)) 'J' = L (x - 1, y)
goNext (B (x, y)) 'L' = R (x + 1, y)

options :: Grid -> (Int, Int) -> [Char]
options board (x, y) =
  filter (onBot $ check board (x, y + 1)) $
    filter (onTop $ check board (x, y - 1)) $
      filter (onLeft $ check board (x - 1, y)) $
        filter (onRight $ check board (x + 1, y)) $
          ['|', '-', '7', 'F', 'J', 'L']

adjacent (x, y) = [(x - 1, y), (x + 1, y), (x, y + 1), (x, y - 1)]

solved board = [] == [p | (p, '.') <- toList board]

solve :: Grid -> Pos -> [Grid]
solve board = maybeToList . solvePartial board
  where
    solvePartial :: Grid -> Pos -> Maybe Grid
    solvePartial board pos
      | board ! pos == '.' = placeOnly board pos $ options board pos
      | otherwise = Just board

    placeOnly :: Grid -> Pos -> [Char] -> Maybe Grid
    placeOnly board pos [ch] =
      let updated = insert pos ch board
       in if isLoop updated (S pos) && not (solved updated)
            then Nothing
            else foldlM solvePartial updated [p | p <- adjacent pos, check board p == '.']
    placeOnly board _ [] = Nothing
    placeOnly board _ _ = Just board

    isLoop = isLoop_ []
      where
        isLoop_ path board heading
          | at == '.' = False
          | here `elem` path = True
          | otherwise = isLoop_ (here : path) board (goNext heading at)
          where
            here = hpos heading
            at = board ! here

answers :: Grid -> [Grid]
answers board = do
  initial <- foldlM solve board [p | (p, '.') <- toList board]
  solveAll initial $ S start
  where
    start : _ = [(x, 0) | x <- [0 ..], (board ! (x, 0)) /= '#']

    solveAll :: Grid -> Heading -> [Grid]
    solveAll board heading
      | heading == T start && solved board = [board]
      | heading == T start = []
      | at == '.' = do
          opt <- options board here
          updated <- foldlM solve (insert here opt board) [p | p <- adjacent here, check board p == '.']
          solveAll updated $ goNext heading opt
      | otherwise = solveAll board $ goNext heading at
      where
        here = hpos heading
        at = board ! here

value :: Grid -> Int
value board = sum $ cost <$> toList board
  where
    cost ((x, y), ch) = (1 + 1000 * x + y) * base ch

    base '|' = 2
    base '-' = 3
    base 'F' = 5
    base '7' = 7
    base 'L' = 11
    base 'J' = 13
    base _ = 0

main :: IO ()
main = getContents >>= print . value . head . answers . fromList . toGrid . lines
  where
    toGrid :: [[Char]] -> [((Int, Int), Char)]
    toGrid l = [((x, y), ch) | (y, row) <- zip [0 ..] l, (x, ch) <- zip [0 ..] row]
