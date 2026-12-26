import Data.Foldable (foldlM)
import Data.List (sortOn)
import Data.Map (Map, fromList, insert, keys, toList, union, (!), (!?))
import Data.Maybe (fromJust, fromMaybe, isJust, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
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

data Path = Loop (Set Pos) | Path (Set Pos)

fromLoop (Loop ps) = ps

path :: Grid -> Heading -> Path
path = pathFrom Set.empty

pathFrom :: Set Pos -> Grid -> Heading -> Path
pathFrom initial = path_ Set.empty
  where
    path_ path board heading
      | at == '.' = Path path
      | here `Set.member` initial = Path path
      | here `Set.member` path = Loop path
      | otherwise = path_ (Set.insert here path) board (goNext heading at)
      where
        here = hpos heading
        at = board ! here

isSolved board =
  [] == [p | (p, '.') <- toList board]
    && (fromLoop $ path board $ S start)
      == Set.fromList [p | (p, ch) <- toList board, ch /= '#']
  where
    start = head [(x, 0) | x <- [0 ..], (board ! (x, 0)) /= '#']

placeOnly :: Grid -> Pos -> [Char] -> [Grid]
placeOnly board pos [ch] = [insert pos ch board]
placeOnly board _ [] = []
placeOnly board _ _ = [board]

placeEach :: Grid -> Pos -> [Char] -> [Grid]
placeEach board pos chs = (\ch -> insert pos ch board) <$> chs

solve :: (Grid -> Pos -> [Char] -> [Grid]) -> Grid -> Pos -> [Grid]
solve place grid pos = solve_ grid pos
  where
    solve_ :: Grid -> Pos -> [Grid]
    solve_ board pos
      | board ! pos == '.' = do
          updated <- place board pos $ options board pos
          if check updated pos == '.'
            then [board]
            else foldlM solve_ updated [p | p <- adjacent pos, check board p == '.']
      | otherwise = [board]

fill board = head $ foldlM (solve placeOnly) board [p | (p, '.') <- toList board]

groups board = foldl collectGroups [] [[p] | (p, '.') <- toList board]
  where
    collectGroups [] add = [add]
    collectGroups (g : gs) add
      | any (\p -> any (`elem` adjacent p) add) g = collectGroups gs (add ++ g)
      | otherwise = g : collectGroups gs add

solveGroup :: Grid -> [Pos] -> [Grid]
solveGroup board group = do
  solution <- foldlM (solve placeEach) board group
  return $ fromList $ (\p -> (p, solution ! p)) <$> group

answer :: Grid -> Grid
answer board = head [sol | sol <- foldlM merge board partials, isSolved sol]
  where
    partials :: [[Grid]]
    partials = sortOn length $ solveGroup board <$> groups board

    merge :: Grid -> [Grid] -> [Grid]
    merge board parts = do
      part <- parts
      let next = union part board
       in if impossible next (keys part) && not (isSolved next) then [] else return next

    impossible :: Grid -> [Pos] -> Bool
    impossible = impossibleFrom Set.empty

    impossibleFrom :: Set Pos -> Grid -> [Pos] -> Bool
    impossibleFrom _ _ [] = False
    impossibleFrom seen g (p : ps) =
      case pathFrom seen g (S p) of
        Path pa -> impossibleFrom pa g ps
        Loop l -> True

main :: IO ()
main = getContents >>= print . value . answer . fill . toGrid . lines
  where
    toGrid :: [[Char]] -> Grid
    toGrid l = fromList [((x, y), ch) | (y, row) <- zip [0 ..] l, (x, ch) <- zip [0 ..] row]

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
