import Algorithm.Astar (Astar)
import Algorithm.Astar qualified as Astar
import Algorithm.Dijkstra (Dijkstra)
import Algorithm.Dijkstra qualified as Dijkstra
import Data.List (find, sort, transpose)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromJust)
import Data.Set qualified as Set
import Text.Parsec (char, choice, many1, parse, sepBy, sepEndBy)

type Puzzle = Map (Int, Int) Char

type Node = [(Int, Int)]

startState :: [Puzzle] -> Node
startState [] = []
startState (grid : grids) = (fst . fromJust . find ((== '@') . snd) $ Map.toList grid) : startState grids

endState :: [Puzzle] -> Node
endState [] = []
endState (grid : grids) = (fst . fromJust . find ((== 'S') . snd) $ Map.toList grid) : endState grids

adjacent :: (Int, Int) -> [(Int, Int)]
adjacent (x, y) = [(x - 1, y), (x + 1, y), (x, y - 1), (x, y + 1)]

data Multi = Multi [Puzzle] Node

data Single = Single Puzzle

instance Astar Multi Node where
  heuristic (Multi puzzle goal) node = foldl1 max [Dijkstra.distance (Single graph) pos end | (graph, pos, end) <- zip3 puzzle node goal]
  neighbours (Multi puzzle _) node = (,1) <$> candidates
    where
      candidates = transpose [safeAdjacent pos grid | (pos, grid) <- node `zip` puzzle]
      safeAdjacent pos grid = [if npos `Map.member` grid then npos else pos | npos <- adjacent pos]

instance Dijkstra Single (Int, Int) where
  neighbours (Single grid) pos = [(npos, 1) | npos <- adjacent pos, npos `Map.member` grid]

solveAll :: [Puzzle] -> Int
solveAll puzzles = Astar.distance (Multi puzzles goal) (startState puzzles) (endState puzzles)
  where
    goal = endState puzzles

answer :: String -> Int
answer input = product $ solveAll <$> puzzles
  where
    Right puzzles = parse (puzzle `sepBy` (char '\n')) "" input
    puzzle = do
      inputLines <- many1 (choice $ char <$> "@S#.") `sepEndBy` (char '\n')
      let breaks = sort $ Set.toList $ foldl1 Set.intersection [Set.fromList [i | (i, ch) <- [0 ..] `zip` line, ch == '#'] | line <- inputLines]
       in return $ [toGrid [take to $ drop from line | line <- inputLines] | (from, to) <- breaks `zip` (drop 1 breaks)]
      where
        toGrid :: [String] -> Puzzle
        toGrid rows = Map.fromList [((x, y), ch) | (y, row) <- [0 ..] `zip` rows, (x, ch) <- [0 ..] `zip` row, ch /= '#']

main :: IO ()
main = getContents >>= print . answer
