import Debug.Trace
import Control.Monad (foldM)
import Data.Maybe (isJust, fromJust)
import Data.List (find)

chunks :: Int -> [a] -> [[a]]
chunks n = chunks_ n []
  where
    chunks_ _ chunk [] = [reverse chunk]
    chunks_ 0 chunk rest = reverse chunk : chunks_ n [] rest
    chunks_ n chunk (a:rest) = chunks_ (n - 1) (a:chunk) rest

merge :: String -> String -> Maybe String
merge [] ys = Just ys
merge (x:xs) [] = (x:) <$> merge xs []
merge ('?':xs) (y:ys) = (y:) <$> merge xs ys
merge (x:xs) ('?':ys) = (x:) <$> merge xs ys
merge (x:xs) (y:ys)
  | x == y = (x:) <$> merge xs ys
  | otherwise = Nothing

solvable :: String -> Int -> Bool
solvable str n = isJust $ foldM merge []  $ chunks n str

answer :: String -> Int
answer str = fromJust $ find (solvable str) [1 .. length str]

main :: IO ()
main = getContents >>= print . answer . concat  . lines
