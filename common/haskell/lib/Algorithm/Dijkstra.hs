{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Algorithm.Dijkstra (Dijkstra (..)) where

import Control.Monad.State.Lazy (State, evalState, gets, modify)
import Data.Heap (Entry (Entry), Heap)
import qualified Data.Heap as Heap
import Data.Map (Map, (!?))
import qualified Data.Map as Map
import Data.Maybe (fromJust)

data DijkstraState n = DS {best :: Map n Int, front :: Heap (Entry Int n)}

class (Ord n) => Dijkstra g n where
  neighbours :: g -> n -> [(n, Int)]

  distance :: g -> n -> n -> Int
  distance graph start goal = evalState solution initState
    where
      initState :: DijkstraState n
      initState = DS (Map.singleton start 0) (Heap.singleton $ Entry 0 start)

      solution :: State (DijkstraState n) Int
      solution = gets ((!? goal) . best) >>= checkSolution

      checkSolution :: Maybe Int -> State (DijkstraState n) Int
      checkSolution (Just result) = return result
      checkSolution Nothing = do
        (from, score) <- pop
        record <- gets ((!? from) . best)
        if record /= Just score
          then solution
          else do
            sequence_ $ [accept score to cost | (to, cost) <- neighbours graph from]
            solution

      accept :: Int -> n -> Int -> State (DijkstraState n) ()
      accept score to cost = do
        prev <- gets ((!? to) . best)
        case prev of
          Just v | alt >= v -> return ()
          _ -> do
            updateBest to alt
            push to alt
        where
          alt = score + cost

      pop :: State (DijkstraState n) (n, Int)
      pop = do
        (Entry v node, fr) <- gets (fromJust . Heap.uncons . front)
        modify (\r -> r {front = fr})
        return (node, v)

      push :: n -> Int -> State (DijkstraState n) ()
      push pos weight = do
        fr <- gets front
        modify (\r -> r {front = Heap.insert (Entry weight pos) fr})

      updateBest :: n -> Int -> State (DijkstraState n) ()
      updateBest n v = do
        b <- gets best
        modify (\r -> r {best = Map.insert n v b})
