{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Algorithm.Astar (Astar (..)) where

import Control.Monad.State.Lazy (State, evalState, gets, modify)
import Data.Heap (Entry (Entry), Heap)
import qualified Data.Heap as Heap
import Data.Map (Map, (!), (!?))
import qualified Data.Map as Map
import Data.Maybe (fromJust)

data AstarState n = AS
  { gs :: Map n Int,
    front :: Heap (Entry Int n)
  }

class (Ord n) => Astar g n where
  neighbours :: g -> n -> [(n, Int)]
  heuristic :: g -> n -> Int

  distance :: g -> n -> n -> Int
  distance graph start goal = evalState solution initState
    where
      initState :: AstarState n
      initState = AS (Map.singleton start 0) (Heap.singleton $ Entry 0 start)

      solution :: State (AstarState n) Int
      solution = do
        (next, cost) <- pop
        if next == goal
          then gets ((! goal) . gs)
          else continueSolution next

      continueSolution :: n -> State (AstarState n) Int
      continueSolution node = do
        current <- gets ((! node) . gs)
        sequence_ [accept next (current + cost) | (next, cost) <- neighbours graph node]
        solution

      accept :: n -> Int -> State (AstarState n) ()
      accept node cost = do
        best <- gets ((!? node) . gs)
        case best of
          Just v | v <= cost -> return ()
          _ -> do
            updateGs node cost
            push node f
            where
              f = cost + heuristic graph node

        return ()

      pop :: State (AstarState n) (n, Int)
      pop = do
        (Entry v node, fr) <- gets (fromJust . Heap.uncons . front)
        modify (\r -> r {front = fr})
        return (node, v)

      push :: n -> Int -> State (AstarState n) ()
      push pos weight = do
        fr <- gets front
        modify (\r -> r {front = Heap.insert (Entry weight pos) fr})

      updateGs :: n -> Int -> State (AstarState n) ()
      updateGs n v = do
        b <- gets gs
        modify (\r -> r {gs = Map.insert n v b})
