module Day16 (day16) where

import qualified Data.Array as A
import Data.Ix (inRange)
import Data.List (nub)
import qualified Data.Map.Strict as M
import Data.Maybe (listToMaybe)
import ListUtils (getBounds, minimumOn, search)
import qualified Pathing as P
import Utils (cyclicPred, cyclicSucc)

type Pos = (Integer, Integer)
data Dir = North | East | South | West
    deriving (Eq, Ord, Enum, Bounded, Show, A.Ix)

data Obj = Wall | Empty
    deriving (Eq, Show)

day16 :: String -> IO ()
day16 contents = do
    let (start, end, graph) = process $ lines contents
    let pathed = P.dijkstra graph (start, East)
    let (score, preds) = minimumOn fst [x | ((finalpos, _), x) <- M.assocs pathed, finalpos == end]
    print $ score
    print $ length $ nub $ (end :) $ map fst $ followBack pathed preds

process :: [[Char]] -> (Pos, Pos, P.Graph (Pos, Dir))
process contents = (start, end, graph)
  where
    bounds = getBounds contents
    start = maybe (error "no start location") fst $ listToMaybe $ search (== 'S') contents
    end = maybe (error "no end location") fst $ listToMaybe $ search (== 'E') contents
    grid = A.listArray bounds $ map (\case '#' -> Wall; _ -> Empty) $ concat contents
    graph = P.genGraph transitions [(p, d) | (p, Empty) <- A.assocs grid, d <- [North, South, East, West]]
    transitions (p, d) = onwards ++ rotations
      where
        onwards = [((p', d), 1) | let p' = step d p, inRange bounds p', grid A.! p' == Empty]
        rotations = [((p, cyclicSucc d), 1000), ((p, cyclicPred d), 1000)]

followBack :: (Ord a) => P.DistLookup a -> [a] -> [a]
followBack pathed = concatMap (\i -> i : followBack pathed (snd $ pathed M.! i))

step :: Dir -> Pos -> Pos
step North (r, c) = (r - 1, c)
step South (r, c) = (r + 1, c)
step East (r, c) = (r, c + 1)
step West (r, c) = (r, c - 1)
