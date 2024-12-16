module Day16 (day16) where

import Algorithm.Search
import qualified Data.Array.IArray as A
import Data.Maybe (listToMaybe)
import Utils (cyclicPred, cyclicSucc, getBounds, search)

type Pos = (Int, Int)
data Dir = North | East | South | West
    deriving (Eq, Ord, Enum, Bounded, Show)
data Obj = Wall | Empty
    deriving (Eq, Show)

day16 :: String -> IO ()
day16 contents = do
    let (start, end, grid) = process $ lines contents
    -- print grid
    let (score, _path) = maybe (error "no solution") id $ partA start end grid
    print score

process :: [[Char]] -> (Pos, Pos, A.Array Pos Obj)
process contents = (start, end, grid)
  where
    bounds = getBounds contents
    grid = A.listArray bounds $ map (\x -> if x == '#' then Wall else Empty) $ concat contents
    start = maybe (error "no start location") fst $ listToMaybe $ search (== 'S') contents
    end = maybe (error "no end location") fst $ listToMaybe $ search (== 'E') contents

partA :: Pos -> Pos -> A.Array Pos Obj -> Maybe (Integer, [(Pos, Dir)])
partA start end grid = dijkstraAssoc transitions finished initial
  where
    transitions (p, d) = (if grid A.!? (step d p) == Just Empty then (((step d p, d), 1) :) else id) $ [((p, cyclicSucc d), 1000), ((p, cyclicPred d), 1000)]
    finished (p, _) = p == end
    initial = (start, East)

step :: Dir -> Pos -> Pos
step North (r, c) = (r - 1, c)
step South (r, c) = (r + 1, c)
step East (r, c) = (r, c + 1)
step West (r, c) = (r, c - 1)
