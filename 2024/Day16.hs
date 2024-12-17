module Day16 (day16) where

import qualified Data.Array.IArray as A
import Data.List (nub)
import qualified Data.Map.Strict as M
import Data.Maybe (listToMaybe)
import qualified Data.Set as S
import Pathing
import Utils (cyclicPred, cyclicSucc, getBounds, minimumOn, search)

type Pos = (Int, Int)
data Dir = North | East | South | West
    deriving (Eq, Ord, Enum, Bounded, Show, A.Ix)

data Obj = Wall | Empty
    deriving (Eq, Show)

day16 :: String -> IO ()
day16 contents = do
    let (start, end, grid) = process $ lines contents
    let graph = process' grid
    let pathed = Pathing.dijkstra graph (start, East)
    let (final, (score, preds)) = minimumOn (fst . snd) $ filter ((== end) . fst . fst) $ M.assocs pathed
    print $ score
    print $ length $ nub $ map fst $ follow (start, East) pathed S.empty (final, (score, preds))

-- mapM_ print $ follow (start, East) pathed (S.empty) (final, (score, preds))

process :: [[Char]] -> (Pos, Pos, A.Array Pos Obj)
process contents = (start, end, grid)
  where
    bounds = getBounds contents
    grid = A.listArray bounds $ map (\case '#' -> Wall; _ -> Empty) $ concat contents
    start = maybe (error "no start location") fst $ listToMaybe $ search (== 'S') contents
    end = maybe (error "no end location") fst $ listToMaybe $ search (== 'E') contents

process' :: A.Array Pos Obj -> Graph (Pos, Dir)
process' grid = M.fromList [((p, d), transitions (p, d)) | (p, Empty) <- A.assocs grid, d <- [North, South, East, West]]
  where
    transitions (p, d) = M.fromList $ (if grid A.!? (step d p) == Just Empty then (((step d p, d), (Dist 1)) :) else id) $ [((p, cyclicSucc d), (Dist 1000)), ((p, cyclicPred d), (Dist 1000))]

follow :: (Pos, Dir) -> M.Map (Pos, Dir) (Distance, [(Pos, Dir)]) -> S.Set (Pos, Dir) -> ((Pos, Dir), (Distance, [(Pos, Dir)])) -> [(Pos, Dir)]
follow start pathed seen (x, (_, preds))
    | start == x = [x]
    | x `S.member` seen = []
    | otherwise = x : concatMap (\i -> follow start pathed (S.insert x seen) (i, pathed M.! i)) preds

step :: Dir -> Pos -> Pos
step North (r, c) = (r - 1, c)
step South (r, c) = (r + 1, c)
step East (r, c) = (r, c + 1)
step West (r, c) = (r, c - 1)
