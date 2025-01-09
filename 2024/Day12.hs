module Day12 (day12) where

import qualified Data.Array.IArray as A
import Data.Foldable (toList)
import qualified Data.Graph as G
import Data.Maybe (fromJust)
import qualified Data.Set as S
import ListUtils (getBounds)

type Pos = (Int, Int)
type Region = S.Set Pos
data Direction = North | East | South | West
    deriving (Eq, Ord, Show, Enum, Bounded)

getKey :: ((Char, [Direction]), Pos, [Pos]) -> Pos
getKey (_, k, _) = k

day12 :: String -> IO ()
day12 contents = do
    let array = A.listArray (getBounds (lines contents)) $ concat $ lines contents
    let (graph, nodeFromVertex, vertexFromKey) = G.graphFromEdges $ getEdges $ array
    let regions = map (S.map (getKey . nodeFromVertex) . S.fromList . toList) $ G.scc graph

    let areas = map S.size regions
    let perimeters = map (getPerim nodeFromVertex vertexFromKey) regions
    -- mapM_ print regions
    print $ sum $ zipWith (*) areas perimeters

    let sidecounts = map (sum . map (length . map length . flip contiguousSets [] . toList) . neighborSets) regions
    print $ sum $ zipWith (*) areas sidecounts

getEdges :: A.Array Pos Char -> [((Char, [Direction]), Pos, [Pos])]
getEdges nodes = [((variety, snd (neighbors pos variety)), pos, fst (neighbors pos variety)) | (pos, variety) <- A.assocs nodes]
  where
    neighbors pos variety = unzip [(pos', dir) | (pos', dir) <- adjacents pos, nodes A.!? pos' == Just variety]
      where
        adjacents (r, c) = [((r - 1, c), North), ((r + 1, c), South), ((r, c + 1), East), ((r, c - 1), West)]

getPerim :: (G.Vertex -> ((Char, [Direction]), Pos, [Pos])) -> (Pos -> Maybe G.Vertex) -> Region -> Int
getPerim nodeFromVertex vertexFromKey vs = foldr ((+) . countExternalSides) 0 vs
  where
    countExternalSides v = 4 - length matchingNeighbors
      where
        (_, _, matchingNeighbors) = nodeFromVertex $ fromJust $ vertexFromKey v

neighborSets :: Region -> [S.Set Pos]
neighborSets region = getNeighbors <$> [(-1, 0), (1, 0), (0, -1), (0, 1)]
  where
    getNeighbors (dr, dc) = S.difference (S.map (\(r, c) -> (r + dr, c + dc)) region) region

contiguousSets :: [Pos] -> [[Pos]] -> [[Pos]]
contiguousSets [] acc = acc
contiguousSets (p : ps) acc = contiguousSets ps $ go acc
  where
    go :: [[Pos]] -> [[Pos]]
    go [] = [[p]]
    go (x : xs) = if (any (isAdjacent p) x) then (p : x) : xs else x : go xs
    isAdjacent (r1, c1) rc2 = rc2 `elem` [(r1 - 1, c1), (r1 + 1, c1), (r1, c1 - 1), (r1, c1 + 1)]
