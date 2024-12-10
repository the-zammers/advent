module Day10 (day10) where

import Data.Array ((!))
import Data.Graph (Graph, Vertex)
import qualified Data.Graph as G

type Pos = (Int, Int)
type Path = [(Vertex, Vertex)]

day10 :: Maybe String -> IO ()
day10 Nothing = error "input required"
day10 (Just contents) = do
    let (graph, nodeFromVertex, _) = G.graphFromEdges $ getEdges $ index2 $ lines contents
    let paths = getTrails graph ((\(node, _, _) -> node) . nodeFromVertex)
    print $ length $ filter (not . null) paths
    print $ length $ concat paths

-- | Turn an indexed list into a graphFromEdges-style edgelist
getEdges :: [(Pos, Char)] -> [(Char, Pos, [Pos])]
getEdges nodes = [(height, pos, [pos' | (pos', height') <- nodes, pos `isAdjacent` pos', height `connectsTo` height']) | (pos, height) <- nodes]
  where
    isAdjacent (r, c) = flip elem [(r + 1, c), (r - 1, c), (r, c + 1), (r, c - 1)]
    connectsTo x y = succ x == y

-- | Calculate the list of paths between every trailhead-summit pair
getTrails :: Graph -> (Vertex -> Char) -> [[Path]]
getTrails graph nodeFromVertex = connections graph <$> trailheads <*> summits
  where
    trailheads = filter ((== '0') . nodeFromVertex) $ G.vertices graph
    summits = filter ((== '9') . nodeFromVertex) $ G.vertices graph

-- Utility functions

-- | Convert a 2D nested list into a 1D indexed list
index2 :: [[a]] -> [(Pos, a)]
index2 contents = [((r, c), x) | (r, xs) <- zip [0 ..] contents, (c, x) <- zip [0 ..] xs]

-- | Find all paths between a given pair of vertices (hangs on cycles)
connections :: Graph -> Vertex -> Vertex -> [Path]
connections graph start end
    | start == end = [[]]
    | otherwise = [(start, next) : fromNext | next <- graph ! start, fromNext <- connections graph next end]
