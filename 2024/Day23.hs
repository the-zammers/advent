module Day23 (day23) where

import qualified Data.Array as A
import Data.Foldable as F
import Data.Function
import qualified Data.Graph as G
import Data.List
import qualified Data.Map as M
import qualified Data.Set as S
import Utils (splitAtFirst)

day23 :: String -> IO ()
day23 contents = do
    let (graph, nodeFromVertex, _vertexFromKey) = adjsToGraph $ getAdjs contents
    let getName = ((\(a, _, _) -> a) . nodeFromVertex)
    print $ S.size $ S.filter (any $ (== 't') . head . getName) $ threeCycles graph
    putStrLn $ intercalate "," $ sort $ map getName $ largestClique graph

getAdjs :: String -> M.Map String [String]
getAdjs x = foldr (\(l, r) arr -> M.insertWith (++) l [r] $ M.insertWith (++) r [l] $ arr) M.empty $ map (splitAtFirst '-') $ lines x

adjsToGraph :: M.Map String [String] -> (G.Graph, G.Vertex -> (String, String, [String]), String -> Maybe G.Vertex)
adjsToGraph = G.graphFromEdges . map (\(k, ks) -> (k, k, ks)) . M.toList

threeCycles :: G.Graph -> S.Set [G.Vertex]
threeCycles graph = S.fromList $ concatMap (uncurry inCycle) $ G.edges graph
  where
    inCycle u v = map (\w -> sort [u, v, w]) $ intersect (graph A.! u) (graph A.! v)

largestClique :: G.Graph -> [G.Vertex]
largestClique graph = maximumBy (compare `on` length) $ bronKerbosch graph [] (G.vertices graph) []

bronKerbosch :: G.Graph -> [G.Vertex] -> [G.Vertex] -> [G.Vertex] -> [[G.Vertex]]
bronKerbosch graph r p x
    | null p && null x = [r]
    | otherwise = go p x
  where
    go [] _ = []
    go p'@(v : p'') x' = bronKerbosch graph (v : r) (intersect p' $ graph A.! v) (intersect x' $ graph A.! v) ++ go p'' (v : x')
