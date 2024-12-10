module Day10 (day10) where

import Data.Array
import Data.Foldable
import Data.Graph
import Data.List
import Data.Maybe

type Pos = (Int, Int)

first (x, _, _) = x

day10 :: Maybe String -> IO ()
day10 Nothing = error "input required"
day10 (Just contents) = do
    let processed = getEdges $ getIndices $ lines contents
    mapM print processed
    let (partA, nodeFromVertex, vertexFromKey) = graphFromEdges $ processed
    let partA' = getTrails partA nodeFromVertex
    print $ sum partA'

    let partB = getPaths partA nodeFromVertex
    print $ sum partB

getIndices contents = [((r, c), x) | (r, xs) <- zip [0 ..] contents, (c, x) <- zip [0 ..] xs]

getEdges nodes = [(nodeA, nodeA, filter (\x -> nodeA `connectsTo` x && x /= nodeA) nodes) | nodeA <- nodes]
  where
    connectsTo ((r1, c1), x1) ((r2, c2), x2) = ((abs (r1 - r2) == 1 && c1 == c2) || (r1 == r2 && abs (c1 - c2) == 1)) && succ x1 == x2
    xor a b = not (a && b) && (a || b)

getTrails graph nodeFromVertex = map (\vertex -> if snd (first $ nodeFromVertex vertex) == '0' then (length $ filter ((== '9') . snd . first . nodeFromVertex) $ reachable graph vertex) else -1) $ filter ((== '0') . snd . first . nodeFromVertex) $ indices graph

getPaths graph nodeFromVertex = [sum [length (connect start end graph) | end <- filter ((== '9') . snd . first . nodeFromVertex) (indices graph)] | start <- filter ((== '0') . snd . first . nodeFromVertex) (indices graph)]

connect x y g
    | x == y = [[]]
    | otherwise = [(x, t) : path | t <- g ! x, path <- connect t y g]
