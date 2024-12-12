module Day12 (day12) where

import qualified Data.Array.IArray as A
import Data.Foldable (toList)
import qualified Data.Graph as G
import Data.List
import Data.Maybe
import Utils (cyclicPred, cyclicSucc, getBounds)

type Pos = (Int, Int)
data Direction = North | East | South | West
    deriving (Eq, Ord, Show, Enum, Bounded)

day12 :: String -> IO ()
day12 contents = do
    let array = A.listArray (getBounds (lines contents)) $ concat $ lines contents
    let (graph, nodeFromVertex, vertexFromKey) = G.graphFromEdges $ getEdges $ array
    let regions = map toList $ G.scc graph

    let areas = map length regions
    let perimeters = map (getPerim nodeFromVertex) regions
    -- mapM_ print regions
    print $ sum $ zipWith (*) areas perimeters

    -- mapM_ (print . nodeFromVertex) $ G.vertices graph
    -- let sides = map (getSides nodeFromVertex vertexFromKey . getMissingDirections nodeFromVertex) regions
    -- mapM_ print $ sides
    print "Part 2 as yet incomplete"

getEdges :: A.Array Pos Char -> [((Char, [Direction]), Pos, [Pos])]
getEdges nodes = [((variety, snd (neighbors pos variety)), pos, fst (neighbors pos variety)) | (pos, variety) <- A.assocs nodes]
  where
    neighbors pos variety = unzip [(pos', dir) | (pos', dir) <- adjacents pos, nodes A.!? pos' == Just variety]
      where
        adjacents (r, c) = [((r - 1, c), North), ((r + 1, c), South), ((r, c + 1), East), ((r, c - 1), West)]

getPerim :: (G.Vertex -> ((Char, [Direction]), Pos, [Pos])) -> [G.Vertex] -> Int
getPerim nodeFromVertex vs = sum $ map countExternalSides vs
  where
    countExternalSides v = 4 - length matchingNeighbors
      where
        (_, _, matchingNeighbors) = nodeFromVertex v

{-
getMissingDirections nodeFromVertex vs = zip missingDirections nodes
  where
    (keys, nodes, neighbors) = unzip3 $ map nodeFromVertex vs
    (variety, directions) = unzip keys
    missingDirections = map ([North, South, East, West] \\) directions

-- getSides :: [([Direction], Pos)] -> [Int]
getSides _ _ [x@([North, South, East, West], _)] = (x, [4])
getSides nodeFromVertex vertexFromKey plots = (first, startval : next False first startdir)
  where
    first = fromJust $ find (not . null . fst) plots
    (startval, startdir) = leastclockwisest $ fst first
    next True this currdir
        | this == first = []
    next b this currdir
        | length (fst this) == 1 && head (fst this) == currdir = 0 : next True (advance currdir this) currdir
        | length (fst this) == 3 = 2 : next True (advance (back currdir) this) (back currdir)
        | length (fst this) == 2 && currdir `elem` fst this && rot currdir `elem` fst this = 1 : next True (advance (rot currdir) this) (rot currdir)
        | length (fst this) == 2 && currdir `elem` fst this && back currdir `elem` fst this = 0 : next True (advance currdir this) currdir
        | length (fst this) == 2 && rot currdir `elem` fst this && back currdir `elem` fst this = 1 : next True (advance (rot' currdir) this) (rot' currdir)
        | length (fst this) == 1 || length (fst this) == 0 = 1 : next True (advance (rot' currdir) this) (rot' currdir)
        | otherwise = error $ show (b, this, currdir)
    rot = cyclicSucc
    rot' = cyclicPred
    back = rot . rot
    advance dir this = ([North, South, East, West] \\ dirs, pos)
      where
        ((_, dirs), _, _) = nodeFromVertex $ fromJust $ vertexFromKey pos
        pos = get (rot dir) this
        get North (dirs, (r, c)) = (r - 1, c)
        get South (dirs, (r, c)) = (r + 1, c)
        get East (dirs, (r, c)) = (r, c - 1)
        get West (dirs, (r, c)) = (r, c + 1)
    leastclockwisest [x] = (0, x)
    leastclockwisest [x, y] = if x == back y then (0, x) else if x == cyclicSucc y then (1, y) else (1, x)
    leastclockwisest [x, y, z] = (3, cyclicSucc $ head $ ([North, South, East, West] \\ [x, y, z]))
-}
