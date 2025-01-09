module Day23 (day23) where

import Data.Function
import Data.List
import qualified Data.Map as M
import qualified Data.Set as S
import ListUtils (splitAtFirst)

day23 :: String -> IO ()
day23 contents = do
    let graph = getAdjs contents
    print $ S.size $ S.filter (any $ (== 't') . head) $ threeCycles graph
    putStrLn $ intercalate "," $ sort $ largestClique graph

getAdjs :: String -> M.Map String [String]
getAdjs x = foldr (\(l, r) -> M.insertWith (++) l [r] . M.insertWith (++) r [l]) M.empty $ map (splitAtFirst '-') $ lines x

threeCycles :: (Ord a) => M.Map a [a] -> S.Set (S.Set a)
threeCycles arr = S.fromList [S.fromList [u, v, w] | u <- M.keys arr, v <- arr M.! u, w <- (intersect `on` (arr M.!)) u v]

largestClique :: (Ord a) => M.Map a [a] -> [a]
largestClique arr = maximumBy (compare `on` length) $ bronKerbosch (arr M.!) [] (M.keys arr) []

bronKerbosch :: (Eq a) => (a -> [a]) -> [a] -> [a] -> [a] -> [[a]]
bronKerbosch getNeighbors r p x
    | null p && null x = [r]
    | otherwise = go p x
  where
    go [] _ = []
    go p'@(v : p'') x' = bronKerbosch getNeighbors (v : r) (intersect p' $ getNeighbors v) (intersect x' $ getNeighbors v) ++ go p'' (v : x')
