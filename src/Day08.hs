module Day08 (day08) where

import Data.Char (isAlphaNum)
import Data.Function (on)
import Data.Ix (inRange)
import Data.List (groupBy, nub, sortOn)
import Utils (getBounds, pairs, search)

day08 :: Maybe String -> IO ()
day08 Nothing = error "input required"
day08 (Just contents) = do
    let (bounds, nodes) = process $ lines contents
    print $ solve partA bounds nodes
    print $ solve partB bounds nodes

process :: [[Char]] -> (((Int, Int), (Int, Int)), [[(Int, Int)]])
process grid = (bounds, categories)
  where
    bounds = getBounds grid
    categories = map (map fst) $ groupBy ((==) `on` snd) $ sortOn snd $ search isAlphaNum grid

solve :: [Int] -> ((Int, Int), (Int, Int)) -> [[(Int, Int)]] -> Int
solve placer bounds nodes = length $ nub $ filter (inRange bounds) $ concatMap getAntinodes nodes
  where
    getAntinodes list = [(r1 + k * (r2 - r1), c1 + k * (c2 - c1)) | ((r1, c1), (r2, c2)) <- pairs list, k <- placer]

partA, partB :: [Int]
partA = [-1, 2]
partB = [-50 .. 50]
