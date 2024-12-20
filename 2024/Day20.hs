{-# LANGUAGE BangPatterns #-}

module Day20 (day20) where

import Data.List (find, tails)
import Data.Maybe (listToMaybe)
import Utils (search, (!??))

type Pos = (Integer, Integer)

day20 :: String -> IO ()
day20 contents = do
    let mapped = process $ lines contents
    let cheatDists = [getDist pt1 pt2 | ((pt1, d1) : ys) <- tails mapped, (pt2, d2) <- ys, d2 - d1 - getDist pt1 pt2 >= 100]
    print $ length $ filter (== 2) $ cheatDists
    print $ length $ filter (<= 20) $ cheatDists

getDist :: Pos -> Pos -> Integer
getDist (r1, c1) (r2, c2) = abs (r2 - r1) + abs (c2 - c1)

process :: [[Char]] -> [(Pos, Integer)]
process grid = getPath grid start
  where
    start = maybe (error "no start found") fst $ listToMaybe $ search ((== 'S')) grid

getPath :: [[Char]] -> Pos -> [(Pos, Integer)]
getPath grid start = go start (start, 0)
  where
    go lastSeen pd@(pos, i) = pd : maybe [] (go pos) pd'
      where
        neighbors (r, c) = [(r - 1, c), (r + 1, c), (r, c - 1), (r, c + 1)]
        pd' = (\pos' -> (pos', i + 1)) <$> find (\pos' -> pos' /= lastSeen && maybe False (/= '#') (grid !?? pos')) (neighbors pos)
