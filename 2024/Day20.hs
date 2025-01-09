{-# LANGUAGE BangPatterns #-}

module Day20 (day20) where

import Data.List (find)
import Data.Maybe (listToMaybe)
import ListUtils (search, (!??))

type Pos = (Integer, Integer)

day20 :: String -> IO ()
day20 contents = do
    let cheatDists = process $ lines contents
    print $ length $ filter (== 2) $ cheatDists
    print $ length $ filter (<= 20) $ cheatDists

process :: [[Char]] -> [Integer]
process grid = concat $ go [] $ maybe (error "no start found") (\(pos, _) -> (pos, 0)) $ listToMaybe $ search ((== 'S')) grid
  where
    go acc pd@(pos, i) = dists : maybe [] (go (pd : acc)) pd'
      where
        dists = [taxicabDist pt pos | (pt, d) <- acc, i - d - taxicabDist pos pt >= 100]
        pd' = (\pos' -> (pos', i + 1)) <$> find (\pos' -> notLastSeen pos' && notAWall pos') (neighbors pos)
        notLastSeen pos' = (fst <$> listToMaybe acc) /= Just pos'
        notAWall pos' = maybe False (/= '#') (grid !?? pos')

taxicabDist :: Pos -> Pos -> Integer
taxicabDist (r1, c1) (r2, c2) = abs (r2 - r1) + abs (c2 - c1)

neighbors :: Pos -> [Pos]
neighbors (r, c) = [(r - 1, c), (r + 1, c), (r, c - 1), (r, c + 1)]
