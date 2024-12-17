{- FOURMOLU_DISABLE -}
module Utils
    ( index2, (!??), search
    , pairs
    , getBounds
    , allEqual
    , splitOn, splitAtFirst
    , minimumOn
    , cyclicSucc, cyclicPred
    , holes, holesSet
    , graphConnections
    ) where
{- FOURMOLU_ENABLE -}

import Data.Array ((!))
import Data.Bifunctor (second)
import qualified Data.Graph as G
import Data.List
import Data.Maybe (listToMaybe)
import qualified Data.Set as S

-- Utility functions on lists

-- | Convert a 2D nested list into a 1D indexed list
index2 :: [[a]] -> [((Int, Int), a)]
index2 contents = [((r, c), x) | (r, xs) <- zip [0 ..] contents, (c, x) <- zip [0 ..] xs]

-- | Assuming a square grid, calculates the bounds of a 2D nested list
getBounds :: (Num n) => [[a]] -> ((n, n), (n, n))
getBounds grid = ((0, 0), (genericLength grid - 1, maybe 0 genericLength (listToMaybe grid) - 1))

-- | Like Data.List's find, but for 2D nested lists
search :: (a -> Bool) -> [[a]] -> [((Int, Int), a)]
search p = filter (p . snd) . index2

-- | Get all unique pairs of a list
pairs :: [a] -> [(a, a)]
pairs xs = [(x, y) | (x : ys) <- tails xs, y <- ys]

-- | Safe indexing into a 2D nested list
(!??) :: [[a]] -> (Int, Int) -> Maybe a
x !?? (r, c) = (!? c) =<< (!? r) x

-- | Compute all the ways of removing a single element from a list
holes :: [a] -> [(a, [a])]
holes [] = []
holes (x : xs) = (x, xs) : (map . fmap) (x :) (holes xs)

-- | Check if every value in a list is equal
allEqual :: (Eq a) => [a] -> Bool
allEqual [] = True
allEqual (x : xs) = all (x ==) xs

-- | Like words, but with a generalized predicate
splitOn :: (a -> Bool) -> [a] -> [[a]]
splitOn p s = case dropWhile p s of
    [] -> []
    s' -> before : splitOn p after
      where
        (before, after) = break p s'

-- | Like break, but with the removal of the breaking value
splitAtFirst :: (Eq a) => a -> [a] -> ([a], [a])
splitAtFirst x = second (drop 1) . break (x ==)

-- | Gets minimum of a list using a custom predicate, but only evaluates the predicate once per item
minimumOn :: (Ord b) => (a -> b) -> [a] -> a
minimumOn f = go . fmap (\x -> (x, f x))
  where
    go [] = error "cannot get minimum value of an empty list"
    go (start : rest) = fst $ foldr (\x v -> lessOn x v) start rest
    g v [] = v
    g v (x : xs) = g (lessOn v x) xs
    lessOn (x, fx) (y, fy) = if fx < fy then (x, fx) else (y, fy)

-- Other

-- | succ modified to work on bounded enums to properly cycle
cyclicSucc :: (Eq a, Bounded a, Enum a) => a -> a
cyclicSucc x
    | x == maxBound = minBound
    | otherwise = succ x

-- | pred modified to work on bounded enums to properly cycle
cyclicPred :: (Eq a, Bounded a, Enum a) => a -> a
cyclicPred x
    | x == minBound = maxBound
    | otherwise = pred x

-- Containers

-- | Like holes, but for sets
holesSet :: (Ord a) => S.Set a -> [(a, S.Set a)]
holesSet set = case S.minView set of
    Nothing -> []
    Just (x, xs) -> (x, xs) : (fmap . second) (S.insert x) (holesSet xs)

-- | Find all paths between a given pair of graph vertices (hangs on cycles)
graphConnections :: G.Graph -> G.Vertex -> G.Vertex -> [[(G.Vertex, G.Vertex)]]
graphConnections graph start end
    | start == end = [[]]
    | otherwise = [(start, next) : fromNext | next <- graph ! start, fromNext <- graphConnections graph next end]
