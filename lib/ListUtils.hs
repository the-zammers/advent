{-# LANGUAGE ParallelListComp #-}

module ListUtils
    ( index2
    , index2With
    , (!??)
    , search
    , pairs
    , getBounds
    , allEqual
    , splitOn
    , splitAtFirst
    , chunksOf
    , chunksOfRoundUp
    , chunksOfNonEmpty
    , chunksOfNonEmpty'
    , minimumOn
    , maximumOn
    , holes
    , minimumMaybe
    , maximumMaybe
    , takeEnd
    , dropEnd
    , takeUntil
    , dropUntil
    , groupAllWith2
    , viaNonEmpty
    ) where

import Data.Bifunctor (bimap)
import Data.List
import Data.Maybe (listToMaybe)
import Positive (Positive, splitAtNonEmpty)

import Data.List.NonEmpty qualified as NE

-- | Convert a 2D nested list into a 1D indexed (ascending) list
index2 :: (Integral i) => [[a]] -> [((i, i), a)]
index2 contents = [((r, c), x) | (r, xs) <- zip [0 ..] contents, (c, x) <- zip [0 ..] xs]

index2With :: (Integral i) => (i -> i -> b) -> [[a]] -> [(b, a)]
index2With f contents = [(f r c, x) | (r, xs) <- zip [0 ..] contents, (c, x) <- zip [0 ..] xs]

-- | Assuming a square grid, calculate the bounds of a 2D nested list
getBounds :: (Num n) => [[a]] -> ((n, n), (n, n))
getBounds grid = ((0, 0), (genericLength grid - 1, maybe 0 genericLength (listToMaybe grid) - 1))

-- | Like Data.List's find, but for 2D nested lists
search :: (Integral i) => (a -> Bool) -> [[a]] -> [((i, i), a)]
search p = filter (p . snd) . index2

-- | Get all unique pairs of a list
pairs :: [a] -> [(a, a)]
pairs xs = [(x, y) | (x : ys) <- tails xs, y <- ys]

-- | Safely index into a 2D nested list
(!??) :: (Integral i) => [[a]] -> (i, i) -> Maybe a
x !?? (r, c) = (!? (fromIntegral c)) =<< (!? (fromIntegral r)) x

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
splitAtFirst _ [] = ([], [])
splitAtFirst c (x : xs')
    | c == x = ([], xs')
    | otherwise = let (ys, zs) = splitAtFirst c xs' in (x : ys, zs)

-- | Like the split library's chunksOf function, but working naively on lists
chunksOf :: Int -> [a] -> [[a]]
chunksOf i xs = unfoldr go xs
  where
    go [] = Nothing
    go rest = Just $ splitAt i rest

chunksOfRoundUp :: a -> Int -> [a] -> [[a]]
chunksOfRoundUp z i xs = unfoldr go xs
  where
    go [] = Nothing
    go rest = case splitAt i rest of
        (ls, []) -> Just (take i $ ls ++ repeat z, [])
        (ls, rs) -> Just (ls, rs)

chunksOfNonEmpty :: Positive -> [a] -> [NE.NonEmpty a]
chunksOfNonEmpty i = unfoldr go
  where
    go [] = Nothing
    go (x : xs) = Just $ splitAtNonEmpty i (x NE.:| xs)

chunksOfNonEmpty' :: Positive -> NE.NonEmpty a -> NE.NonEmpty (NE.NonEmpty a)
chunksOfNonEmpty' i xs =
    let (a, b) = splitAtNonEmpty i xs
     in a NE.:| chunksOfNonEmpty i b

-- | Get minimum/maximum of a list using a custom predicate, but only evaluating the predicate once per item
minimumOn, maximumOn :: (Foldable f, Functor f, Ord b) => (a -> b) -> f a -> a
minimumOn f = fst . foldr1 (\x v -> minOn snd x v) . fmap (\x -> (x, f x))
  where
    minOn p x y = if p x < p y then x else y
maximumOn f = fst . foldr1 (\x v -> maxOn snd x v) . fmap (\x -> (x, f x))
  where
    maxOn p x y = if p x > p y then x else y

-- | Get the minimum/maximum of a list safely (returning Nothing if the list is empty)
minimumMaybe, maximumMaybe :: (Foldable t, Ord a) => t a -> Maybe a
minimumMaybe x = if null x then Nothing else Just (minimum x)
maximumMaybe x = if null x then Nothing else Just (maximum x)

-- | Like take and drop, but from the back of the list rather than the front
takeEnd, dropEnd :: Int -> [a] -> [a]
takeEnd i xs = foldl' (\b _ -> drop 1 b) xs (drop i xs)
dropEnd i xs = zipWith const xs (drop i xs)

-- | Like takeWhile and dropWhile, but also taking/dropping the matched value
takeUntil, dropUntil :: (a -> Bool) -> [a] -> [a]
takeUntil _ [] = []
takeUntil p (x : xs)
    | p x = x : []
    | otherwise = x : takeUntil p xs
dropUntil _ [] = []
dropUntil p (x : xs)
    | p x = xs
    | otherwise = dropUntil p xs

groupAllWith2 :: (Ord b) => (a -> (b, c)) -> [a] -> [(b, NE.NonEmpty c)]
groupAllWith2 proj = fmap (bimap NE.head id . NE.unzip) . NE.groupAllWith fst . fmap proj

viaNonEmpty :: (NE.NonEmpty a -> b) -> ([a] -> Maybe b)
viaNonEmpty f = fmap f . NE.nonEmpty
