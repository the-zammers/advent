module Day07 (day07) where

import Data.Bifunctor (bimap)
import qualified Data.IntMap as M
import Data.List (mapAccumL, uncons)
import Data.Maybe (fromJust)

-- notes: never ^^, S is in first row

day07 :: String -> IO ()
day07 contents = do
    let (startpos, allSplitters) = bimap (length . takeWhile (/= 'S')) (map (filterIndices (== '^'))) $ fromJust $ uncons $ lines contents
    let (ns, splits) = mapAccumL (flip iter) (M.singleton startpos 1) allSplitters
    print $ sum splits
    print $ sum ns

iter :: [Int] -> M.IntMap Integer -> (M.IntMap Integer, Integer)
iter splitters = M.foldrWithKey eachBeam (M.empty, 0)
  where
    eachBeam n ct
        | n `elemAsc` splitters = bimap (inc (n - 1) ct . inc (n + 1) ct) succ
        | otherwise = bimap (inc n ct) id
    inc n ct = M.insertWith (+) n ct

filterIndices :: (a -> Bool) -> [a] -> [Int]
filterIndices p = map fst . filter (p . snd) . zip [0 ..]

elemAsc :: (Ord a) => a -> [a] -> Bool
elemAsc n (x : xs) = case compare n x of LT -> False; EQ -> True; GT -> elemAsc n xs
elemAsc _ [] = False
