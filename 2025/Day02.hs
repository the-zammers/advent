module Day02 (day02) where

import Data.Ix (inRange)
import Data.List (nub)
import ListUtils (splitAtFirst, splitOn)

day02 :: String -> IO ()
day02 contents = do
    let ids = map (splitAtFirst '-') $ splitOn (== ',') $ takeWhile (/= '\n') $ contents
    print $ sum $ concatMap (findInvalids partA) ids
    print $ sum $ concatMap (findInvalids partB) ids

partA, partB :: Int -> [Int]
partA n
    | n `mod` 2 == 0 && n `div` 2 > 0 = [n `div` 2]
    | otherwise = []
partB n = filter (\x -> n `mod` x == 0) [1 .. n - 1]

findInvalids :: (Int -> [Int]) -> (String, String) -> [Integer]
findInvalids getBlocklens = concatMap (\(len, bounds) -> findInvalidsInRange (len, getBlocklens len) bounds) . breakRange

breakRange :: (String, String) -> [(Int, (Integer, Integer))]
breakRange (a, b) = go (read a, length a)
  where
    go (n, len) = case compare len (length b) of
        LT -> (len, (n, 10 ^ len - 1)) : go (10 ^ len, len + 1)
        EQ -> (len, (n, read b)) : []
        GT -> []

-- promise that start and end are of length len
findInvalidsInRange :: (Int, [Int]) -> (Integer, Integer) -> [Integer]
findInvalidsInRange (len, blocklens) (start, end) = nub $ filter (inRange (start, end)) $ concatMap invalidsOfSize $ blocklens
  where
    invalidsOfSize n = map (replicateInt n) [start `div` (10 ^ (len - n)) .. end `div` (10 ^ (len - n))]
    replicateInt :: Int -> Integer -> Integer
    replicateInt blocklen x = x * (1 - 10 ^ len) `div` (1 - 10 ^ blocklen)
