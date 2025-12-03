module Day03 (day03) where

import Data.Char (digitToInt)
import ListUtils (dropEnd, dropUntil, maximumMaybe)

day03 :: String -> IO ()
day03 contents = do
    let banks = map (map digitToInt) $ lines contents
    print $ sum $ map (combine . maximize 2) $ banks
    print $ sum $ map (combine . maximize 12) $ banks

maximize :: Int -> [Int] -> [Int]
maximize 0 _ = []
maximize n xs = case maximumMaybe (dropEnd (n - 1) xs) of
    Nothing -> error "maximize: trying to turn on more batteries than we have"
    Just x -> x : maximize (n - 1) (dropUntil (== x) xs)

combine :: [Int] -> Int
combine = foldl (\b a -> b * 10 + a) 0
