module Day01 (day01) where

import Data.Bifunctor (bimap)
import Data.List (sort)

day01 :: Maybe String -> IO ()
day01 Nothing = error "input required"
day01 (Just contents) = do
    let (l, r) = unzip $ map (both (read @Integer) . break (== ' ')) $ lines contents
    print $ sum $ zipWith difference (sort l) (sort r)
    print $ sum $ map (\i -> i * count i r) l

both :: (a -> b) -> (a, a) -> (b, b)
both x = bimap x x

difference :: (Num a) => a -> a -> a
difference a b = abs $ a - b

count :: (Eq a) => a -> [a] -> Integer
count i = toInteger . length . filter (== i)
