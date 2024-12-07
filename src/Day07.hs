module Day07 (day07) where

import Control.Monad (replicateM)
import Data.Foldable (foldl')
import Prelude hiding ((||))

day07 :: Maybe String -> IO ()
day07 Nothing = error "input required"
day07 (Just contents) = do
    let processed = process <$> lines contents
    print $ sum [goal | (goal, xs) <- processed, goal `elem` solve partA xs]
    print $ sum [goal | (goal, xs) <- processed, goal `elem` solve partB xs]

process :: String -> (Integer, [Integer])
process s = (read goal, read <$> words items)
  where
    (goal, items) = drop 1 <$> break (== ':') s

solve :: [Integer -> Integer -> Integer] -> [Integer] -> [Integer]
solve _ [] = error "no calibration values provided!"
solve ops (x : xs) = (foldl' (flip id) x . zipWith (\val op -> flip op val) xs) <$> replicateM (length xs) ops

partA, partB :: [Integer -> Integer -> Integer]
partA = [(+), (*)]
partB = [(+), (*), (||)]
  where
    a || b = a * 10 ^ (succ $ floor @Double @Integer $ logBase 10 $ fromInteger b) + b
