module Day04 (day04) where

import Data.Bifunctor (first)
import Data.List (inits, intersect)
import Data.List.Split (splitOneOf)

type Card = ([Int], [Int])

day04 :: String -> IO ()
day04 input = do
    let contents = lines input
    let formatted = map format contents
    print $ solveA formatted
    print $ solveB formatted
    print $ map (solveA) $ inits formatted

format :: String -> (Card, Int)
format x = ((card !! 0, card !! 1), 1)
  where
    card = map (map read . words) $ drop 1 $ splitOneOf ":|" x

solveA :: [(Card, Int)] -> Int
solveA = sum . map (points . matches . fst)
  where
    points n = if n > 0 then 2 ^ (n - 1) else 0

solveB :: [(Card, Int)] -> Int
solveB [] = 0
solveB x = snd (head x) + solveB (updateRest x)

updateRest :: [(Card, Int)] -> [(Card, Int)]
updateRest [] = [] -- for completness' sake
updateRest y@((x, c) : _) = uncurry (++) $ first (map (fmap (c +))) $ splitAt (matches x) (tail y)

matches :: Card -> Int
matches = length . uncurry intersect
