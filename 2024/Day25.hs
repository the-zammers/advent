module Day25 (day25) where

import Data.List (transpose)
import ListUtils (splitOn)

type Schematic = (Bool, [Int])

day25 :: String -> IO ()
day25 = print . countMatches . map getSchematic . splitOn (== "") . lines

getSchematic :: [[Char]] -> Schematic
getSchematic schem = (isLock, pinLengths)
  where
    isLock = schem !! 0 !! 0 == '#'
    pinLengths = map (pred . length . filter (== '#')) $ transpose schem

countMatches :: [Schematic] -> Int
countMatches list = length $ filter (uncurry isValid) $ pairs
  where
    pairs = [(lock, key) | (True, lock) <- list, (False, key) <- list]
    isValid lockPins keyPins = all (<= 5) $ zipWith (+) lockPins keyPins
