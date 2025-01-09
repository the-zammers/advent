module Day01 (day01) where

import Data.Char (intToDigit, isDigit)
import Data.List (findIndex, isPrefixOf)

day01 :: String -> IO ()
day01 input = do
    let inputLines = lines input
    print $ sum $ map (solve . cleanA) $ inputLines
    print $ sum $ map (solve . cleanB) $ inputLines

solve :: [Char] -> Int
solve x = read [head x, last x]

cleanA :: [Char] -> [Char]
cleanA = filter isDigit

cleanB :: [Char] -> [Char]
cleanB = filter isDigit . go
  where
    go [] = []
    go x = maybe (head x) intToDigit (findIndex (flip isPrefixOf x) digits) : cleanB (tail x)

digits :: [String]
digits = [".", "one", "two", "three", "four", "five", "six", "seven", "eight", "nine"]
