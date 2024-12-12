module Day01 where

import Data.Char (intToDigit, isDigit)
import Data.List (findIndex, isPrefixOf)
import Paths_advent (getDataFileName)

day01 :: IO ()
day01 = do
    inputLines <- lines <$> (getDataFileName "day01.txt" >>= readFile)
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
