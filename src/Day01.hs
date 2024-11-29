module Day01 (day01) where

import Data.Char (isDigit, digitToInt)
import Data.List (isPrefixOf)
import Data.Maybe (listToMaybe)

day01 :: Maybe String -> IO ()
day01 Nothing = error "input required"
day01 (Just contents) = do
    print $ solve partA contents
    print $ solve partB contents

solve :: ([Char] -> [Integer]) -> String -> Integer
solve f = sum . map ((\x -> 10 * head x + last x) . f) . lines

partA, partB :: [Char] -> [Integer]
partA = map digitToInteger . filter isDigit
partB [] = []
partB (x:xs) = maybe (if isDigit x then (digitToInteger x :) else id) (:) digitAtFront $ partB xs
  where
    digitAtFront = listToMaybe [i | (y,i) <- digits, y `isPrefixOf` (x:xs)]
    digits = zip ["one", "two", "three", "four", "five", "six", "seven", "eight", "nine"] [1..]

digitToInteger :: Char -> Integer
digitToInteger = toInteger . digitToInt
