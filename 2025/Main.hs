module Main (main) where

import Data.Maybe (fromMaybe, listToMaybe)
import Day01 (day01)
import Day02 (day02)
import Day03 (day03)
import Day04 (day04)
import Day05 (day05)
import Day06 (day06)
import Day07 (day07)
import Day08 (day08)
import Day09 (day09)
import Day10 (day10)
import Day11 (day11)
import Day12 (day12)
import System.Environment (getArgs)

main :: IO ()
main = mapM_ run =<< getArgs

run :: String -> IO ()
run s = do
    let day = fromMaybe (error $ "invalid day: " ++ s) $ listToMaybe $ fst <$> reads @Integer s
    let path = "data/2025/day" ++ (if day < 10 then ('0' :) else id) s ++ ".txt"
    putStrLn $ "Day " ++ show day ++ " (" ++ path ++ "):"
    contents <- readFile path
    getDay day contents
    putStrLn ""

getDay :: Integer -> (String -> IO ())
getDay = \case
    01 -> day01
    02 -> day02
    03 -> day03
    04 -> day04
    05 -> day05
    06 -> day06
    07 -> day07
    08 -> day08
    09 -> day09
    10 -> day10
    11 -> day11
    12 -> day12
    _ -> const (putStrLn "Not an enabled day")
