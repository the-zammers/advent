{-# OPTIONS_GHC -Wno-unused-imports #-}

module Main (main) where

import Control.Exception (catchJust)
import Control.Monad (guard)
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
import Day13 (day13)
import Day14 (day14)
import Day15 (day15)
import Day16 (day16)
import Day17 (day17)
import Day18 (day18)
import Day19 (day19)
import Day20 (day20)
import Day21 (day21)
import Day22 (day22)
import Day23 (day23)
import Day24 (day24)
import Day25 (day25)
import System.Environment (getArgs)
import System.IO.Error (isDoesNotExistError)

main :: IO ()
main = mapM_ run =<< getArgs

run :: String -> IO ()
run s = do
    let day = fromMaybe (error $ "invalid day: " ++ s) $ listToMaybe $ fst <$> reads @Integer s
    let path = "data/day" ++ (if day < 10 then ('0' :) else id) s ++ ".txt"
    putStrLn $ "Day " ++ show day ++ " (" ++ path ++ "):"
    contents <- catchJust (guard . isDoesNotExistError) (Just <$> readFile path) (const $ pure Nothing)
    getDay day contents
    putStrLn ""

getDay :: Integer -> (Maybe String -> IO ())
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
    13 -> day13
    14 -> day14
    15 -> day15
    16 -> day16
    17 -> day17
    18 -> day18
    19 -> day19
    20 -> day20
    21 -> day21
    22 -> day22
    23 -> day23
    24 -> day24
    25 -> day25
    _ -> const (putStrLn "Not an enabled day")
