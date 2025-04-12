module Main (main) where

import Control.Monad ((<=<))
import qualified Data.ByteString.Lazy as BS
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.IO as TL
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
import System.Environment (getArgs)

main :: IO ()
main = mapM_ run =<< getArgs

class Readable a where readFile' :: FilePath -> IO a
instance Readable String where readFile' = readFile
instance Readable BS.ByteString where readFile' = fmap BS.init . BS.readFile
instance Readable T.Text where readFile' = T.readFile
instance Readable TL.Text where readFile' = TL.readFile

run :: String -> IO ()
run s = do
    let day = fromMaybe (error $ "invalid day: " ++ s) $ listToMaybe $ fst <$> reads @Integer s
    let path = "data/i18n/day" ++ (if day < 10 then ('0' :) else id) s ++ ".txt"
    putStrLn $ "Day " ++ show day ++ " (" ++ path ++ "):"
    getDay day path
    putStrLn ""

getDay :: Integer -> FilePath -> IO ()
getDay = \case
    01 -> day01 <=< readFile'
    02 -> day02 <=< readFile'
    03 -> day03 <=< readFile'
    04 -> day04 <=< readFile'
    05 -> day05 <=< readFile'
    06 -> day06 <=< readFile'
    07 -> day07 <=< readFile'
    08 -> day08 <=< readFile'
    09 -> day09 <=< readFile'
    10 -> day10 <=< readFile'
    11 -> day11 <=< readFile'
    12 -> day12 <=< readFile'
    13 -> day13 <=< readFile'
    14 -> day14 <=< readFile'
    15 -> day15 <=< readFile'
    16 -> day16 <=< readFile'
    17 -> day17 <=< readFile'
    18 -> day18 <=< readFile'
    19 -> day19 <=< readFile'
    20 -> day20 <=< readFile'
    _ -> const $ putStrLn "Not an enabled day"
