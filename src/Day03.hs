module Day03 (day03) where

import Data.List (intercalate)
import System.Process (readCreateProcess, shell)

day03 :: Maybe String -> IO ()
day03 Nothing = error "input required"
day03 (Just contents) = do
    putStr =<< solve partA contents
    putStr =<< solve partB contents

solve :: [String] -> String -> IO String
solve = readCreateProcess . shell . intercalate "|"

partA, partB :: [String]
partA =
    [ "grep -oE 'mul\\([0-9]+,[0-9]+\\)'"
    , "gawk 'match($0, /mul\\(([0-9]+),([0-9]+)\\)/, ary) {s += ary[1] * ary[2]} END {print s}'"
    ]
partB =
    [ "grep -oE 'mul\\([0-9]+,[0-9]+\\)|do\\(\\)|don'\\''t\\(\\)'"
    , "gawk 'match($0, /mul\\(([0-9]+),([0-9]+)\\)/, a) && !disabled {s += a[1] * a[2]} /do\\(/ {disabled = 0} /don/ {disabled = 1} END {print s}'"
    ]
