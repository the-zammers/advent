module Day21 (day21) where

import Control.Arrow ((&&&))
import Data.Foldable (foldl')
import qualified Data.Map as M

type NumericKeypad = Char
type DirectionalKeypad = Char
type Dict = M.Map (Integer, [Char]) Integer

getPosNumeric :: NumericKeypad -> (Int, Int)
getPosNumeric (c) = case c of '7' -> (0, 0); '8' -> (0, 1); '9' -> (0, 2); '4' -> (1, 0); '5' -> (1, 1); '6' -> (1, 2); '1' -> (2, 0); '2' -> (2, 1); '3' -> (2, 2); '0' -> (3, 1); 'A' -> (3, 2); _ -> error "unknown numeric key!"

getPosDirectional :: DirectionalKeypad -> (Int, Int)
getPosDirectional (c) = case c of '^' -> (0, 1); 'A' -> (0, 2); '<' -> (1, 0); 'v' -> (1, 1); '>' -> (1, 2); _ -> error "unknown directional key"

day21 :: String -> IO ()
day21 contents = do
    print $ sum $ map (uncurry (*) . ((solve 25) &&& (read . init))) $ lines contents
    print $ sum $ map (uncurry (*) . ((solve 2) &&& (read . init))) $ lines contents

solve :: Integer -> [Char] -> Integer
solve n digits = snd . dirToDir M.empty n $ numToDir digits

numToDir :: [Char] -> [Char]
numToDir x = snd $ foldl' numericToDirectional ('A', []) x
  where
    numericToDirectional (recent, acc) digit = (digit, acc ++ path ++ "A")
      where
        path = getPath True (getPosNumeric recent) (getPosNumeric digit)

dirToDir :: Dict -> Integer -> [Char] -> (Dict, Integer)
dirToDir dict n string
    | M.member (n, string) dict = (dict, dict M.! (n, string))
    | n == 0 = (dict, fromIntegral $ length string)
    | otherwise = let (dict', val) = (foldl' inner (dict, 0) $ go 'A' string) in (M.insert (n, string) val dict', val)
  where
    inner (dict', acc) word = fmap (+ acc) $ dirToDir dict' (n - 1) word
    go _from [] = []
    go from (to : rest) = (path ++ "A") : go to rest
      where
        path = getPath False (getPosDirectional from) (getPosDirectional to)

getPath :: Bool -> (Int, Int) -> (Int, Int) -> [Char]
getPath isNumeric (r1, c1) (r2, c2)
    | isNumeric && c1 == 0 && r2 == 3 = horz ++ vert -- numeric left to bottom
    | isNumeric && r1 == 3 && c2 == 0 = vert ++ horz -- numeric bottom to left
    | not isNumeric && c1 == 0 = horz ++ vert -- directional < to anything
    | not isNumeric && c2 == 0 = vert ++ horz -- directional anything to <
    | otherwise = case compare c1 c2 of
        EQ -> vert
        LT -> vert ++ horz
        GT -> horz ++ vert
  where
    vert = if r2 > r1 then replicate (r2 - r1) 'v' else replicate (r1 - r2) '^'
    horz = if c2 > c1 then replicate (c2 - c1) '>' else replicate (c1 - c2) '<'
