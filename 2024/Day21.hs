module Day21 (day21) where

import Data.Foldable
import qualified Data.Map as M
import Data.Semigroup

type NumericKeypad = Char
type DirectionalKeypad = Char

getPosNumeric :: NumericKeypad -> (Int, Int)
getPosNumeric (c) = case c of '7' -> (0, 0); '8' -> (0, 1); '9' -> (0, 2); '4' -> (1, 0); '5' -> (1, 1); '6' -> (1, 2); '1' -> (2, 0); '2' -> (2, 1); '3' -> (2, 2); '0' -> (3, 1); 'A' -> (3, 2)

getPosDirectional :: DirectionalKeypad -> (Int, Int)
getPosDirectional (c) = case c of '^' -> (0, 1); 'A' -> (0, 2); '<' -> (1, 0); 'v' -> (1, 1); '>' -> (1, 2)

day21 :: String -> IO ()
day21 contents = do
    -- mapM_ (print . solve) $ lines contents
    print $ sum $ map (\line -> length (solve line) * read (init line)) $ lines contents

solve :: [Char] -> [Char]
solve digits = snd . dirToDirFive M.empty 3 $ numToDir digits

numToDir :: [Char] -> [Char]
numToDir x = snd $ foldl' numericToDirectional ('A', []) x
  where
    numericToDirectional (recent, acc) digit = (digit, acc ++ steps ++ "A")
      where
        steps = getPath True (getPosNumeric recent) (getPosNumeric digit)

type Dict = M.Map (Integer, [Char]) [Char]

{-
dirToDir :: Dict -> (Integer, [Char]) -> (Dict, [Char])
dirToDir dict k@(n, key)
    | n == 0 = (dict, key)
    | M.member k dict = (dict, dict M.! k)
    | otherwise = let (_, val, dict') = foldl' inner ('A', [], dict) key in (M.insert k val dict', val)
  where
    gpd = getPosDirectional
    inner (rec, acc, dict') dir = let (dict'', next) = (dirToDir dict' (n - 1, path ++ "A")) in (dir, acc ++ next, dict'')
      where
        path = getPath False (gpd rec) (gpd dir)
        -}
dirToDirFive dict n string
    | n == 0 = (dict, string)
    | M.member string dict = (dict, dict M.! string)
    | otherwise = let (dict', val) = (foldl' innerFive (dict, []) $ goFive 5 'A' string) in (M.insert string val dict', val)
  where
    innerFive (dict', acc) downfive = fmap (acc ++) $ dirToDirFive dict' (n - 1) downfive
    goFive 0 _ from = [from]
    goFive n _from [] = []
    goFive n from (to : rest) = goFive (n - 1) 'A' (path ++ "A") ++ goFive n to rest
      where
        path = getPath False (getPosDirectional from) (getPosDirectional to)

dirToDir dict n string
    | n == 0 = (dict, string)
    | M.member (n, string) dict = (dict, dict M.! (n, string))
    | otherwise = let (dict', val) = (foldl' inner (dict, []) $ go 'A' string) in (M.insert (n, string) val dict', val)
  where
    inner (dict', acc) word = fmap (acc ++) $ dirToDir dict' (n - 1) word
    go _from [] = []
    go from (to : rest) = (path ++ "A") : go to rest
      where
        path = getPath False (getPosDirectional from) (getPosDirectional to)

getPath :: Bool -> (Int, Int) -> (Int, Int) -> [Char]
getPath isNumeric (r1, c1) (r2, c2)
    | isNumeric && c1 == 0 && r2 == 3 = horz ++ vert -- numeric left to bottom
    | isNumeric && r1 == 3 && c2 == 0 = vert ++ horz -- numeric bottom to left
    | otherwise = case (compare r1 r2, compare c1 c2) of
        (EQ, EQ) -> []
        (EQ, _) -> horz
        (_, EQ) -> vert
        (GT, GT) -> horz ++ vert -- upleft
        (LT, GT) -> horz ++ vert -- downleft
        (GT, LT) -> vert ++ horz -- upright
        (LT, LT) -> vert ++ horz -- downright
  where
    vert = if r2 > r1 then replicate (r2 - r1) 'v' else replicate (r1 - r2) '^'
    horz = if c2 > c1 then replicate (c2 - c1) '>' else replicate (c1 - c2) '<'
