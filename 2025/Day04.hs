module Day04 (day04) where

import qualified Data.Array.IArray as A
import Data.Ix (Ix)
import ListUtils (getBounds)
import Utils (untilStable)

type Diagram = A.Array (Int, Int) Cell

data Cell = Roll | Empty deriving (Eq, Show)

day04 :: String -> IO ()
day04 contents = do
    let grid = map (map (\case '@' -> Roll; _ -> Empty)) $ lines contents
    let arr = A.listArray (getBounds grid) $ concat grid
    print $ length $ arrayMismatch arr (removeRolls arr)
    print $ length $ arrayMismatch arr (untilStable removeRolls arr)

removeRolls :: Diagram -> Diagram
removeRolls arr = arr A.// [(i, Empty) | (i, Roll) <- A.assocs arr, neighborRolls arr i < 4]

neighborRolls :: Diagram -> (Int, Int) -> Int
neighborRolls arr (r, c) = length $ filter (\i -> arr A.!? i == Just Roll) adjs
  where
    adjs = [(r - 1, c - 1), (r - 1, c), (r - 1, c + 1), (r, c - 1), (r, c + 1), (r + 1, c - 1), (r + 1, c), (r + 1, c + 1)]

arrayMismatch :: (Eq e, Ix i) => A.Array i e -> A.Array i e -> [i]
arrayMismatch arrA arrB
    | A.bounds arrA == A.bounds arrB = [i | (i, a) <- A.assocs arrA, arrB A.! i /= a]
    | otherwise = error "arrayMismatch: arrA and arrB have different shapes"
