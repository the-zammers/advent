module Day01 (day01) where

import Common

import Data.List qualified as L (sortOn, take)
import Data.List.NonEmpty qualified as NE (groupAllWith, length)
import Parser qualified as P

day01' :: Solution
day01' = ParseArr parser >>> Fan solveA solveB >>> pipelinedShow
  where
    solveA, solveB :: [Natural] :~> Natural
    solveA = Arr $ product . L.take 3 . sortDescFrequency
    solveB = Arr $ product . L.take 3 . sortAscFrequency

day01 :: String -> IO ()
day01 = typicalMain day01'

parser :: P.Parser Maybe [Natural]
parser = P.eachLine P.nat

-- Ord isn't technically necessary (we actually just need Eq), but it makes it way easier to bucket the list
sortAscFrequency, sortDescFrequency :: forall a. (Ord a) => [a] -> [a]
sortAscFrequency = map head . L.sortOn NE.length . NE.groupAllWith id
sortDescFrequency = map head . L.sortOn (Down . NE.length) . NE.groupAllWith id

{- with TransformListComp, sortAscFrequency xs would be
    [the x | x <- xs, then group by x using groupWith, then sortWith by L.length x]
    which is cute, but not that cute (and would mean no NonEmpty)
-}
