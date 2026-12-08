module Day01 (day01) where

import Common
import Data.List (sort, sortOn)
import Data.Ord (Down (..))
import Numeric.Natural (Natural)

import Data.List.NonEmpty qualified as NE
import Parser qualified as P

day01' :: Solution
day01' = ParseArr parser >>> Fan solveA solveB >>> pipelinedShow
  where
    solveA, solveB :: [Natural] :~> Natural
    solveA = Arr $ product . take 3 . sortDescFrequency
    solveB = Arr $ product . take 3 . sortAscFrequency

day01 :: String -> IO ()
day01 = typicalMain day01'

parser :: P.Parser Maybe [Natural]
parser = P.sepEndBy P.nat (P.char '\n')

-- Ord isn't technically necessary (we actually just need Eq), but it makes it way easier to bucket the list
sortAscFrequency, sortDescFrequency :: (Ord a) => [a] -> [a]
sortAscFrequency = fmap NE.head . sortOn NE.length . NE.group . sort
sortDescFrequency = fmap NE.head . sortOn (Down . NE.length) . NE.group . sort
