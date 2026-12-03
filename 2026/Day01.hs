module Day01 (day01) where

import Common
import Data.List (sort, sortOn)
import Data.Ord (Down (..))
import Numeric.Natural (Natural)

import qualified Data.List.NonEmpty as NE
import qualified Parser as P

day01' :: SameTypes [Natural] Natural
day01' =
    Solution
        { parserA = parser
        , parserB = parser
        , solverA = product . take 3 . sortDescFrequency
        , solverB = product . take 3 . sortAscFrequency
        }

day01 :: String -> IO ()
day01 contents = do
    print $ day01'.solverA $ P.parseMaybe day01'.parserA contents
    print $ day01'.solverB $ P.parseMaybe day01'.parserB contents

parser :: P.Parser Maybe [Natural]
parser = P.sepEndBy P.nat (P.char '\n')

-- Ord isn't technically necessary (we actually just need Eq), but it makes it way easier to bucket the list
sortAscFrequency, sortDescFrequency :: (Ord a) => [a] -> [a]
sortAscFrequency = fmap NE.head . sortOn NE.length . NE.group . sort
sortDescFrequency = fmap NE.head . sortOn (Down . NE.length) . NE.group . sort
