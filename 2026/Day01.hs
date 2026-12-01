module Day01 (day01) where

import Data.List
import qualified Data.List.NonEmpty as NE

day01 :: String -> IO ()
day01 contents = do
    let vals = sortAscFrequency $ read @Integer <$> lines contents
    print $ product . take 3 $ reverse vals
    print $ product . take 3 $ vals

-- Ord isn't technically necessary (we actually just need Eq), but it makes it way easier to bucket the list
sortAscFrequency :: (Ord a) => [a] -> [a]
sortAscFrequency = fmap NE.head . sortOn NE.length . NE.group . sort
