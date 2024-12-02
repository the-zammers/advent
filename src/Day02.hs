module Day02 (day02) where

import Data.Ix (inRange)

type Report = [Level]
type Level = Integer

day02 :: Maybe String -> IO ()
day02 Nothing = error "input required"
day02 (Just contents) = do
    let grid = map read . words <$> lines contents
    print $ length $ partA grid
    print $ length $ partB grid

partA, partB :: [Report] -> [Report]
partA = filter $ ((&&) <$> goodgap <*> samesigns) . diffs
  where
    goodgap = all $ inRange (1, 3) . abs
    samesigns = allEqual . fmap signum
    diffs = zipWith (-) <*> tail
partB = filter $ not . null . partA . removeOne

removeOne :: [a] -> [[a]]
removeOne xs = [[x | (x, j) <- zip xs [0 ..], i /= j] | (_, i) <- zip xs [0 :: Integer ..]]

allEqual :: (Eq a) => [a] -> Bool
allEqual [] = True
allEqual (x : xs) = all (x ==) xs
