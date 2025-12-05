module Day05 (day05) where

import Control.Applicative (asum, (<|>))
import Control.Monad (guard)
import Data.Bifunctor (bimap)
import Data.Ix (Ix (..))
import Data.List (sortOn)
import ListUtils (splitAtFirst)

day05 :: String -> IO ()
day05 contents = do
    let (ranges, ids) = bimap (combineRanges . formatRanges) (map (read @Integer)) $ splitAtFirst [] $ lines contents
    print $ length $ filter (inAnyRange ranges) $ ids
    print $ sum $ map rangeSize $ ranges

formatRanges :: [String] -> [(Integer, Integer)]
formatRanges = sortOn fst . map (bimap read read . splitAtFirst '-')

-- presupposes that xs is sorted by its elements' lower bounds
combineRanges :: (Ix a) => [(a, a)] -> [(a, a)]
combineRanges ((al, au) : (bl, bu) : xs)
    | au >= bl = combineRanges ((al, max au bu) : xs)
combineRanges (a : xs) = a : combineRanges xs
combineRanges [] = []

-- presupposes that all ranges in xs have unique lower bounds and are sorted
inAnyRange :: (Ix a) => [(a, a)] -> a -> Bool
inAnyRange xs n = maybe False id $ asum $ map (criterion n) xs
  where
    criterion a x@(l, _u) = (False <$ guard (a < l)) <|> (True <$ guard (inRange x a))
