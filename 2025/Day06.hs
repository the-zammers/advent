module Day06 (day06) where

import Control.Arrow ((&&&))
import Data.Bifunctor (bimap)
import Data.List (transpose, unsnoc)
import Data.Maybe (fromJust)
import ListUtils (splitOn)

type CephalopodInteger = Integer

day06 :: String -> IO ()
day06 contents = do
    let (vals, ops) = fromJust $ unsnoc $ lines contents
    let (as, bs) = unzip $ zipWith both (map getOperation $ words ops) (getNumbers vals)
    print $ sum as
    print $ sum bs

getOperation :: String -> ([Integer] -> Integer)
getOperation "+" = sum
getOperation "*" = product
getOperation _ = undefined

getNumbers :: [String] -> [([Integer], [CephalopodInteger])]
getNumbers =
    map (bimap (map read) (map read) . (transpose &&& id))
        . splitOn (all (== ' '))
        . transpose

both :: (a -> b) -> (a, a) -> (b, b)
both f (x, y) = (f x, f y)
