module Day11 (day11) where

import Data.Char (isAlpha, toLower)
import Data.List (find)
import Data.Maybe (mapMaybe)

day11 :: String -> IO ()
day11 = print . sum . mapMaybe hasOdysseus . lines

deltaList :: [Int] -> [Int]
deltaList = zipWith (\x y -> ((y - x) `mod` 24)) <*> drop 1

hasOdysseus :: String -> Maybe Int
hasOdysseus = fmap (\y -> (14 - head y) `mod` 24) . find (\y -> (deltaList y) `elem` variants) . map (map charToInt . map toLower . filter isAlpha) . words
  where
    charToInt x = (if x >= 'σ' then pred else id) $ fromEnum x - fromEnum 'α'
    variants = (deltaList . map charToInt) <$> ["οδυσσευς", "οδυσσεως", "οδυσσει", "οδυσσεα", "οδυσσευ"]
