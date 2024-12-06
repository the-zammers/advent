module Day05 (day05) where

import Data.Bifunctor (second)
import Data.List (tails, uncons)
import qualified Data.List.Split as Split (splitOn)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import qualified Data.Set as S

type Rules a = M.Map a (S.Set a)

day05 :: Maybe String -> IO ()
day05 Nothing = error "input required"
day05 (Just contents) = do
    let (rules, booklets) = process contents
    print $ getMiddles $ filter (allValid rules) booklets
    print $ getMiddles $ map (mySort rules . S.fromList) $ filter (not . allValid rules) booklets

process :: String -> (Rules String, [[String]])
process s =
    ( M.fromListWith (S.union) $ second S.singleton . splitAtFirst '|' <$> rules
    , Split.splitOn "," <$> booklets
    )
  where
    (rules, booklets) = splitAtFirst "" $ lines s

getMiddles :: [[String]] -> Integer
getMiddles = sum . map (\xs -> read @Integer $ xs !! (length xs `div` 2))

valid :: (Ord a) => Rules a -> a -> S.Set a -> Bool
valid rules = flip S.isSubsetOf . fromMaybe S.empty . (rules M.!?)

allValid :: (Ord a) => Rules a -> [a] -> Bool
allValid rules = all (uncurry (valid rules) . second S.fromList) . catMaybes . map uncons . tails

mySort :: (Ord a) => Rules a -> S.Set a -> [a]
mySort rules = maybe [] (\(toUse, rest) -> toUse : mySort rules rest) . listToMaybe . filter (uncurry $ valid rules) . holes

splitAtFirst :: (Eq a) => a -> [a] -> ([a], [a])
splitAtFirst x = second (drop 1) . break (x ==)

holes :: (Ord a) => S.Set a -> [(a, S.Set a)]
holes set = case S.minView set of
    Nothing -> []
    Just (x, xs) -> (x, xs) : (fmap . second) (S.insert x) (holes xs)
