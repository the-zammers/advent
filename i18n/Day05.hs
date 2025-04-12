module Day05 (day05) where

import Data.Text (Text)
import qualified Data.Text as T

data Grid = Grid {height :: Int, width :: Int, orig :: Text, rows :: [Text]} deriving (Show)

day05 :: Text -> IO ()
day05 input = print $ count (== '\x1F4A9') $ getChars g $ diffAscendingList $ toCheck w
  where
    w = T.length $ T.takeWhile (/= '\n') input
    g = T.filter (/= '\n') input

toCheck :: Int -> [Int]
toCheck w = 0 : iterate (\p -> (p + r + w * d - w * (((p + r) `div` w) - (p `div` w)))) 0
  where
    d = 1
    r = 2

diffAscendingList :: (Num a) => [a] -> [a]
diffAscendingList = zipWith subtract <*> tail

getChars :: Text -> [Int] -> [Char]
getChars t (i : is) = maybe [] (\(c, rest) -> c : getChars rest is) $ T.uncons $ T.drop (i - 1) t

count :: (a -> Bool) -> [a] -> Int
count _ [] = 0
count p (x : xs)
    | p x = 1 + count p xs
    | otherwise = count p xs
