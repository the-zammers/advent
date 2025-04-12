module Day08 (day08) where

import Data.Char (isDigit, isLetter, isMark, toLower)
import Data.Ix (inRange)
import qualified Data.Text as T
import qualified Data.Text.ICU.Normalize2 as TN

day08 :: T.Text -> IO ()
day08 = print . length . filter (isValid . process) . T.lines

process :: T.Text -> T.Text
process = T.map toLower . T.filter (not . isMark) . TN.nfd

isValid :: T.Text -> Bool
isValid =
    allPass
        [ inRange (4, 12) . T.length
        , T.any isDigit
        , T.any (`elem` "aeiou")
        , T.any (\x -> isLetter x && x `notElem` "aeiou")
        , distinct . T.unpack
        ]

distinct :: (Eq a) => [a] -> Bool
distinct = go []
  where
    go _ [] = True
    go seen (x : xs) = (x `notElem` seen) && go (x : seen) xs

allPass :: (Foldable f) => f (a -> Bool) -> a -> Bool
allPass = flip $ all . flip ($)
