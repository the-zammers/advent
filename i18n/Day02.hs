module Day02 (day02) where

import Data.List (find, sort)
import Data.List.NonEmpty as NE (group, head)
import Data.Maybe (fromJust, mapMaybe)
import qualified Data.Time as T

day02 :: String -> IO ()
day02 = putStrLn . fromJust . findNTimes 4 . mapMaybe (reformatTime "%FT%T%Ez") . lines

reformatTime :: String -> (String -> Maybe String)
reformatTime format = fmap (T.formatTime locale format) . T.parseTimeM @_ @T.UTCTime False locale format
  where
    locale = T.defaultTimeLocale

findNTimes :: (Ord a) => Int -> [a] -> Maybe a
findNTimes n = fmap NE.head . find ((== n) . length) . group . sort
