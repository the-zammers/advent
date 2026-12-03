module Day04 (day04) where

import Common

import qualified Parser as P

day04' :: Solution String String () ()
day04' =
    Solution
        { parserA = parser
        , parserB = () <$ P.complete
        , solverA = id
        , solverB = id
        }

day04 :: String -> IO ()
day04 contents = do
    print $ day04'.solverA $ P.parseMaybe day04'.parserA contents
    print $ day04'.solverB $ P.parseMaybe day04'.parserB contents

parser :: P.Parser Maybe String
parser = P.complete
