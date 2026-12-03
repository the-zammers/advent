module DayXY (dayXY) where

import Common

import qualified Parser as P

dayXY' :: Solution String String () ()
dayXY' =
    Solution
        { parserA = parser
        , parserB = () <$ P.complete
        , solverA = id
        , solverB = id
        }

dayXY :: String -> IO ()
dayXY contents = do
    print $ dayXY'.solverA $ P.parseMaybe dayXY'.parserA contents
    print $ dayXY'.solverB $ P.parseMaybe dayXY'.parserB contents

parser :: P.Parser Maybe String
parser = P.complete
