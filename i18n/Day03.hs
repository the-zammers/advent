module Day03 (day03) where

import Data.Char (isAscii, isDigit, isLower, isUpper)
import Data.Ix (inRange)
import Data.Text (Text)
import qualified Data.Text as T

day03 :: Text -> IO ()
day03 = print . length . filter isValid . T.split (== '\n')

isValid :: Text -> Bool
isValid =
    allPass
        [ inRange (4, 12) . T.length
        , T.any isDigit
        , T.any isUpper
        , T.any isLower
        , T.any (not . isAscii)
        ]

allPass :: (Foldable f) => f (a -> Bool) -> a -> Bool
allPass = flip $ all . flip ($)
