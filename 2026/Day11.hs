module Day11 (day11) where

import Common

{- import Data.List qualified as L -}
{- import Data.List.NonEmpty qualified as NE -}
{- import Debug.Trace qualified as Debug -}
import Parser qualified as P

day11' :: Solution
day11' = ParseArr parser >>> Fan solveA solveB >>> pipelinedShow
  where
    -- solveA :: String :~> String
    solveA = Arr $ id
    -- solveB :: String :~> ()
    solveB = Arr $ const ()

day11 :: String -> IO ()
day11 contents = do
    typicalMain day11' contents

parser :: P.Parser Maybe String
parser = P.complete
