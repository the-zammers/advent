module Day12 (day12) where

import Common

{- import Data.List qualified as L -}
{- import Data.List.NonEmpty qualified as NE -}
{- import Debug.Trace qualified as Debug -}
import Parser qualified as P

day12' :: Solution
day12' = ParseArr parser >>> Fan solveA solveB >>> pipelinedShow
  where
    -- solveA :: String :~> String
    solveA = Arr $ id
    -- solveB :: String :~> ()
    solveB = Arr $ const ()

day12 :: String -> IO ()
day12 contents = do
    typicalMain day12' contents

parser :: P.Parser Maybe String
parser = P.complete
