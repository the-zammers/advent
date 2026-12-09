module Day10 (day10) where

import Common

{- import Data.List qualified as L -}
{- import Data.List.NonEmpty qualified as NE -}
{- import Debug.Trace qualified as Debug -}
import Parser qualified as P

day10' :: Solution
day10' = ParseArr parser >>> Fan solveA solveB >>> pipelinedShow
  where
    -- solveA :: String :~> String
    solveA = Arr $ id
    -- solveB :: String :~> ()
    solveB = Arr $ const ()

day10 :: String -> IO ()
day10 contents = do
    typicalMain day10' contents

parser :: P.Parser Maybe String
parser = P.complete
