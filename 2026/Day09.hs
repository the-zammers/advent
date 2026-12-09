module Day09 (day09) where

import Common

{- import Data.List qualified as L -}
{- import Data.List.NonEmpty qualified as NE -}
{- import Debug.Trace qualified as Debug -}
import Parser qualified as P

day09' :: Solution
day09' = ParseArr parser >>> Fan solveA solveB >>> pipelinedShow
  where
    -- solveA :: String :~> String
    solveA = Arr $ id
    -- solveB :: String :~> ()
    solveB = Arr $ const ()

day09 :: String -> IO ()
day09 contents = do
    typicalMain day09' contents

parser :: P.Parser Maybe String
parser = P.complete
