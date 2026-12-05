module Day02 (day02) where

import Common
import ContainerUtils (frequencies, holesMap)
import Data.Foldable (foldl', maximumBy)
import Data.List (genericLength)
import Data.Ord (comparing)
import Numeric.Natural (Natural)
import Positive (Positive, takeNonEmpty)
import Utils (ifM, untilFailure)

import qualified Data.List.NonEmpty as NE
import qualified Data.Map as M
import qualified Parser as P

data Color = Red | Orange | Yellow | Green | Blue | Violet
    deriving (Bounded, Enum, Eq, Ord, Show)

colorParser :: P.Parser Maybe Color
colorParser = P.dictNoBacktrack assocs P.item
  where
    assocs = [('r', Red), ('o', Orange), ('y', Yellow), ('g', Green), ('b', Blue), ('v', Violet)]

newtype Distance = Distance Natural
    deriving (Eq, Ord, Show) -- NOT Num

type Buckets = M.Map Color Positive

day02' :: SameTypes [Color] Distance
day02' =
    Solution
        { parserA = parser
        , parserB = parser
        , solverA = partA
        , solverB = partB
        }

day02 :: String -> IO ()
day02 contents = do
    print $ day02'.solverA $ P.parseMaybe day02'.parserA contents
    print $ day02'.solverB $ P.parseMaybe day02'.parserB contents

parser :: P.Parser Maybe [Color]
parser = P.many colorParser <* P.char '\n'

partA :: [Color] -> Distance
partA = foldl' seek (Distance 0)

partB :: [Color] -> Distance
partB = fst . untilFailure bestAdvance . (Distance 0,) . frequencies

{- machinery -}

seek :: Distance -> Color -> Distance
seek (Distance dist) col =
    let step = (fromIntegral (fromEnum col), dist) `subAndMod` waypointSpacing
        step' = ifM (== 0) (const waypointSpacing) id $ step
     in Distance (dist + step')
  where
    subAndMod :: (Natural, Natural) -> Natural -> Natural
    subAndMod (a, b) n = mod (a + n - mod b n) n
    waypointSpacing = genericLength [minBound @Color .. maxBound]

seekMultiple :: Distance -> (Color, Positive) -> NE.NonEmpty Distance
seekMultiple dist (col, count) = takeNonEmpty count $ NE.iterate bigStep $ seek dist col
  where
    bigStep :: Distance -> Distance
    bigStep (Distance a) = Distance (a + waypointSpacing)
    waypointSpacing = genericLength [minBound @Color .. maxBound]

bestAdvance :: (Distance, Buckets) -> Maybe (Distance, Buckets)
bestAdvance = fmap maximumWithExtraData . NE.nonEmpty . allAdvances
  where
    allAdvances (dist, buckets) =
        [ (afterManySteps, buckets') `withSortingData` afterNextStep
        | (bucket, buckets') <- holesMap buckets
        , let steps = seekMultiple dist bucket
        , let afterNextStep = NE.head steps
        , let afterManySteps = NE.last steps
        ]
    withSortingData = (,)
    maximumWithExtraData = fst . maximumBy (comparing snd)
