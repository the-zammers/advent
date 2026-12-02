module Day02 (day02) where

import ContainerUtils (frequencies, holesMap)
import Data.Foldable (foldl', maximumBy)
import Data.List (genericLength)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as M
import Data.Ord (comparing)
import Numeric.Natural (Natural)
import qualified Parser as P
import Positive (Positive, takeNonEmpty)
import Utils (ifM, untilFailure)

data Color = Red | Orange | Yellow | Green | Blue | Violet
    deriving (Bounded, Enum, Eq, Ord, Show)

type Distance = Natural
type Buckets = M.Map Color Positive

day02 :: String -> IO ()
day02 contents = do
    mapM_ (putStrLn . runTest) tests
    putStrLn "---"
    print $ partA $ parse contents
    print $ partB $ parse contents

parse :: String -> [Color]
parse = P.parseMaybe $ P.many (P.dictNoBacktrack assocs P.item) <* P.char '\n'
  where
    assocs = [('r', Red), ('o', Orange), ('y', Yellow), ('g', Green), ('b', Blue), ('v', Violet)]

partA :: [Color] -> Distance
partA = foldl' seek 0

partB :: [Color] -> Distance
partB program = fst $ untilFailure bestAdvance (0, frequencies program)

{- machinery -}

seek :: Distance -> Color -> Distance
seek dist col =
    let waypointSpacing = genericLength [minBound @Color .. maxBound]
        step = (fromIntegral (fromEnum col), dist) `subAndMod` waypointSpacing
        step' = ifM (== 0) (const waypointSpacing) id $ step
     in dist + step'
  where
    subAndMod :: (Natural, Natural) -> Natural -> Natural
    subAndMod (a, b) n = mod (a + n - mod b n) n

seekMultiple :: Distance -> (Color, Positive) -> NE.NonEmpty Distance
seekMultiple dest (col, count) =
    let waypointSpacing = genericLength [minBound @Color .. maxBound]
        dest' = seek dest col
     in takeNonEmpty count $ NE.iterate (+ waypointSpacing) dest'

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

{- tests (move this!) -}

runTest :: (String, Bool, Distance) -> String
runTest (input, b, expected) =
    let actual = (if b then partB else partA) $ parse input
        input' = concat . lines $ input
        arrow = if b then " -2-> " else " -1-> "
     in if expected == actual
            then input' ++ arrow ++ show actual ++ ", correct"
            else input' ++ arrow ++ show actual ++ ", expected " ++ show expected
tests :: [(String, Bool, Distance)]
tests =
    [ ("obbvb\n", False, 16)
    , ("roygbv\n", False, 11)
    , ("vbgyor\n", False, 30)
    , ("vvvvvv\n", False, 35)
    , ("rybryb\n", True, 32)
    , ("vrvbvg\n", True, 33)
    , ("groovyyoyo\n", True, 55)
    , ("roygbvroygbvroygbv\n", True, 103)
    ]
