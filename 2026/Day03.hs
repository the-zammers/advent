module Day03 (day03) where

import Common
import ListUtils (index2)
import Numeric.Natural (Natural, minusNaturalMaybe)
import Positive (Positive, fromNaturalSafe)

import qualified Data.Set as S
import qualified Parser as P

type Point = (Natural, Natural)
type Grid = S.Set Point

data Square = Square
    { xMin :: Natural
    , yMin :: Natural
    , xOffset :: Natural
    , yOffset :: Positive
    }

{- semantics of Square:
        012 ← xOffset
       ........
     0 .*.#.... ← (*) is (xMin, yMin)
     1 ........
     2 ......#.
     3 .#......
     ↑ ........
yOffset....#...
       ........
-}

day03' :: SameTypes Grid Natural
day03' =
    Solution
        { parserA = parser
        , parserB = parser
        , solverA = solve partASquare
        , solverB = solve partBSquare
        }

day03 :: String -> IO ()
day03 contents = do
    print $ day03'.solverA $ P.parseMaybe day03'.parserA contents
    print $ day03'.solverB $ P.parseMaybe day03'.parserB contents

parser :: P.Parser Maybe Grid
parser = toSet <$> P.sepEndBy (P.many cell) (P.char '\n')
  where
    cell = P.dictNoBacktrack [('#', True), ('.', False)] P.item
    toSet whole = S.fromDistinctAscList [p | (p, True) <- index2 whole]

solve :: (Point -> Point -> Maybe Square) -> Grid -> Natural
solve squareRule set =
    fromIntegral . S.size
        $ S.filter (any @Maybe (hasSquare set) . uncurry squareRule)
        $ S.cartesianProduct set set

-- given the left-hand side of a potential square, try to construct the rest of it. this doesn't check whether it's actually in the grid
partASquare, partBSquare :: Point -> Point -> Maybe Square
partASquare (xNW, yNW) (xSW, ySW) = do
    yD <- isGreater ySW yNW
    () <- isEqual xNW xSW
    pure $ Square {xMin = xSW, yMin = yNW, xOffset = 0, yOffset = yD}
partBSquare (xNW, yNW) (xSW, ySW) = do
    yD <- isGreater ySW yNW
    xD <- isEqualGreater xNW xSW
    pure $ Square {xMin = xSW, yMin = yNW, xOffset = xD, yOffset = yD}

-- construct (informal) proofs about comparisons
isGreater :: Natural -> Natural -> Maybe Positive
isGreater a b = fromNaturalSafe =<< minusNaturalMaybe a b
isEqualGreater :: Natural -> Natural -> Maybe Natural
isEqualGreater a b = minusNaturalMaybe a b
isEqual :: Natural -> Natural -> Maybe ()
isEqual a b = if a == b then Just () else Nothing

-- given a square that we've previously constructed off of its left-hand side, check if it's actually present in the grid
hasSquare :: Grid -> Square -> Bool
hasSquare set sq =
    let xD = sq.xOffset
        yD = fromIntegral @Positive @Natural sq.yOffset
        _nw@(xNW, yNW) = (sq.xMin + xD, sq.yMin)
        _sw@(xSW, ySW) = (sq.xMin, sq.yMin + yD)
        ne = (xNW + yD, yNW + xD)
        se = (xSW + yD, ySW + xD)
     in all (\a -> S.member a set) [{- nw, -} {- sw, -} ne, se]
