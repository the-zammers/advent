module Day03 (day03) where

import Common
import Numeric.Natural (minusNaturalMaybe)
import Positive (fromNaturalSafe)

import Data.Set qualified as S
import Parser qualified as P

data Point = Point {x :: Natural, y :: Natural}
    deriving (Eq, Ord)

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

day03' :: Solution
day03' = ParseArr parser >>> Fan solveA solveB >>> pipelinedShow
  where
    solveA, solveB :: Grid :~> Natural
    solveA = Arr $ solve partASquare
    solveB = Arr $ solve partBSquare

day03 :: String -> IO ()
day03 = typicalMain day03'

data MapFeature = Tree | Ground
    deriving (Eq)

parser :: P.Parser Maybe Grid
parser = S.fromDistinctAscList . mapMaybe isWall <$> P.indexedGrid Point cell
  where
    cell = (Tree <$ P.char '#') <|> (Ground <$ P.char '.')
    isWall (p, c) = p <$ guard (c == Tree)

solve :: (Point -> Point -> Maybe Square) -> Grid -> Natural
solve squareRule set =
    (fromIntegral . S.size)
        $ S.filter (any @Maybe (hasSquare set) . uncurry squareRule)
        $ S.cartesianProduct set set

-- given the left-hand side of a potential square, try to construct the rest of it. this doesn't check whether it's actually in the grid
partASquare, partBSquare :: Point -> Point -> Maybe Square
partASquare nw sw = do
    yD <- (isGreater `on` (.y)) sw nw
    () <- (isEqual `on` (.x)) nw sw
    pure $ Square {xMin = sw.x, yMin = nw.y, xOffset = 0, yOffset = yD}
partBSquare nw sw = do
    yD <- (isGreater `on` (.y)) sw nw
    xD <- (isEqualGreater `on` (.x)) nw sw
    pure $ Square {xMin = sw.x, yMin = nw.y, xOffset = xD, yOffset = yD}

-- construct (informal) proofs about comparisons
isGreater :: Natural -> Natural -> Maybe Positive
isGreater a b = fromNaturalSafe =<< minusNaturalMaybe a b
isEqualGreater :: Natural -> Natural -> Maybe Natural
isEqualGreater a b = minusNaturalMaybe a b
isEqual :: Natural -> Natural -> Maybe ()
isEqual a b = guard (a == b)

-- given a square that we've previously constructed off of its left-hand side, check if it's actually present in the grid
hasSquare :: Grid -> Square -> Bool
hasSquare set sq =
    let xD = sq.xOffset
        yD = fromIntegral @Positive @Natural sq.yOffset
        nw = Point {x = sq.xMin + xD, y = sq.yMin}
        sw = Point {x = sq.xMin, y = sq.yMin + yD}
        ne = Point {x = nw.x + yD, y = nw.y + xD}
        se = Point {x = sw.x + yD, y = sw.y + xD}
     in all (\a -> S.member a set) [{- nw, -} {- sw, -} ne, se]
