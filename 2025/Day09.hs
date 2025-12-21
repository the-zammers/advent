module Day09 (day09) where

import Data.Bifunctor
import Data.Ix
import Data.List
import ListUtils

type Point = (Integer, Integer)
data Segment
    = Horiz {hy :: Integer, hx :: Interval}
    | Vert {vx :: Integer, vy :: Interval}
    deriving (Eq, Show)
type Polygon = [Segment]
type Rect = (Interval, Interval)

type Interval = (Integer, Integer)

day09 :: String -> IO ()
day09 contents = do
    let points = map (bimap (read @Integer) (read @Integer) . splitAtFirst ',') $ lines contents
    let allRects = reverse $ sortOn rectSize $ map (uncurry pointsToRect) $ pairs points
    let legalRects = filter (rectInsidePolygon (getOutline points)) $ allRects
    print $ rectSize $ maybe (error "no rectangles (part A)") fst $ uncons $ allRects
    print $ rectSize $ maybe (error "no rectangles (part B)") fst $ uncons $ legalRects

getOutline :: [Point] -> Polygon
getOutline (x' : xs') = go (x' : xs' ++ [x'])
  where
    go ((ax, ay) : (bx, by) : xs)
        | ax == bx = Vert ax (min ay by, max ay by) : go ((bx, by) : xs)
        | ay == by = Horiz ay (min ax bx, max ax bx) : go ((bx, by) : xs)
        | otherwise = error "oops"
    go _ = []
getOutline [] = []

pointsToRect :: Point -> Point -> Rect
pointsToRect (a, b) (c, d) = ((min a c, max a c), (min b d, max b d))

rectSize :: Rect -> Integer
rectSize (xrange, yrange) = toInteger $ rangeSize xrange * rangeSize yrange

-- false positive when segment lies totally inside rect, which is fine
rectInsidePolygon :: Polygon -> Rect -> Bool
rectInsidePolygon poly (rxs, rys) = all perSegment poly
  where
    perSegment (Horiz ly lxs) = disjointInterval rxs lxs || outsideRange rys ly
    perSegment (Vert lx lys) = disjointInterval rys lys || outsideRange rxs lx
    disjointInterval (a, b) (c, d) = b <= c || d <= a
    outsideRange (a, b) x = x <= a || b <= x
