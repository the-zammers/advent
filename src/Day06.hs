module Day06 (day06) where

import Data.Bifunctor (bimap)
import Data.Ix (inRange)
import Data.List (nub)
import Data.Maybe (listToMaybe)
import qualified Data.Set as Set
import Utils (cyclicSucc, search)

data Direction = North | East | South | West
    deriving (Eq, Ord, Bounded, Enum, Show)

type Pos = (Int, Int)

step :: Direction -> Pos -> Pos
step North = bimap pred id
step East = bimap id succ
step South = bimap succ id
step West = bimap id pred

day06 :: Maybe String -> IO ()
day06 Nothing = error "input required"
day06 (Just contents) = do
    let (guard, obstacles, bounds) = process $ lines contents

    let partA = nub $ takeWhile (inRange bounds) $ map fst $ run obstacles guard
    print $ length $ partA

    let partB = filter (isCyclic bounds Set.empty . flip run guard) $ map (`Set.insert` obstacles) $ drop 1 partA
    print $ length $ partB

process :: [[Char]] -> ((Pos, Direction), Set.Set Pos, (Pos, Pos))
process grid = ((guard, North), obstacles, ((0, 0), (height - 1, width - 1)))
  where
    guard = maybe (error "no guard found") fst $ listToMaybe $ search (== '^') grid
    obstacles = Set.fromList $ map fst $ search (== '#') grid
    height = length grid
    width = maybe 0 length $ listToMaybe grid

run :: Set.Set Pos -> (Pos, Direction) -> [(Pos, Direction)]
run obstacles = iterate runOne
  where
    runOne (pos, dir)
        | step dir pos `Set.member` obstacles = (pos, cyclicSucc dir)
        | otherwise = (step dir pos, dir)

isCyclic :: (Pos, Pos) -> Set.Set (Pos, Direction) -> [(Pos, Direction)] -> Bool
isCyclic _ _ [] = error "path neither escapes nor cycles"
isCyclic bounds set (x : xs)
    | not $ inRange bounds $ fst x = False
    | not $ Set.size set < Set.size set' = True
    | otherwise = isCyclic bounds set' xs
  where
    set' = Set.insert x set
