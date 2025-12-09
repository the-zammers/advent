module Day08 (day08) where

import Data.Bifunctor (bimap)
import Data.List (find, scanl', sort, sortOn, (\\))
import Data.Maybe (fromJust)
import qualified Data.Set as S
import ListUtils (splitAtFirst, takeEnd)

data Point a = Point {pointX :: a, pointY :: a, pointZ :: a}
    deriving (Eq, Functor, Ord, Show)

day08 :: String -> IO ()
day08 contents = do
    let points = map (fmap (read @Integer) . uncurry3 Point . splitAtFirst2 ',') $ lines contents
    let distancePairs = sortOn (uncurry metric) $ filter (uncurry (<)) $ (,) <$> points <*> points
    let connected = scanl' connect (map S.singleton points) distancePairs
    print $ product $ takeEnd 3 $ sort $ map S.size $ connected !! 1000
    print $ fromJust $ lookup 1 $ zip (map length connected) $ map (uncurry (*) . bimap pointX pointX) $ (undefined : distancePairs)

connect :: (Ord a) => [S.Set a] -> (a, a) -> [S.Set a]
connect circuits (p, q) =
    let pCircuit = fromJust $ find (p `S.member`) circuits
        qCircuit = fromJust $ find (q `S.member`) circuits
     in (S.union pCircuit qCircuit) : (circuits \\ [pCircuit, qCircuit])

uncurry3 :: (a -> b -> c -> d) -> (a, b, c) -> d
uncurry3 f (a, b, c) = f a b c

flattenTriple :: (a, (b, c)) -> (a, b, c)
flattenTriple (a, (b, c)) = (a, b, c)

splitAtFirst2 :: (Eq a) => a -> [a] -> ([a], [a], [a])
splitAtFirst2 x = flattenTriple . bimap id (splitAtFirst x) . splitAtFirst x

metric :: (Num a) => Point a -> Point a -> a
metric (Point a b c) (Point x y z) = (a - x) * (a - x) + (b - y) * (b - y) + (c - z) * (c - z)
