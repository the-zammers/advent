module ContainerUtils
    ( holesSet
    , holesMap
    , graphConnections
    , frequencies
    ) where

import Data.Array ((!))
import Data.Bifunctor (second)
import qualified Data.Graph as G
import qualified Data.Map as M
import qualified Data.Set as S

-- | Like holes, but for sets
holesSet :: (Ord a) => S.Set a -> [(a, S.Set a)]
holesSet set = case S.minView set of
    Nothing -> []
    Just (x, xs) -> (x, xs) : (fmap . second) (S.insert x) (holesSet xs)

holesMap :: (Ord k) => M.Map k v -> [((k, v), M.Map k v)]
holesMap = holesGeneric M.minViewWithKey (uncurry M.insert)

holesGeneric :: (c -> Maybe (a, c)) -> (a -> c -> c) -> (c -> [(a, c)])
holesGeneric extract insert = go
  where
    go container = case extract container of
        Nothing -> []
        Just (x, xs) -> (x, xs) : fmap (second (insert x)) (go xs)

-- | Find all paths between a given pair of graph vertices (hangs on cycles)
graphConnections :: G.Graph -> G.Vertex -> G.Vertex -> [[(G.Vertex, G.Vertex)]]
graphConnections graph start end
    | start == end = [[]]
    | otherwise = [(start, next) : fromNext | next <- graph ! start, fromNext <- graphConnections graph next end]

frequencies :: (Integral i, Ord a) => [a] -> M.Map a i
frequencies = M.fromListWith (+) . map (,1)
