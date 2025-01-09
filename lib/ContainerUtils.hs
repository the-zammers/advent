module ContainerUtils
    ( holesSet
    , graphConnections
    ) where

import Data.Array ((!))
import Data.Bifunctor (second)
import qualified Data.Graph as G
import qualified Data.Set as S

-- | Like holes, but for sets
holesSet :: (Ord a) => S.Set a -> [(a, S.Set a)]
holesSet set = case S.minView set of
    Nothing -> []
    Just (x, xs) -> (x, xs) : (fmap . second) (S.insert x) (holesSet xs)

-- | Find all paths between a given pair of graph vertices (hangs on cycles)
graphConnections :: G.Graph -> G.Vertex -> G.Vertex -> [[(G.Vertex, G.Vertex)]]
graphConnections graph start end
    | start == end = [[]]
    | otherwise = [(start, next) : fromNext | next <- graph ! start, fromNext <- graphConnections graph next end]
