module Pathing where

-- based on @ddrake's haskell-dijkstra

import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Debug.Trace
import Utils (minimumOn)

data Distance = Dist Float | Infinity
    deriving (Eq, Show)

instance Ord Distance where
    Infinity <= Infinity = True
    Infinity <= Dist _ = False
    Dist _ <= Infinity = True
    Dist a <= Dist b = a <= b

dplus :: Distance -> Distance -> Distance
dplus (Dist a) (Dist b) = Dist (a + b)
dplus _ _ = Infinity

data Edge a = Edge {node :: a, weight :: Distance} deriving (Eq, Ord, Show)
type EdgeMap a = M.Map a Distance
type Graph a = M.Map a (EdgeMap a)
type DnodeList a = M.Map a (Distance, [a])
type Dnode a = (a, (Distance, [a]))

-- Given a graph and a start node
dijkstra :: (Ord a) => Graph a -> a -> DnodeList a
dijkstra g start =
    let dnodes = initD g start
        seen = S.empty
        queue = S.singleton start
     in dijkstra' g dnodes seen queue

-- Given a graph and a start node, construct an initial list of Dnodes
initD :: (Eq a) => Graph a -> a -> DnodeList a
initD g start = M.mapWithKey initDist g
  where
    initDist n _
        | n == start = (Dist 0, [start])
        | otherwise = (Infinity, [start])

dijkstra' :: (Ord a) => Graph a -> DnodeList a -> S.Set a -> S.Set a -> DnodeList a
dijkstra' g dnodes seen queue
    | null queue = dnodes
    | otherwise = disp $ dijkstra' g dnodes' seen' queue''
  where
    disp = if False then trace ("recursing with " ++ show (S.size queue) ++ " on the queue, " ++ show (S.size seen) ++ " seen") else id
    (c, cd) = minimumOn snd $ map (\n -> (n, fst $ dnodes M.! n)) $ S.toList queue
    seen' = S.insert c seen
    queue' = S.delete c queue
    edges = g M.! c
    cnodes = (M.keysSet edges)
    (dnodes', queue'') = foldr (\n (list, todo) -> maybe (list, todo) (\dn -> (M.insert n dn list, S.insert n todo)) $ update (dnodes M.! n) (edges M.! n)) (dnodes, queue') cnodes
    update (nd, p) wt =
        case compare wt' nd of
            LT -> Just (wt', [c])
            EQ -> Just (wt', c : p)
            GT -> Nothing
      where
        wt' = cd `dplus` wt
