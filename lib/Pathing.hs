module Pathing
    ( Distance (..)
    , Graph
    , DistLookup
    , genGraph
    , distanceBetween
    , dijkstra
    ) where

-- based on @ddrake's haskell-dijkstra

import Data.List (minimumBy)
import Data.Ord (comparing)

import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Debug.Trace as Debug

newtype Distance = Dist {getDist :: Maybe Integer}
    deriving (Eq, Show)

instance Ord Distance where
    (Dist Nothing) <= (Dist Nothing) = True
    (Dist Nothing) <= (Dist (Just _)) = False
    (Dist (Just _)) <= (Dist Nothing) = True
    Dist (Just a) <= Dist (Just b) = a <= b

instance Num Distance where
    (Dist a) + (Dist b) = Dist (liftA2 (+) a b)
    (Dist a) * (Dist b) = Dist (liftA2 (*) a b)
    negate (Dist a) = Dist (fmap negate a)
    abs (Dist a) = Dist (fmap abs a)
    signum (Dist a) = Dist (fmap signum a)
    fromInteger = Dist . pure . fromInteger

type Graph a = M.Map a (M.Map a Distance)
type DistLookup a = M.Map a (Distance, [a])

data PathingState a = PathingState {dists :: DistLookup a, seen :: S.Set a, queue :: S.Set a}

modState :: (DistLookup a -> DistLookup a) -> (S.Set a -> S.Set a) -> (S.Set a -> S.Set a) -> (PathingState a -> PathingState a)
modState f1 f2 f3 (PathingState x1 x2 x3) = PathingState (f1 x1) (f2 x2) (f3 x3)

genGraph :: (Ord node) => (node -> [(node, Distance)]) -> [node] -> Graph node
genGraph getEdges nodes = M.fromList $ map (\node -> (node, M.fromList (getEdges node))) nodes

distanceBetween :: (Ord a) => Graph a -> a -> a -> Maybe Integer
distanceBetween graph start end = (.getDist) $ fst $ dijkstra graph start M.! end

dijkstra :: (Ord a) => Graph a -> a -> DistLookup a
dijkstra g start = (.dists) $ until (null . (.queue)) (dijkstra' g) $ PathingState initDists initSeen initQueue
  where
    initDists = M.insert start (0, []) $ (Dist Nothing, [start]) <$ g
    initSeen = S.empty
    initQueue = S.singleton start

dijkstra' :: (Ord a) => Graph a -> PathingState a -> PathingState a
dijkstra' g state = foldr perConnected (markCurr state) connected
  where
    (curr, currdist) = minimumBy (comparing snd) $ map (\n -> (n, fst $ state.dists M.! n)) $ S.toList state.queue
    currEdges = g M.! curr

    markCurr = modState id (S.insert curr) (S.delete curr)
    connected = (M.keysSet currEdges) S.\\ state.seen
    perConnected node = maybe id (\new -> modState (M.insert node new) id (S.insert node)) updated
      where
        (dist, preds) = state.dists M.! node
        proposed = currdist + currEdges M.! node
        updated = case compare proposed dist of
            LT -> Just (proposed, [curr])
            EQ -> Just (proposed, curr : preds)
            GT -> Nothing

debugState :: PathingState a -> PathingState a
debugState st@(PathingState _d s q) = Debug.trace ("recursing with " ++ show (S.size q) ++ " on the queue, " ++ show (S.size s) ++ " seen") st
