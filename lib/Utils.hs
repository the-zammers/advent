module Utils
    ( cyclicSucc
    , cyclicPred
    , binarySearch
    , nTimes
    , untilStable
    , untilFailure
    , ifM
    , liftMaybe
    ) where

import Control.Applicative (Alternative (..))
import Data.Bool (bool)

-- | succ modified to work on bounded enums to properly cycle
cyclicSucc :: (Bounded a, Enum a, Eq a) => a -> a
cyclicSucc x
    | x == maxBound = minBound
    | otherwise = succ x

-- | pred modified to work on bounded enums to properly cycle
cyclicPred :: (Bounded a, Enum a, Eq a) => a -> a
cyclicPred x
    | x == minBound = maxBound
    | otherwise = pred x

-- | Find least value in range [lo, hi] such that a monotonic predicate p holds
binarySearch :: (Integral a) => (a -> Bool) -> (a, a) -> a
binarySearch p (lo, hi)
    | lo == hi = lo
    | p mid = binarySearch p (lo, mid)
    | otherwise = binarySearch p (mid + 1, hi)
  where
    mid = (lo + hi) `div` 2

-- | Run a function n times, where n >= 0
-- > nTimes n f = appEndo (stimesMonoid n (Endo f))
nTimes :: Integer -> (a -> a) -> (a -> a)
nTimes 0 _ = id
nTimes 1 f = f
nTimes n f = f . nTimes (n - 1) f

untilStable :: (Eq a) => (a -> a) -> (a -> a)
untilStable f x = go x (f x)
  where
    go a a' = if a == a' then a else go a' (f a')

untilFailure :: (a -> Maybe a) -> (a -> a)
untilFailure f x = maybe x (untilFailure f) (f x)

ifM :: (Monad m) => m Bool -> m a -> m a -> m a
ifM p t f = bool f t =<< p

liftMaybe :: (Alternative f) => Maybe a -> f a
liftMaybe = maybe empty pure
