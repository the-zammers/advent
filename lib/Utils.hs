module Utils
    ( cyclicSucc
    , cyclicPred
    , binarySearch
    , nTimes
    , untilStable
    , untilFailure
    , ifM
    , liftMaybe
    , universe
    , rationalAsInteger
    , isqrt
    ) where

import Control.Applicative (Alternative (..))
import Control.Monad (guard)
import Data.Bool (bool)
import Data.Coerce (coerce)
import Data.Monoid (Endo (..))
import Data.Ratio (Ratio, denominator, numerator)
import Data.Semigroup (Semigroup (..))
import Numeric.Natural (Natural)
import Prelude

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

-- | Run a function n times
nTimes :: forall a. Natural -> (a -> a) -> (a -> a)
nTimes = coerce $ stimes @(Endo a) @Natural

untilStable :: (Eq a) => (a -> a) -> (a -> a)
untilStable f x = go x (f x)
  where
    go a a' = if a == a' then a else go a' (f a')

untilFailure :: (a -> Maybe a) -> (a -> a)
untilFailure f = go where go x = maybe x go (f x)

ifM :: (Monad m) => m Bool -> m a -> m a -> m a
ifM p t f = bool f t =<< p

liftMaybe :: (Alternative f) => Maybe a -> f a
liftMaybe = maybe empty pure

universe :: (Bounded a, Enum a) => [a]
universe = [minBound .. maxBound]

rationalAsInteger :: (Integral a) => Ratio a -> Maybe a
rationalAsInteger x = numerator x <$ guard (denominator x == 1)

isqrt :: Natural -> Natural
isqrt 0 = 0
isqrt 1 = 1
isqrt n =
    let twopows = iterate square 2
        (lowerRoot, lowerN) =
            last $ takeWhile ((n >=) . snd) $ zip (1 : twopows) twopows
     in until isRoot newtonStep $ isqrt (div n lowerN) * lowerRoot
  where
    newtonStep x = div (x + div n x) 2
    square x = x ^ (2 :: Integer)
    isRoot r = square r <= n && n < square (r + 1)
