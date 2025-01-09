module Utils
    ( cyclicSucc
    , cyclicPred
    , binarySearch
    , nTimes
    ) where

-- | succ modified to work on bounded enums to properly cycle
cyclicSucc :: (Eq a, Bounded a, Enum a) => a -> a
cyclicSucc x
    | x == maxBound = minBound
    | otherwise = succ x

-- | pred modified to work on bounded enums to properly cycle
cyclicPred :: (Eq a, Bounded a, Enum a) => a -> a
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

{- | Run a function n times, where n >= 0
> nTimes n f = appEndo (stimesMonoid n (Endo f))
-}
nTimes :: Integer -> (a -> a) -> (a -> a)
nTimes 0 _ = id
nTimes 1 f = f
nTimes n f = f . nTimes (n - 1) f
