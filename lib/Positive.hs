module Positive
    ( Positive
    , fromIntegerSafe
    , fromNaturalSafe
    , weakPred
    , minusPositiveMaybe
    , positivePlusNatural
    , takeNonEmpty
    , splitAtNonEmpty
    , lengthNonEmpty
    ) where

{-
    Biggest issue at the moment: because Positive doesn't have
    an additive identity, it'll fail on functions like
        sum @NonEmpty @Positive
    because it's strict in the accumulator
-}

import Data.Bifunctor (bimap)
import Data.Ix (Ix)
import Data.List (genericLength, genericSplitAt, genericTake)
import Numeric.Natural
import Text.Printf (PrintfArg (..))
import Prelude

import Data.List.NonEmpty qualified as NE

-- data constructor is not exported
newtype Positive = Positive Natural
    deriving (Enum, Eq, Ix, Ord)

-- safe constructor! prefer this to `fromInteger` if we're not sure
fromIntegerSafe :: Integer -> Maybe Positive
fromIntegerSafe x
    | x <= 0 = Nothing
    | otherwise = Just $ fromInteger x

fromNaturalSafe :: Natural -> Maybe Positive
fromNaturalSafe x
    | x == 0 = Nothing
    | otherwise = Just $ fromNatUnsafe x

weakPred :: Positive -> Natural
weakPred (Positive n) = n

-- not exported (just use fromIntegral)
toNat :: Positive -> Natural
toNat (Positive x) = x + 1

-- not exported (partial: throws on fromNatUnsafe 0)
fromNatUnsafe :: Natural -> Positive
fromNatUnsafe x = Positive (x - 1)

instance Num Positive where
    x + y = fromNatUnsafe $ toNat x + toNat y
    x - y = fromNatUnsafe $ toNat x - toNat y -- partial
    x * y = fromNatUnsafe $ toNat x * toNat y
    negate x = fromNatUnsafe $ negate (toNat x) -- always throws
    signum _ = 1
    abs = id
    fromInteger x = fromNatUnsafe $ fromInteger x

instance Real Positive where
    toRational x = toRational (toNat x)

-- with zero out of the question, these are actually total!
instance Integral Positive where
    toInteger x = toInteger (toNat x)
    x `quot` y = fromNatUnsafe $ toNat x `quot` toNat y
    x `rem` y = fromNatUnsafe $ toNat x `rem` toNat y
    x `quotRem` y = bimap fromNatUnsafe fromNatUnsafe $ toNat x `quotRem` toNat y
    div = quot
    mod = rem
    divMod = quotRem

instance Show Positive where
    showsPrec p x = showsPrec p (toNat x)

instance Read Positive where
    readsPrec d s = do
        (n, s') <- readsPrec d s
        pure (fromNatUnsafe n, s')

instance PrintfArg Positive where
    formatArg x = formatArg (toNat x)
    parseFormat x = parseFormat (toNat x)

minusPositiveMaybe :: Positive -> Positive -> Maybe Positive
minusPositiveMaybe (Positive x) (Positive y) = Positive <$> minusNaturalMaybe x (y + 1)

positivePlusNatural :: Positive -> Natural -> Positive
positivePlusNatural (Positive x) n = Positive (x + n)

takeNonEmpty :: Positive -> NE.NonEmpty a -> NE.NonEmpty a
takeNonEmpty (Positive n) (x NE.:| xs) = (x NE.:|) $ genericTake n xs

splitAtNonEmpty :: Positive -> NE.NonEmpty a -> (NE.NonEmpty a, [a])
splitAtNonEmpty (Positive n) (x NE.:| xs) =
    let (as, bs) = genericSplitAt n xs
     in (x NE.:| as, bs)

lengthNonEmpty :: NE.NonEmpty a -> Positive
lengthNonEmpty (_ NE.:| xs) = Positive (genericLength xs)
