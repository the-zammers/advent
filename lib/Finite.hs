{-# LANGUAGE DataKinds #-}
{-# LANGUAGE UndecidableInstances #-}

module Finite
    ( Nat (..)
    , SNat (..)
    , TypeNat
    , Fin (..)
    , Vec (..)
    , SNatI (..)
    , (!)
    , finiteToNatural
    , naturalToFinite
    , vecToList
    , vecToNonEmpty
    , listToVec
    ) where

import Data.Foldable (toList)
import Data.Ix
import Data.Void
import Numeric.Natural

import Data.List.NonEmpty qualified as NE
import GHC.IsList qualified as IsList
import GHC.TypeNats qualified as GHC

type data Nat = Z | S Nat

data SNat (n :: Nat) where
    SZ :: SNat Z
    SS :: SNat n -> SNat (S n)

type family TypeNat (n :: GHC.Nat) :: Nat where
    TypeNat 0 = Z
    TypeNat n = S (TypeNat (n GHC.- 1))

-- not exported!
class SNatI (n :: Nat) where sing :: SNat n
instance SNatI Z where sing = SZ
instance (SNatI n) => SNatI (S n) where sing = SS sing

data Fin (n :: Nat) where
    FinZ :: Fin (S n)
    FinS :: Fin n -> Fin (S n)

infixr 5 :>
data Vec (n :: Nat) a where
    VecNil :: Vec Z a
    (:>) :: a -> Vec n a -> Vec (S n) a

uninhabited :: Fin Z -> Void
uninhabited = \case {}

(!) :: Vec n a -> Fin n -> a
VecNil ! x = absurd $ uninhabited x
(x :> _) ! FinZ = x
(_ :> xs) ! (FinS i) = xs ! i

weaken :: Fin m -> Fin (S m)
weaken FinZ = FinZ
weaken (FinS n) = FinS (weaken n)

strengthen :: SNat m -> Fin (S m) -> Maybe (Fin m)
strengthen SZ FinZ = Nothing
strengthen SZ (FinS x) = absurd $ uninhabited x
strengthen (SS _) FinZ = Just FinZ
strengthen (SS i) (FinS x) = FinS <$> strengthen i x

equals :: Fin m -> Fin n -> Bool
equals FinZ FinZ = True
equals (FinS _) FinZ = False
equals FinZ (FinS _) = False
equals (FinS x) (FinS y) = equals x y

cmp :: Fin m -> Fin n -> Ordering
cmp FinZ FinZ = EQ
cmp (FinS _) FinZ = GT
cmp FinZ (FinS _) = LT
cmp (FinS x) (FinS y) = cmp x y

{- classes: almost all of the hand-rolled classes are crushingly inefficient -}

deriving instance Eq (Fin n)
deriving instance Ord (Fin n)

instance Show (Fin n) where
    showsPrec p n = showsPrec p (finiteToNatural n)

instance (SNatI n) => Enum (Fin n) where
    toEnum n
        | n < 0 = error $ "toEnum: negative index " ++ show n
        | otherwise = case naturalToFinite sing (fromIntegral n) of
            Nothing -> error $ "toEnum: index too large " ++ show n
            Just x -> x
    fromEnum = fromIntegral . finiteToNatural
    succ = go (sing @n)
      where
        go :: SNat m -> Fin m -> Fin m
        go SZ = absurd . uninhabited
        go (SS SZ) = \case
            FinZ -> error $ "succ: no successor of maxBound"
            (FinS x) -> absurd $ uninhabited x
        go (SS i@(SS _)) = \case
            FinZ -> FinS FinZ
            (FinS x) -> FinS (go i x)

instance forall n. (SNatI n) => Bounded (Fin n) where
    minBound = case sing @n of
        SZ -> error $ "minBound: Fin Z is uninhabited"
        (SS _) -> FinZ
    maxBound = case sing @n of
        SZ -> error $ "maxBound: Fin Z is uninhabited"
        (SS i) -> getFinMax i

getFinMax :: SNat m -> Fin (S m)
getFinMax SZ = FinZ
getFinMax (SS i) = FinS $ getFinMax i

instance (SNatI n) => Ix (Fin n) where
    range = uncurry enumFromTo
    inRange (lo, hi) i = lo <= i && i <= hi
    index (lo, hi) i
        | inRange (lo, hi) i = fromIntegral (i - lo)
        | otherwise = error $ "index: out of bounds"

-- +, -, and * implement arithmetic modulo n
instance (SNatI n) => Num (Fin n) where
    a + b = case (a, b) of
        (FinZ, y) -> y
        (x, FinZ) -> x
        (FinS x, FinS y) -> succWrap $ succWrap $ weaken x + weaken y
      where
        succWrap :: (Bounded a, Enum a, Eq a) => a -> a
        succWrap n
            | n == maxBound = minBound
            | otherwise = succ n
    a - b = case (a, b) of
        (x, FinZ) -> x
        (FinZ, y) -> negate y
        (FinS x, FinS y) -> weaken x - weaken y
    a * b = case (a, b) of
        (FinZ, _) -> FinZ
        (FinS x, y) -> y + weaken x * y
    negate x = case (x, sing @n) of
        (FinZ, _) -> FinZ
        (FinS n, SS a) -> go a n
      where
        go :: SNat m -> Fin m -> Fin (S m)
        go SZ a = absurd $ uninhabited a
        go (SS a) FinZ = getFinMax (SS a)
        go (SS a) (FinS n) = weaken (go a n)
    abs = id
    signum x = case x of
        FinZ -> FinZ
        (FinS FinZ) -> FinS FinZ
        (FinS (FinS _)) -> FinS FinZ
    fromInteger i
        | i < 0 = error $ "fromInteger: negative value " ++ show i
        | otherwise = case naturalToFinite sing (fromIntegral i) of
            Nothing -> error $ "fromInteger: value too large " ++ show i
            Just x -> x

instance (SNatI n) => Real (Fin n) where
    toRational = toRational . finiteToNatural

-- actual division, not modular inverses
instance (SNatI n) => Integral (Fin n) where
    toInteger = toInteger . finiteToNatural
    quotRem _ FinZ = error $ "quotRem: division by zero"
    quotRem a b@(FinS _)
        | a < b = (FinZ, a)
        | otherwise = let (q, r) = quotRem (a - b) b in (succ q, r)

deriving instance (Eq a) => Eq (Vec n a)
deriving instance (Ord a) => Ord (Vec n a)
deriving instance (Show a) => Show (Vec n a)
deriving instance Functor (Vec n)
deriving instance Foldable (Vec n)
deriving instance Traversable (Vec n)

-- needs SNat for pure but not for apply
instance (SNatI n) => Applicative (Vec n) where -- a la ZipList
    pure (x :: a) = go sing
      where
        go :: SNat m -> Vec m a
        go SZ = VecNil
        go (SS n) = x :> go n
    liftA2 (f :: a -> b -> c) = go
      where
        go :: Vec m a -> Vec m b -> Vec m c
        go VecNil VecNil = VecNil
        go (x :> xs) (y :> ys) = f x y :> go xs ys

instance (SNatI n) => IsList.IsList (Vec n a) where
    type Item (Vec n a) = a
    toList = toList -- from Foldable
    fromList ls = case listToVec sing ls of
        Nothing -> error $ "fromList: list too short"
        Just x -> x

{- conversions -}

finiteToNatural :: Fin n -> Natural
finiteToNatural FinZ = 0
finiteToNatural (FinS i) = 1 + finiteToNatural i

naturalToFinite :: SNat n -> Natural -> Maybe (Fin n)
naturalToFinite SZ _ = Nothing
naturalToFinite (SS _) 0 = Just FinZ
naturalToFinite (SS n) x = FinS <$> naturalToFinite n (x - 1)

vecToList :: Vec n a -> [a]
vecToList = toList

vecToNonEmpty :: Vec (S n) a -> NE.NonEmpty a
vecToNonEmpty (x :> xs) = x NE.:| vecToList xs

listToVec :: SNat n -> [a] -> Maybe (Vec n a)
listToVec SZ [] = Just VecNil
listToVec SZ _ = Just VecNil -- throw away end
listToVec (SS _) [] = Nothing -- list too short
listToVec (SS n) (x : xs) = (x :>) <$> listToVec n xs
