{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}

{- FOURMOLU_DISABLE -}
module LinAlg 
    ( Vector, Matrix
    , identity, vectorsToMatrix
    , listToVector, listToMatrix
    , vectorToList, matrixToList
    , unSingletonM
    , unSingletonV, vectorToPair, vectorToTriple
    , singletonV, pairToVector, tripleToVector
    , matrixMult, matrixVectorMult
    , printMatrix
    , invert2x2, det2x2
    , invert3x3, det3x3
    , dot
    ) where
{- FOURMOLU_ENABLE -}

import Data.Array ((!))
import Data.Proxy (Proxy (Proxy))
import GHC.TypeLits (natVal)
import GHC.TypeNats (KnownNat, Nat)

import qualified Data.Array as A

-- | Safe vector and matrix types
data Vector (n :: Nat) a = Vector (Vec a)
    deriving (Eq, Foldable, Functor, Ord, Show, Traversable)

data Matrix (m :: Nat) (n :: Nat) a = Matrix (Matr a)
    deriving (Eq, Ord, Show)

-- | Unsafe underlying types
type Vec a = A.Array Integer a

type Matr a = A.Array (Integer, Integer) a

instance forall n. (KnownNat n) => Applicative (Vector n) where
    pure x = listToVector $ replicate (fromInteger n') x
      where
        n' = natVal (Proxy :: Proxy n)
    (Vector fs) <*> (Vector xs) = listToVector $ zipWith ($) (A.elems fs) (A.elems xs)

instance (KnownNat n, Num a) => Num (Vector n a) where
    (+) = liftA2 (+)
    (*) = liftA2 (*)
    (-) = liftA2 (-)
    abs = fmap abs
    signum = fmap signum
    fromInteger = pure . fromInteger

-- | Creates an identity matrix
identity :: forall n a. (KnownNat n, Num a) => Matrix n n a
identity = Matrix $ A.array ((0, 0), (dim - 1, dim - 1)) [((i, j), diag i j) | i <- [0 .. dim - 1], j <- [0 .. dim - 1]]
  where
    dim = natVal (Proxy :: Proxy n)
    diag x y = if x == y then 1 else 0

-- | Creates an arbitrary matrix given a list of elements
listToMatrix :: forall m n a. (KnownNat m, KnownNat n) => [a] -> Matrix m n a
listToMatrix ls = Matrix $ A.listArray ((0, 0), (m' - 1, n' - 1)) ls
  where
    m' = natVal (Proxy :: Proxy m)
    n' = natVal (Proxy :: Proxy n)

-- | Creates an arbitrary vector given a list of elements
listToVector :: forall n a. (KnownNat n) => [a] -> Vector n a
listToVector ls = Vector $ A.listArray (0, n' - 1) ls
  where
    n' = natVal (Proxy :: Proxy n)

-- | Converts a vector of column vectors to a matrix (slow)
vectorsToMatrix :: forall m n a. (KnownNat m, KnownNat n) => Vector n (Vector m a) -> Matrix m n a
vectorsToMatrix (Vector arr) = Matrix $ A.array ((0, 0), (m' - 1, n' - 1)) [((r, c), e) | (c, Vector arr2) <- A.assocs arr, (r, e) <- A.assocs arr2]
  where
    m' = natVal (Proxy :: Proxy m)
    n' = natVal (Proxy :: Proxy n)

matrixToList :: Matrix m n a -> [a]
matrixToList (Matrix arr) = A.elems arr

vectorToList :: Vector n a -> [a]
vectorToList (Vector arr) = A.elems arr

unSingletonM :: Matrix 1 1 a -> a
unSingletonM (Matrix arr) = arr ! (0, 0)

unSingletonV :: Vector 1 a -> a
unSingletonV (Vector arr) = arr ! 0

vectorToPair :: Vector 2 a -> (a, a)
vectorToPair (Vector arr) = (arr ! 0, arr ! 1)

vectorToTriple :: Vector 3 a -> (a, a, a)
vectorToTriple (Vector arr) = (arr ! 0, arr ! 1, arr ! 2)

singletonV :: a -> Vector 1 a
singletonV x = Vector $ A.array (0, 0) [(0, x)]

pairToVector :: (a, a) -> Vector 2 a
pairToVector (x, y) = Vector $ A.array (0, 1) [(0, x), (1, y)]

tripleToVector :: (a, a, a) -> Vector 3 a
tripleToVector (x, y, z) = Vector $ A.array (0, 2) [(0, x), (1, y), (2, z)]

-- | Multiplies two matrices
matrixMult :: forall m n o a. (KnownNat m, KnownNat o, Num a) => Matrix m n a -> Matrix n o a -> Matrix m o a
matrixMult (Matrix a) (Matrix b) = Matrix $ A.array ((0, 0), (m' - 1, o' - 1)) [((i, j), sum $ zipWith (*) (getRow i a) (getCol j b)) | i <- [0 .. m' - 1], j <- [0 .. o' - 1]]
  where
    m' = natVal (Proxy :: Proxy m)
    o' = natVal (Proxy :: Proxy o)

-- | Multiples a matrix by a vector
matrixVectorMult :: forall m n a. (KnownNat m, Num a) => Matrix m n a -> Vector n a -> Vector m a
matrixVectorMult (Matrix a) (Vector v) = Vector $ A.array (0, m' - 1) [(i, sum $ zipWith (*) (getRow i a) (A.elems v)) | i <- [0 .. m' - 1]]
  where
    m' = natVal (Proxy :: Proxy m)

-- | Prints a matrix
printMatrix :: (Show a) => Matrix m n a -> IO ()
printMatrix (Matrix arr) = mapM_ (putStrLn . unwords . map show) $ [[arr ! (i, j) | j <- [startc .. endc]] | i <- [startr .. endr]]
  where
    ((startr, startc), (endr, endc)) = A.bounds arr

invert2x2 :: (Eq a, Fractional a) => Matrix 2 2 a -> Maybe (Matrix 2 2 a)
invert2x2 (Matrix arr)
    | det == 0 = Nothing
    | otherwise = Just $ listToMatrix $ (/ det) <$> [d, -b, -c, a]
  where
    det = det2x2 (Matrix arr)
    a = arr ! (0, 0)
    b = arr ! (0, 1)
    c = arr ! (1, 0)
    d = arr ! (1, 1)

invert3x3 :: (Eq a, Fractional a) => Matrix 3 3 a -> Maybe (Matrix 3 3 a)
invert3x3 (Matrix arr)
    | det == 0 = Nothing
    | otherwise =
        Just
            $ listToMatrix
            $ fmap (/ det)
            $ [(e * i - f * h), -(b * i - c * h), (b * f - c * e)]
                ++ [-(d * i - f * g), (a * i - c * g), -(a * f - c * d)]
                ++ [(d * h - e * g), -(a * h - b * g), (a * e - b * d)]
  where
    det = det3x3 (Matrix arr)
    a = arr ! (0, 0)
    b = arr ! (0, 1)
    c = arr ! (0, 2)
    d = arr ! (1, 0)
    e = arr ! (1, 1)
    f = arr ! (1, 2)
    g = arr ! (2, 0)
    h = arr ! (2, 1)
    i = arr ! (2, 2)

det2x2 :: (Num a) => Matrix 2 2 a -> a
det2x2 (Matrix arr) = a * d - b * c
  where
    a = arr ! (0, 0)
    b = arr ! (0, 1)
    c = arr ! (1, 0)
    d = arr ! (1, 1)

det3x3 :: (Num a) => Matrix 3 3 a -> a
det3x3 (Matrix arr) = a * (e * i - f * h) - b * (d * i - f * g) + c * (d * h - e * g)
  where
    a = arr ! (0, 0)
    b = arr ! (0, 1)
    c = arr ! (0, 2)
    d = arr ! (1, 0)
    e = arr ! (1, 1)
    f = arr ! (1, 2)
    g = arr ! (2, 0)
    h = arr ! (2, 1)
    i = arr ! (2, 2)

dot :: (Num a) => Vector n a -> Vector n a -> a
dot (Vector arr1) (Vector arr2) = sum $ zipWith (*) (A.elems arr1) (A.elems arr2)

-- | Gets all elements in a given row of a matrix
getRow :: Integer -> Matr a -> [a]
getRow n arr = map snd $ filter (\((a, _), _) -> a == n) $ A.assocs arr

-- | Gets all elements in a given column of a matrix
getCol :: Integer -> Matr a -> [a]
getCol n arr = map snd $ filter (\((_, b), _) -> b == n) $ A.assocs arr
