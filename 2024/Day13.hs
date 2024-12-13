module Day13 (day13) where

import qualified Control.Applicative.Combinators as P
import Data.Maybe (fromJust, mapMaybe)
import Data.Ratio (denominator, numerator)
import qualified Parser as P

type Crane = (Matr2 Rational, Vec2 Rational)

data Vec2 a = Vec2 a a
    deriving (Eq, Show, Functor, Foldable, Traversable)

instance Applicative Vec2 where
    pure x = Vec2 x x
    (Vec2 f g) <*> (Vec2 x y) = Vec2 (f x) (g y)

instance (Num a) => Num (Vec2 a) where
    (+) = liftA2 (+)
    (*) = liftA2 (*)
    (-) = liftA2 (-)
    abs = fmap abs
    signum = fmap signum
    fromInteger = pure . fromInteger

data Matr2 a = Matr2 a a a a
    deriving (Eq, Show, Functor)

day13 :: String -> IO ()
day13 contents = do
    let cranes = maybe (error "No parse") fst $ P.parse parse contents
    print $ sum $ mapMaybe (getCost . getLinearComb) $ cranes
    print $ sum $ mapMaybe (getCost . getLinearComb) $ partB cranes

partB :: [Crane] -> [Crane]
partB = map (\(x, p) -> (x, pure 10_000_000_000_000 + p))

parse :: P.Parser Maybe [Crane]
parse = P.sepBy crane (P.char '\n')
  where
    crane = [(vecsToMatr (a, b), p) | a <- buttonA, b <- buttonB, p <- prize]
    buttonA = P.string "Button A: " *> vec2 <* P.char '\n'
    buttonB = P.string "Button B: " *> vec2 <* P.char '\n'
    prize = P.string "Prize: " *> vec2 <* P.char '\n'
    vec2 = [Vec2 x y | x <- val 'X', _ <- P.string ", ", y <- val 'Y']
    val c = P.char c *> P.choice [P.char '+', P.char '='] *> (fromIntegral <$> P.nat)

vecsToMatr :: (Vec2 a, Vec2 a) -> Matr2 a
vecsToMatr (Vec2 x1 y1, Vec2 x2 y2) = Matr2 x1 x2 y1 y2

invMatr2 :: (Eq a, Fractional a) => Matr2 a -> Maybe (Matr2 a)
invMatr2 (Matr2 a b c d)
    | det == 0 = Nothing
    | otherwise = Just $ fmap (/ det) $ Matr2 d (-b) (-c) a
  where
    det = a * d - b * c

multMatrVec :: (Num a) => Matr2 a -> Vec2 a -> Vec2 a
multMatrVec (Matr2 a b c d) (Vec2 x y) = Vec2 (a * x + b * y) (c * x + d * y)

getLinearComb :: Crane -> Vec2 Rational
getLinearComb (matr, goal) = multMatrVec (fromJust $ invMatr2 matr) goal

getCost :: Vec2 Rational -> Maybe Integer
getCost v = (\(Vec2 x y) -> 3 * x + 1 * y) <$> traverse rationalAsInteger v

rationalAsInteger :: Rational -> Maybe Integer
rationalAsInteger x
    | denominator x == 1 = Just $ numerator x
    | otherwise = Nothing
