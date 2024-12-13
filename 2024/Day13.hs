{-# LANGUAGE DeriveFunctor #-}

module Day13 (day13) where

import qualified Control.Applicative.Combinators as P
import qualified Parser as P

type Pos = Vec2 Int
data Vec2 a = Vec2 a a
    deriving (Eq, Show, Functor)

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

day13 :: String -> IO ()
day13 contents = do
    let processed = maybe (error "No parse") fst $ P.parse parse contents
    print $ sum $ map getCost $ filter isValid $ map getLinearComb processed
    print $ sum $ map getCost $ filter isValid $ map getLinearComb $ map partB processed

parse :: P.Parser Maybe [(Pos, Pos, Pos)]
parse = P.sepBy crane (P.string "\n")
  where
    crane = [(a, b, p) | a <- buttonA, b <- buttonB, p <- prize]
    buttonA = [Vec2 x y | _ <- P.string "Button A: X+", x <- P.nat, _ <- P.string ", Y+", y <- P.nat, _ <- P.char '\n']
    buttonB = [Vec2 x y | _ <- P.string "Button B: X+", x <- P.nat, _ <- P.string ", Y+", y <- P.nat, _ <- P.char '\n']
    prize = [Vec2 x y | _ <- P.string "Prize: X=", x <- P.nat, _ <- P.string ", Y=", y <- P.nat, _ <- P.char '\n']

-- getLinearComb :: (Pos, Pos, Pos) -> (Double, Double)
getLinearComb (Vec2 ux uy, Vec2 vx vy, Vec2 zx zy) = mult (invert2x2 matr2x2) vec2x1
  where
    matr2x2 :: [Rational]
    matr2x2 = fmap fromIntegral [ux, vx, uy, vy]
    vec2x1 = fmap fromIntegral [zx, zy]
    invert2x2 [a, b, c, d] = fmap (/ (a * d - b * c)) [d, -b, -c, a]
    mult [a, b, c, d] [x, y] = [a * x + b * y, c * x + d * y]

isValid [x, y] = x == fromIntegral (round x) && y == fromIntegral (round y)

getCost [x, y] = round x * 3 + round y * 1

partB (a, b, p) = (a, b, Vec2 10000000000000 10000000000000 + p)
