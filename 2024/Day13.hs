{-# LANGUAGE DataKinds #-}

module Day13 (day13) where

import Control.Monad (guard, (<=<))
import qualified Control.Monad.Combinators as P
import Data.Maybe (mapMaybe)
import Data.Ratio (denominator, numerator)
import qualified Matrix as M
import qualified Parser as P

-- Each claw machine defines a 2x2 matrix with columns of the two
-- button-associated vectors and a vector with the goal
type ClawMachine = (M.Matrix 2 2 Rational, M.Vector 2 Rational)

day13 :: String -> IO ()
day13 contents = do
    let claws = maybe (error "No parse") fst $ P.parse arcadeParser contents
    print $ sum $ map getCost $ mapMaybe (isPossible <=< solve) $ claws
    print $ sum $ map getCost $ mapMaybe (isPossible <=< solve) $ partB claws

partB :: [ClawMachine] -> [ClawMachine]
partB = map (\(m, v) -> (m, pure 10_000_000_000_000 + v))

arcadeParser :: P.Parser Maybe [ClawMachine]
arcadeParser = P.sepBy claw (P.char '\n')
  where
    claw = [(M.vectorsToMatrix $ M.listToVector [a, b], p) | a <- buttonA, b <- buttonB, p <- prize]
    buttonA = P.string "Button A: " *> vec2 <* P.char '\n'
    buttonB = P.string "Button B: " *> vec2 <* P.char '\n'
    prize = P.string "Prize: " *> vec2 <* P.char '\n'
    vec2 = [M.listToVector [x, y] | x <- val 'X', _ <- P.string ", ", y <- val 'Y']
    val c = P.char c *> P.choice [P.char '+', P.char '='] *> (fromIntegral <$> P.nat)

-- Solve for x in Ax = v
-- None of the input claw machines actually fail getting inverted (their determinants are all /=0) but just in case
solve :: ClawMachine -> Maybe (M.Vector 2 Rational)
solve (m, v) = flip M.matrixVectorMult v <$> M.invert2x2 m

isPossible :: M.Vector n Rational -> Maybe (M.Vector n Integer)
isPossible = traverse rationalAsInteger
  where
    rationalAsInteger x = guard (denominator x == 1) *> pure (numerator x)

getCost :: M.Vector 2 Integer -> Integer
getCost = M.unSingletonV . M.matrixVectorMult costMatrix
  where
    costMatrix = M.listToMatrix [3, 1] :: M.Matrix 1 2 Integer
