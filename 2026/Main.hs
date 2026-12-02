{-# LANGUAGE DataKinds #-}

module Main (main) where

import Control.Applicative (Alternative (..))
import Data.List (intercalate)
import Data.Proxy (Proxy (..))
import Day01 (day01)
import Day02 (day02)
import Day03 (day03)
import Day04 (day04)
import Day05 (day05)
import Day06 (day06)
import Day07 (day07)
import Day08 (day08)
import Day09 (day09)
import Day10 (day10)
import Day11 (day11)
import Day12 (day12)
import qualified Finite as F
import qualified Finite.TypeLits as F
import Numeric.Natural
import qualified Parser as P
import System.Environment (getArgs)

{- helpers -}

pad :: Int -> String -> String
pad n s = replicate (n - length s) '0' ++ s

liftMaybe :: (Alternative f) => Maybe a -> f a
liftMaybe = maybe empty pure

{- actual Advent of Code -}

type Twelve = F.ConvertNat 12
type Day = F.Fin Twelve
stwelve :: F.SNat Twelve
stwelve = F.sing
dayFunctions :: F.Vec Twelve (String -> IO ())
dayFunctions =
    day01
        F.:> day02
        F.:> day03
        F.:> day04
        F.:> day05
        F.:> day06
        F.:> day07
        F.:> day08
        F.:> day09
        F.:> day10
        F.:> day11
        F.:> day12
        F.:> F.VecNil

main :: IO ()
main = mapM_ run =<< getArgs

run :: String -> IO ()
run s =
    let (day, suffix) = parseFileToRun s
        path = dayToPath 2026 day suffix
     in do
            putStrLn (dayToHeading day path)
            (dayFunctions F.! day) =<< readFile path
            putStrLn ""

parseFileToRun :: String -> (Day, Maybe String)
parseFileToRun s = case P.parse parser s of
    Nothing -> error $ "invalid file to run: " ++ s
    Just (x, "") -> x
    Just (_, _ : _) -> error $ "invalid file to run: " ++ s
  where
    parser :: P.Parser Maybe (Day, Maybe String)
    parser = [(x, y) | x <- day, y <- P.optional suffix]
    day = do
        n <- P.nat @Natural
        liftMaybe $ case n of
            0 -> Nothing
            _ -> F.naturalToFinite stwelve (n - 1)
    suffix = P.char '-' *> P.many P.item

dayToPath :: Integer -> Day -> Maybe String -> String
dayToPath year day suffix =
    let day' = "day" ++ pad 2 (show (1 + F.finiteToNatural day))
        end = case suffix of
            Nothing -> [day' ++ ".txt"]
            Just suffix' -> [day', suffix' ++ ".txt"]
     in intercalate "/" $ "data" : show year : end

dayToHeading :: Day -> String -> String
dayToHeading day path = "Day " ++ show (1 + F.finiteToNatural day) ++ " (" ++ path ++ "):"
