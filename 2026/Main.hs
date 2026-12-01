module Main (main) where

import Control.Applicative (Alternative (..))
import Data.List (intercalate)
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
import Numeric.Natural
import qualified Parser as P
import System.Environment (getArgs)

{- helpers -}

pad :: Int -> String -> String
pad n s = replicate (n - length s) '0' ++ s

liftMaybe :: (Alternative f) => Maybe a -> f a
liftMaybe = maybe empty pure

{- finite numbers -}

type data Nat = Z | S Nat
data SNat (n :: Nat) where
    SZ :: SNat Z
    SS :: SNat n -> SNat (S n)

data Fin (n :: Nat) where
    FinZ :: Fin (S n)
    FinS :: Fin n -> Fin (S n)
data Vec (n :: Nat) a where
    VecNil :: Vec Z a
    (:>) :: a -> Vec n a -> Vec (S n) a
infixr 5 :>

index :: Fin n -> Vec n a -> a
index FinZ (x :> _) = x
index (FinS i) (_ :> xs) = index i xs

finiteToNatural :: Fin n -> Natural
finiteToNatural FinZ = 0
finiteToNatural (FinS i) = 1 + finiteToNatural i

naturalToFinite :: SNat n -> Natural -> Maybe (Fin n)
naturalToFinite SZ _ = Nothing
naturalToFinite (SS _) 0 = Just FinZ
naturalToFinite (SS n) x = FinS <$> naturalToFinite n (x - 1)

{- actual Advent of Code -}

type Twelve = S (S (S (S (S (S (S (S (S (S (S (S Z)))))))))))
type Day = Fin Twelve
twelve :: SNat Twelve
twelve = SS (SS (SS (SS (SS (SS (SS (SS (SS (SS (SS (SS SZ)))))))))))
dayFunctions :: Vec Twelve (String -> IO ())
dayFunctions =
    day01
        :> day02
        :> day03
        :> day04
        :> day05
        :> day06
        :> day07
        :> day08
        :> day09
        :> day10
        :> day11
        :> day12
        :> VecNil

main :: IO ()
main = mapM_ run =<< getArgs

run :: String -> IO ()
run s =
    let (day, suffix) = parseFileToRun s
        path = dayToPath 2026 day suffix
     in do
            putStrLn (dayToHeading day path)
            index day dayFunctions =<< readFile path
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
        liftMaybe $ if n == 0 then Nothing else naturalToFinite twelve (n - 1)
    suffix = P.char '-' *> P.many P.item

dayToPath :: Integer -> Day -> Maybe String -> String
dayToPath year day suffix =
    let day' = "day" ++ pad 2 (show (1 + finiteToNatural day))
        end = case suffix of
            Nothing -> [day' ++ ".txt"]
            Just suffix' -> [day', suffix' ++ ".txt"]
     in intercalate "/" $ "data" : show year : end

dayToHeading :: Day -> String -> String
dayToHeading day path = "Day " ++ show (1 + finiteToNatural day) ++ " (" ++ path ++ "):"
