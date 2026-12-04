{-# LANGUAGE DataKinds #-}

module Main (main) where

import Data.Bifunctor (bimap)
import Data.Either (partitionEithers)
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
import ListUtils (groupAllWith2)
import Numeric.Natural (Natural, minusNaturalMaybe)
import System.Environment (getArgs)

import qualified Data.List.NonEmpty as NE
import qualified Finite as F
import qualified Finite.TypeLits as F
import qualified Parser as P

type Twelve = F.ConvertNat 12
type Day = F.Fin Twelve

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
main = do
    parsed <- mapM (\path -> (path,) `composeHelper` parseHeader <$> readFile path) =<< getArgs
    case partitionEithers parsed of
        ([], successes) ->
            mapM_ printGroup $ groupAllWith2 id successes
        (fails, _) ->
            mapM_ printFailure fails
  where
    composeHelper :: (Functor f) => (b -> c) -> (a -> Either b (f b)) -> (a -> (Either c (f c)))
    composeHelper g f = bimap g (fmap g) . f
    printGroup :: (Day, NE.NonEmpty (FilePath, String)) -> IO ()
    printGroup (day, xs) = do
        putStrLn $ "[ Day " ++ show (1 + F.finiteToNatural day) ++ " ]"
        mapM_ (runTest day) xs
        putStrLn ""

runTest :: Day -> (FilePath, String) -> IO ()
runTest day (path, input) = do
    putStrLn $ path ++ ":"
    (dayFunctions F.! day) input

printFailure :: (FilePath, String) -> IO ()
printFailure (path, err) = do
    putStrLn $ "Failed to parse header of input file " ++ path ++ ":"
    putStrLn err

parseHeader :: String -> Either String (Day, String)
parseHeader contents = do
    (headerLine, rest) <-
        maybeToEither
            "File has no first line, and therefore no header."
            $ P.parse oneLine contents
    ((year, day, _answerA, _answerB), _comment) <-
        maybeToEither
            ( unlines
                [ "Malformed header: " ++ headerLine
                , "Remember, the header should include the year, day number, and answers."
                , "e.g. `[2026-2, Distance 17, \"the answer\"]`, `[2026-03 , - , 17]`, `[2026 - 11, ?, ?]`"
                ]
            )
            $ P.parse parser headerLine
    case year == 2026 of
        True -> Right ()
        False ->
            Left $ "File is for the year " ++ show year ++ ", but this program can only handle files from 2026."
    day' <-
        maybeToEither
            ("The header is for day " ++ show day ++ " of 2026, but Advent of Code 2026's days are numbered 1-12.")
            $ F.naturalToFinite F.sing =<< minusNaturalMaybe day 1
    pure (day', rest)
  where
    maybeToEither :: a -> Maybe b -> Either a b
    maybeToEither a = maybe (Left a) Right
    oneLine :: P.Parser Maybe String
    oneLine = P.manyTill P.item (P.char '\n')

data Answer = AnswerLiteral String | AnswerNewtype String Answer | AnswerUnknown | AnswerIrrelevant

parser :: P.Parser Maybe (Natural, Natural, Answer, Answer)
parser =
    [ (year, day, answerA, answerB)
    | _ <- padLeft $ P.char '['
    , year <- padLeft $ P.nat
    , _ <- padLeft $ P.char '-'
    , day <- padLeft $ P.nat
    , _ <- padLeft $ P.char ','
    , answerA <- padLeft $ answer
    , _ <- padLeft $ P.char ','
    , answerB <- padLeft $ answer
    , _ <- padLeft $ P.char ']'
    ]
  where
    answer :: P.Parser Maybe Answer
    answer =
        P.asum
            [ [AnswerNewtype t x | t <- P.typeIdent, _ <- P.some P.whitespace, x <- answer]
            , AnswerUnknown <$ P.char '?'
            , AnswerIrrelevant <$ P.char '-'
            , AnswerLiteral <$> P.removeBacktracking P.haskellLexeme
            ]
    padLeft :: P.Parser Maybe a -> P.Parser Maybe a
    padLeft = (P.many P.whitespace *>)
