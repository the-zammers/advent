module Day10 (day10) where

import Control.Monad (guard)
import Data.List (subsequences)
import Data.Maybe (fromJust, mapMaybe)
import ListUtils (minimumMaybe)
import qualified Parser as P

type Lights = [Int]
type Button = [Int]
type Joltages = [Int]

day10 :: String -> IO ()
day10 contents = do
    let state = maybe (error "no parse") fst $ P.parse parser contents
    let partA = map (\(lights, buttons, _) -> solveA buttons lights) state
    let partB = map (\(_, buttons, joltages) -> solveB buttons joltages) state
    print $ sum partA
    print $ sum partB

parser :: P.Parser Maybe [(Lights, [Button], [Int])]
parser = P.endBy oneLine (P.char '\n')
  where
    oneLine = [(l, bs, s) | l <- lights, _ <- P.whitespace, bs <- P.sepBy (button (length l)) P.whitespace, _ <- P.whitespace, s <- ending]
    lights :: P.Parser Maybe Lights
    lights = P.char '[' *> P.many light <* P.char ']'
    light = P.dictWith P.char [('.', 0), ('#', 1)]
    button :: Int -> P.Parser Maybe Button
    button len = fmap (mkArray2 len) $ P.char '(' *> P.sepBy P.nat (P.char ',') <* P.char ')'
    mkArray2 len ls = map (\n -> if n `elem` ls then 1 else 0) [0 .. len - 1]
    ending :: P.Parser Maybe [Int]
    ending = P.char '{' *> P.sepBy P.nat (P.char ',') <* P.char '}'

solveA :: [Button] -> Lights -> Int
solveA buttons = minimum . map fst . waysToReach buttons

solveB :: [Button] -> Joltages -> Int
solveB buttons = fromJust . go
  where
    go :: Joltages -> Maybe Int
    go joltages
        | all (== 0) joltages = Just 0
        | otherwise = minimumMaybe $ map (uncurry (+)) $ mapMaybe (\(len, presses) -> sequenceA (len, continue presses)) $ waysToReach buttons joltageParity
      where
        joltageParity = map (`mod` 2) $ joltages
        getNext :: [Button] -> Maybe Joltages
        getNext presses = do
            let change = foldr (zipWith (+)) (0 <$ joltages) presses
            let remaining = zipWith (-) joltages change
            let halfTarget = map (`div` 2) remaining
            guard (all (>= 0) remaining)
            pure $ halfTarget
        continue :: [Button] -> Maybe Int
        continue presses = fmap (* 2) $ go =<< getNext presses

waysToReach :: [Button] -> Lights -> [(Int, [Button])]
waysToReach buttons lights = map (\x -> (length x, x)) $ filter (all (\x -> x `mod` 2 == 0) . foldr (zipWith (+)) lights) $ subsequences buttons
