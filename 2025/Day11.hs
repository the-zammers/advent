module Day11 (day11) where

import qualified Data.Map as M
import qualified Parser as P

type Graph a = M.Map a [a]

day11 :: String -> IO ()
day11 contents = do
    let graph = M.insert "out" [] $ P.parseMaybe parser contents
    print $ partA graph
    print $ partB graph

parser :: P.Parser Maybe (Graph String)
parser = M.fromList <$> P.endBy [(name, rest) | name <- P.word, _ <- P.string ": ", rest <- P.sepBy P.word (P.char ' ')] (P.char '\n')

partA, partB :: Graph String -> Maybe Integer
partA graph =
    guardMaybe (all (`M.member` graph) ["you", "out"])
        $ countPaths graph "you" "out"
partB graph =
    guardMaybe (all (`M.member` graph) ["svr", "fft", "dac", "out"])
        $ countPathsThrough graph ["svr", "fft", "dac", "out"]
            + countPathsThrough graph ["svr", "dac", "fft", "out"]

countPathsThrough :: (Ord a) => Graph a -> [a] -> Integer
countPathsThrough _ [] = product []
countPathsThrough graph (x : xs) = product $ zipWith (countPaths graph) (x : xs) xs

countPaths :: (Ord a) => Graph a -> a -> a -> Integer
countPaths graph start end = go start
  where
    memo = M.mapWithKey (const . go) graph
    go curr
        | curr == end = 1
        | otherwise = sum $ map (memo M.!) $ graph M.! curr

guardMaybe :: Bool -> a -> Maybe a
guardMaybe = \case True -> Just; False -> const Nothing
