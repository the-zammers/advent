module Day12 (day12) where

import qualified Parser as P

type Shape = [[Char]]

day12 :: String -> IO ()
day12 contents = do
    let (_shapes, regions) = P.parseMaybe parser contents
    print $ length $ filter (uncurry naiveCheck) $ regions

parser :: P.Parser Maybe ([Shape], [((Int, Int), [Int])])
parser =
    (,)
        <$> P.many (P.nat @Int *> P.string ":\n" *> shape <* P.char '\n')
        <*> P.many ((,) <$> bounds <* P.string ": " <*> counts <* P.char '\n')
  where
    shape = P.replicateM 3 (P.replicateM 3 pip <* P.char '\n')
    pip = P.char '#' P.<|> P.char '.'
    bounds = [(w, l) | w <- P.nat @Int, _ <- P.char 'x', l <- P.nat @Int]
    counts = P.sepBy (P.nat @Int) (P.char ' ')

naiveCheck :: (Int, Int) -> [Int] -> Bool
naiveCheck bounds counts = maximumTiles >= sum counts
  where
    maximumTiles = (fst bounds `div` 3) * (snd bounds `div` 3)

{-
getRotations :: Shape -> [Shape]
getRotations x = nub [(id) x, (map reverse . transpose) x, (map reverse . reverse) x, (reverse . transpose) x, (map reverse) x, (reverse) x, (map reverse . reverse . transpose) x, (transpose) x]

getPlacements :: (Int, Int) -> [(Int, Int)]
getPlacements (r, c) = (,) <$> [0 .. r - 3] <*> [0 .. c - 3]

createMatrix :: (Int, Int) -> [(Int, [Shape])] -> A.Array (Int, Int) Int
createMatrix size shapes =
    where
        cols = fst size * snd size
        rows =
-}
