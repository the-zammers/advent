module Day18 (day18) where

import qualified Data.Array.IArray as A
import qualified Pathing as Path
import Utils (binarySearch)

day18 :: String -> IO ()
day18 contents = do
    let coords = (read @(Integer, Integer) . \s -> "(" ++ s ++ ")") <$> lines contents
    maybe (error "no valid path") print $ getPath 70 $ take 1024 coords
    let takeToFail = binarySearch ((== Nothing) . getPath 70 . flip take coords) (0, length coords)
    print $ coords !! (takeToFail - 1)

getPath :: Integer -> [(Integer, Integer)] -> Maybe Integer
getPath size list = Path.distanceBetween graph (0, 0) (size, size)
  where
    arr :: A.Array (Integer, Integer) Bool
    arr = A.array ((0, 0), (size, size)) [((x, y), notElem (x, y) list) | x <- [0 .. size], y <- [0 .. size]]
    adjs (x, y) = [(p', 1) | p' <- [(x - 1, y), (x + 1, y), (x, y - 1), (x, y + 1)], arr A.!? p' == Just True]
    graph = Path.genGraph adjs [p | (p, clear) <- A.assocs arr, clear]
