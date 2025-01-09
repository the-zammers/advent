module Day14 (day14) where

import ListUtils (minimumOn)
import qualified Parser as P

type Bounds = (Integer, Integer)
type Pos = (Integer, Integer)
type Vel = (Integer, Integer)

day14 :: String -> IO ()
day14 contents = do
    let bounds = (101, 103)
    putStrLn $ "Using bounds " ++ show bounds ++ ": use (11, 7) for example and (101, 103) for actual run"

    let processed = maybe (error "No parse") fst $ P.parse parser contents
    print $ getScore bounds $ advance bounds 100 processed
    print $ minimumOn (\n -> getScore bounds $ advance bounds n processed) [0 .. fst bounds * snd bounds - 1]

parser :: P.Parser Maybe [(Pos, Vel)]
parser = P.endBy robot (P.char '\n')
  where
    robot = [(p, v) | p <- vector 'p', _ <- P.char ' ', v <- vector 'v']
    vector c = [(fromIntegral x, fromIntegral y) | _ <- P.char c, _ <- P.char '=', x <- P.int, _ <- P.char ',', y <- P.int]

advance :: Bounds -> Integer -> [(Pos, Vel)] -> [Pos]
advance (maxX, maxY) n = map getPosition
  where
    getPosition ((px, py), (vx, vy)) = ((px + n * vx) `mod` maxX, (py + n * vy) `mod` maxY)

getScore :: Bounds -> [Pos] -> Integer
getScore (maxX, maxY) = go (0, 0, 0, 0)
  where
    go (tl, tr, bl, br) [] = tl * tr * bl * br
    go (tl, tr, bl, br) ((x, y) : ps)
        | x < midX && y < midY = go (1 + tl, tr, bl, br) ps
        | x > midX && y < midY = go (tl, 1 + tr, bl, br) ps
        | x < midX && y > midY = go (tl, tr, 1 + bl, br) ps
        | x > midX && y > midY = go (tl, tr, bl, 1 + br) ps
        | otherwise = go (tl, tr, bl, br) ps
    midX = maxX `div` 2
    midY = maxY `div` 2

{-
getImage :: Bounds -> [Pos] -> String
getImage (maxX, maxY) pts = unlines [concat [if (x, y) `elem` pts then "██" else "  " | x <- [0 .. maxX]] | y <- [0 .. maxY]]
-}
