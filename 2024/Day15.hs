module Day15 (day15) where

import Data.Array (Array, (!))
import qualified Data.Array as A
import Data.List
import Data.Maybe
import Utils (getBounds, splitAtFirst)

type Pos = (Int, Int)
data Obj1 = Wall | Box | Empty
    deriving (Eq, Show)
data Obj2 = Wall' | LBox' | RBox' | Empty'
    deriving (Eq, Show)

day15 :: String -> IO ()
day15 contents = do
    let (grid', steps') = splitAtFirst "" $ lines contents
    let grid1 = processGrid partA grid'
    let grid2 = processGrid partB $ map doubleMap grid'
    let steps = processSteps $ concat steps'
    let pts1 = run grid1 steps
    let pts2 = run2 grid2 $ steps
    -- putStrLn $ getImage pts
    -- print $ getVal Box pts
    putStrLn $ getImage unPartA grid1
    putStrLn $ getImage unPartB pts2
    print $ getVal LBox' pts2

processGrid :: (Char -> a) -> [[Char]] -> (Pos, Array Pos a)
processGrid convert xss = (robotPos, mapped)
  where
    robotPos = head [(r, c) | (r, xs) <- zip [0 ..] xss, (c, x) <- zip [0 ..] xs, x == '@']
    mapped = A.listArray (getBounds xss) $ map convert $ concat xss

partA :: Char -> Obj1
partA = \case
    '#' -> Wall
    'O' -> Box
    _ -> Empty

partB :: Char -> Obj2
partB = \case
    '#' -> Wall'
    '[' -> LBox'
    ']' -> RBox'
    _ -> Empty'

doubleMap :: [Char] -> [Char]
doubleMap = concatMap convert
  where
    convert '#' = "##"
    convert 'O' = "[]"
    convert '.' = ".."
    convert '@' = "@."

processSteps :: [Char] -> [(Int, Int)]
processSteps = map getMovement
  where
    getMovement '^' = (-1, 0)
    getMovement 'v' = (1, 0)
    getMovement '<' = (0, -1)
    getMovement '>' = (0, 1)
    getMovement _ = error "illegal movement character"

run :: (Pos, Array Pos Obj1) -> [(Int, Int)] -> (Pos, Array Pos Obj1)
run (robotPos, mapped) [] = (robotPos, mapped)
run (robotPos@(r, c), mapped) ((dr, dc) : xs) = move
  where
    adjAt n = (r + dr * n, c + dc * n)
    adjs = takeWhile (\n -> mapped ! (adjAt n) == Box) [1 ..]
    move
        | mapped ! (adjAt 1) == Box && mapped ! (adjAt (last adjs + 1)) == Empty = run (adjAt 1, mapped A.// [(adjAt 1, Empty), (adjAt (last adjs + 1), Box)]) xs
        | mapped ! (adjAt 1) == Box = run (robotPos, mapped) xs
        | mapped ! (adjAt 1) == Wall = run (robotPos, mapped) xs
        | otherwise = run (adjAt 1, mapped) xs

run2 :: (Pos, Array Pos Obj2) -> [(Int, Int)] -> (Pos, Array Pos Obj2)
run2 (robotPos, mapped) [] = (robotPos, mapped)
run2 (robotPos@(r, c), mapped) ((dr, dc) : xs)
    | (dr, dc) == (0, 1) && mapped ! (adjAt 1) == LBox' && mapped ! (adjAt (last adjs + 1)) == Empty' = run2 (adjAt 1, mapped A.// ((adjAt 1, Empty') : zip (map adjAt [2 .. (last adjs + 1)]) (cycle [LBox', RBox']))) xs
    | (dr, dc) == (0, -1) && mapped ! (adjAt 1) == RBox' && mapped ! (adjAt (last adjs + 1)) == Empty' = run2 (adjAt 1, mapped A.// ((adjAt 1, Empty') : zip (map adjAt [2 .. (last adjs + 1)]) (cycle [RBox', LBox']))) xs
    | dc == 0 && mapped ! (adjAt 1) == LBox' && isValid (r + dr) (c, c + 1) /= Nothing = run2 (adjAt 1, mapped A.// (map (\(r', c') -> ((r', c'), Empty')) (fromJust $ isValid (r + dr) (c, c + 1)) ++ map (\(r', c') -> ((r' + dr, c'), mapped ! (r', c'))) (fromJust $ isValid (r + dr) (c, c + 1)))) xs
    | dc == 0 && mapped ! (adjAt 1) == RBox' && isValid (r + dr) (c - 1, c) /= Nothing = run2 (adjAt 1, mapped A.// (map (\(r', c') -> ((r', c'), Empty')) (fromJust $ isValid (r + dr) (c - 1, c)) ++ map (\(r', c') -> ((r' + dr, c'), mapped ! (r', c'))) (fromJust $ isValid (r + dr) (c - 1, c)))) xs
    | mapped ! (adjAt 1) == Empty' = run2 (adjAt 1, mapped) xs
    | otherwise = run2 (robotPos, mapped) xs
  where
    adjAt n = (r + dr * n, c + dc * n)
    adjs = takeWhile (\n -> mapped ! (adjAt n) `elem` [LBox', RBox']) [1 ..]
    isValid r' (c1, c2) = case (mapped ! (r' + dr, c1), mapped ! (r' + dr, c2)) of
        (Wall', _) -> Nothing
        (_, Wall') -> Nothing
        (Empty', Empty') -> Just [(r', c1), (r', c2)]
        (LBox', RBox') -> (++) <$> (Just [(r', c1), (r', c2)]) <*> isValid (r' + dr) (c1, c2)
        (RBox', LBox') -> (++) <$> (Just [(r', c1), (r', c2)]) <*> ((++) <$> isValid (r' + dr) (c1 - 1, c1) <*> isValid (r' + dr) (c2, c2 + 1))
        (RBox', Empty') -> (++) <$> (Just [(r', c1), (r', c2)]) <*> isValid (r' + dr) (c1 - 1, c1)
        (Empty', LBox') -> (++) <$> (Just [(r', c1), (r', c2)]) <*> isValid (r' + dr) (c2, c2 + 1)
        c -> error $ "inexhaustive: " ++ show c

getVal :: (Eq a) => a -> (Pos, Array Pos a) -> Int
getVal v (_, mapped) = sum $ map (\((r, c), x) -> if x == v then 100 * r + c else 0) $ A.assocs mapped

getImage :: (a -> Char) -> (Pos, Array Pos a) -> String
getImage convert (_, pts) = unlines [[convert (pts ! (r, c)) | c <- [minc .. maxc]] | r <- [minr .. maxr]]
  where
    ((minr, minc), (maxr, maxc)) = A.bounds pts

unPartA = \case
    Wall -> '#'
    Box -> 'O'
    Empty -> '.'

unPartB = \case
    Wall' -> '#'
    LBox' -> '['
    RBox' -> ']'
    Empty' -> '.'
