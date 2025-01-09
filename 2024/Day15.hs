module Day15 (day15) where

import Data.Array (Array, Ix, (!))
import qualified Data.Array as A
import Data.Bifunctor (bimap)
import Data.Foldable (foldl')
import Data.Maybe (listToMaybe)
import ListUtils (getBounds, search, splitAtFirst)

data MapObject a = Box a | Wall | Empty
    deriving (Eq)

type Obj1 = MapObject ()
type Obj2 = MapObject (Either () ())
type Validator a = Array Pos a -> Pos -> Pos -> Maybe [Pos]

data Vec2 a = Vec2 a a
    deriving (Eq, Ord, Ix, Functor)
type Pos = Vec2 Int

instance Applicative Vec2 where
    pure x = Vec2 x x
    (Vec2 f g) <*> (Vec2 x y) = Vec2 (f x) (g y)

instance (Num a) => Num (Vec2 a) where
    (+) = liftA2 (+)
    (*) = liftA2 (*)
    (-) = liftA2 (-)
    abs = fmap abs
    signum = fmap signum
    fromInteger = pure . fromInteger

day15 :: String -> IO ()
day15 contents = do
    let (grid, steps) = fmap (processSteps . concat) $ splitAtFirst "" $ lines contents

    let pts1 = run isValidA (processGrid partA grid) $ steps
    -- putStrLn $ getImage unPartA pts1
    print $ getVal (Box ()) pts1

    let pts2 = run isValidB (processGrid partB $ doubleMap <$> grid) $ steps
    -- putStrLn $ getImage unPartB pts2
    print $ getVal (Box (Left ())) pts2

processGrid :: (Char -> a) -> [[Char]] -> (Pos, Array Pos a)
processGrid convert xss = (robotPos, mapped)
  where
    robotPos = maybe (error "No robot initial position found") (uncurry Vec2 . fst) $ listToMaybe $ search (== '@') xss
    mapped = A.listArray (bimap (uncurry Vec2) (uncurry Vec2) $ getBounds xss) $ map convert $ concat xss

partA :: Char -> Obj1
partA = \case '#' -> Wall; 'O' -> Box (); _ -> Empty

partB :: Char -> Obj2
partB = \case '#' -> Wall; '[' -> Box (Left ()); ']' -> Box (Right ()); _ -> Empty

doubleMap :: [Char] -> [Char]
doubleMap = concatMap $ \case '#' -> "##"; 'O' -> "[]"; '.' -> ".."; '@' -> "@."; _ -> error "Illegal character in map input"

processSteps :: [Char] -> [Pos]
processSteps = map $ \case '^' -> Vec2 (-1) 0; 'v' -> Vec2 1 0; '<' -> Vec2 0 (-1); '>' -> Vec2 0 1; _ -> error "Illegal character in movement list input"

run :: Validator (MapObject a) -> (Pos, Array Pos (MapObject a)) -> [Pos] -> (Pos, Array Pos (MapObject a))
run validator = foldl' move
  where
    move (robotPos, mapped) dp = case mapped ! (robotPos + dp) of
        Empty ->
            (robotPos + dp, mapped)
        Wall ->
            (robotPos, mapped)
        Box _ ->
            maybe (robotPos, mapped) (\ps -> (robotPos + dp, mapped A.// (uncurry (++) $ unzip $ map (\p -> ((p, Empty), (p + dp, mapped ! p))) ps))) $ validator mapped dp $ robotPos

isValidA :: Validator Obj1
isValidA mapped dp = sequenceA . reverse . go
  where
    go pt = case mapped ! (pt + dp) of
        Wall -> [Nothing]
        Empty -> [Just pt]
        Box () -> Just pt : go (pt + dp)

isValidB :: Validator Obj2
isValidB mapped dp = sequenceA . go
  where
    isHorizontal = dp * Vec2 1 0 == Vec2 0 0
    go pt = case (mapped ! (pt + dp)) of
        Wall -> [Nothing]
        Empty -> [Just pt]
        Box (Left ()) -> Just pt : go (pt + dp) ++ (if isHorizontal then [] else go (Vec2 0 1 + pt + dp))
        Box (Right ()) -> Just pt : go (pt + dp) ++ (if isHorizontal then [] else go (Vec2 0 (-1) + pt + dp))

getVal :: (Eq a) => a -> (Pos, Array Pos a) -> Int
getVal v (_, mapped) = sum $ map (\(Vec2 r c, x) -> if x == v then 100 * r + c else 0) $ A.assocs mapped

{-
getImage :: (a -> Char) -> (Pos, Array Pos a) -> String
getImage convert (_, pts) = unlines [[convert (pts ! (Vec2 r c)) | c <- [minc .. maxc]] | r <- [minr .. maxr]]
  where
    (Vec2 minr minc, Vec2 maxr maxc) = A.bounds pts

unPartA :: Obj1 -> Char
unPartA = \case
    Wall -> '#'
    Empty -> '.'
    Box () -> 'O'

unPartB :: Obj2 -> Char
unPartB = \case
    Wall -> '#'
    Empty -> '.'
    Box (Left ()) -> '['
    Box (Right ()) -> ']'
-}
