{-# LANGUAGE DataKinds #-}

module Day06 (day06) where

import Common
import Data.Bifunctor (Bifunctor (..))
import Data.Foldable (traverse_)
import Utils (rationalAsInteger)

import Data.Map qualified as M
import Debug.Trace qualified as Debug
import LinAlg qualified as Alg
import Parser qualified as P
import State qualified as S

{- types -}

data IsTest = IsTest | IsNotTest

-- hate this representation: everything has 2-4 edges, and the graph is undirected
type Graph = M.Map LightId [LightId]

type LightId = Int
type Coord = (Int, Int)
type GridSideLength = Int

{- main -}

-- horrendous right now: the solvers duplicate the really hard work, and the total runtime comes out to just about double what it would take to only call toGrid once
day06' :: Solution Graph LightId Graph (Maybe Coord)
day06' =
    Solution
        { parserA = parser
        , parserB = parser
        , solverA = partAWrapper
        , solverB = partBWrapper IsNotTest
        }

day06 :: String -> IO ()
day06 contents = do
    print $ day06'.solverA $ P.parseMaybe day06'.parserA contents
    print $ day06'.solverB $ P.parseMaybe day06'.parserA contents

parser :: P.Parser Maybe (M.Map LightId [LightId])
parser = toGraph <$> P.endBy eachLine (P.char '\n')
  where
    eachLine = [(l, rs) | l <- P.nat @Int, _ <- P.char '-', rs <- P.sepBy P.nat (P.char ',')]
    toGraph = M.fromListWith (++) . concatMap (\(l, rs) -> (l, rs) : ((,[l]) <$> rs))

partAWrapper :: Graph -> LightId
partAWrapper graph = partA (sidelen, fromCoord)
  where
    (sidelen, fromCoord, _toCoord) = toGrid graph
partBWrapper :: IsTest -> Graph -> Maybe Coord
partBWrapper isTest graph = partB isTest toCoord
  where
    (_sidelen, _fromCoord, toCoord) = toGrid graph

{- the big one -}

type MemoFromCoord = M.Map Coord LightId
type MemoToCoord = M.Map LightId Coord
type Memos = (MemoFromCoord, MemoToCoord)

-- turns a graph into a bijection between (some subset of) coordinates and light IDs
-- definitely a space leak
toGrid :: Graph -> (GridSideLength, Coord -> LightId, LightId -> Coord)
toGrid graph =
    let coords = liftA2 (,) [0 .. size - 1] [0 .. size - 1]
        ((), (fromCoord, toCoord)) =
            S.runState (traverse_ helper coords) (M.empty, M.empty)
     in (size, (fromCoord M.!), (toCoord M.!))
  where
    size :: GridSideLength
    size = ceiling . Debug.traceShowId . sqrt @Double $ fromIntegral . M.size $ graph

    helper :: Coord -> S.State Memos LightId
    helper coord =
        orElseM
            ( do
                -- first attempts to access cached value
                (memoA, _) <- S.fetch @_ @Memos
                pure $ memoA M.!? coord
            )
            ( do
                -- otherwise, properly calculates
                above <- traverse @Maybe helper $ goUp coord
                left <- traverse @Maybe helper $ goLeft coord
                possibles <- availableCollection coord
                let possibles' = M.filter (neighborsAllOf [above, left]) possibles
                let x = case M.lookupMax possibles' of -- grab an arbitrary option
                        Just (k, _) -> k
                        Nothing -> error "No valid neighbors! It'd be really nice if this function could backtrack..."
                _ <- S.update $ updateMemo coord x
                pure x
            )

    goUp, goLeft :: Coord -> Maybe Coord
    goUp (_x, 0) = Nothing
    goUp (x, y) = Just (x, y - 1)
    goLeft (0, _y) = Nothing
    goLeft (x, y) = Just (x - 1, y)

    availableCollection :: Coord -> S.State Memos (M.Map LightId [LightId])
    availableCollection (x, y) =
        case (x == 0 || x == size - 1, y == 0 || y == size - 1) of
            (True, True) -> corners
            (True, False) -> edges
            (False, True) -> edges
            (False, False) -> others
      where
        corners = filterAlreadyMemoized $ M.filter ((== 2) . length) graph
        edges = filterAlreadyMemoized $ M.filter ((== 3) . length) graph
        others = filterAlreadyMemoized $ M.filter ((== 4) . length) graph
        filterAlreadyMemoized xs = do
            (_, memoB) <- S.fetch @_ @Memos
            pure $ M.filterKeys (`M.notMember` memoB) xs

    neighborsAllOf :: (Eq a) => [Maybe a] -> [a] -> Bool
    neighborsAllOf xs neighbors = all (maybe True (`elem` neighbors)) xs

    updateMemo :: Coord -> LightId -> (Memos -> Memos)
    updateMemo coord val (memoA, memoB) =
        (M.insert coord val memoA, M.insert val coord memoB)

{- tiny little part A -}

partA :: (GridSideLength, Coord -> a) -> a
partA (sideLength, fromCoord) = fromCoord (sideLength `div` 2, sideLength `div` 2)

{- main idea for part B:
    there exists a matrix A such that
      [ x1 ]   [ 47 ]    [ x2 ]   [ 59 ]    [ x3 ]   [ 56 ]    [ x2026 ]
    A [ y1 ] = [ 30 ], A [ y2 ] = [ 29 ], A [ y3 ] = [ 35 ], A [ y2026 ] = GOAL
      [  1 ]             [  1 ]             [  1 ]             [     1 ]
    so we have
             [ x2026 ]
    GOAL = A [ y2026 ]
             [     1 ]
             [ x1 x2 x3 ] [ x1 x2 x3 ]^-1 [ x2026 ]
         = A [ y1 y2 y3 ] [ y1 y2 y3 ]    [ y2026 ]
             [  1  1  1 ] [  1  1  1 ]    [     1 ]
           [ 47 59 56 ] [ x1 x2 x3 ]^-1 [ x2026 ]
         = [ 30 29 35 ] [ y1 y2 y3 ]    [ y2026 ]
                        [  1  1  1 ]    [     1 ]
    it's not guaranteed that we can invert that matrix, but our puzzle inputs are generous (define a solvable puzzle)
-}

partB :: (Real a) => IsTest -> (a -> Coord) -> Maybe Coord
partB isTest toCoord = do
    invMatrix <- Alg.invert3x3 matrix
    let ret = Alg.matrixVectorMult matrix2 $ Alg.matrixVectorMult invMatrix rhs
    finalConversion ret
  where
    toCoord' = bimap toRational toRational . toCoord
    finalConversion :: Alg.Vector 2 Rational -> Maybe Coord
    finalConversion = fmap (Alg.vectorToPair . fmap fromInteger) . traverse rationalAsInteger
    augment :: (Num c) => (a, b) -> (a, b, c)
    augment (a, b) = (a, b, 1)

    matrix :: Alg.Matrix 3 3 Rational
    matrix =
        let (x1, y1) = toCoord' 1
            (x2, y2) = toCoord' 2
            (x3, y3) = toCoord' 3
         in (Alg.listToMatrix . concat)
                [ [x1, x2, x3]
                , [y1, y2, y3]
                , [1, 1, 1]
                ]
    rhs :: Alg.Vector 3 Rational
    rhs = case isTest of
        IsTest ->
            Alg.tripleToVector $ augment $ toCoord' 7
        IsNotTest ->
            Alg.tripleToVector $ augment $ toCoord' 2026
    matrix2 :: Alg.Matrix 2 3 Rational
    matrix2 = case isTest of
        IsTest ->
            (Alg.listToMatrix . concat)
                [ [11, 10, 12]
                , [20, 22, 20]
                ]
        IsNotTest ->
            (Alg.listToMatrix . concat)
                [ [47, 29, 56]
                , [30, 59, 35]
                ]

{- combinators -}

orElseM :: (Monad m) => m (Maybe a) -> m a -> m a
orElseM x z = maybe z pure =<< x
