{- INCOMPLETE: gave in and used a Z3 solver because I couldn't get part B
    it seems like every individual step is correct, but after Gaussian elimination X's positions turn out to not be pivot columns: definitely wrong but I can't track down *why*
        - only has one value in the column and it's not in the left-most position: back substitution doesn't help
    TODO: to debug/rewrite/relearn Gaussian elimination
-}
{-# OPTIONS_GHC -w #-}

module Day07 (day07) where

import Common
import Control.Monad (guard)
import Data.Bifunctor (Bifunctor (..))
import Data.Foldable (maximumBy)
import Data.Function (fix, on)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Ord (comparing)
import Data.Traversable (forM)

import Control.Monad.ST qualified as ST
import Data.Array.ST qualified as MA
import Data.Array.Unboxed qualified as A
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Lazy qualified as M
import Debug.Trace qualified as Debug
import Parser qualified as P
import State qualified as S

data Location
    = Exact Int Int
    | Relative Int Int String
    | Between String String
    deriving (Show)

locationParser :: P.Parser Maybe (String, Location)
locationParser = [(s, l) | s <- name, _ <- P.whitespace, _ <- P.string "is", _ <- P.whitespace, l <- subParser]
  where
    subParser :: P.Parser Maybe Location
    subParser =
        P.asum
            [ [Exact x y | _ <- P.string "at", _ <- P.whitespace, x <- P.nat, _ <- P.char ',', y <- P.nat]
            , [Relative x y z | x <- signed, _ <- P.char ',', y <- signed, _ <- P.whitespace, _ <- P.string "from", _ <- P.whitespace, z <- name]
            , [Between x y | _ <- P.string "between ", x <- name, _ <- P.string " and ", y <- name]
            ]
    name = P.many (P.upper)
    signed :: P.Parser Maybe Int
    signed = [f n | f <- (id <$ P.char '+') P.<|> (negate <$ P.char '-'), n <- P.nat]

--

day07' :: Solution
day07' = ParseArr parser >>> Fan solveA solveB >>> pipelinedShow
  where
    -- solveA :: String :~> String
    solveA = Arr $ const ()
    -- solveB :: String :~> ()
    solveB = Arr $ partB

day07 :: String -> IO ()
day07 contents = do
    typicalMain day07' contents

parser :: P.Parser Maybe (M.Map String [Location])
parser = M.fromListWith (++) . List.map (second List.singleton) <$> P.endBy locationParser (P.char '\n')

{-
partA' map = (M.!? "SHOVEL") $ until (\map -> isExact $ map M.! "SHOVEL") partA map
  where
    isExact (Exact _ _) = True
    isExact _ = False

partA :: M.Map String Location -> M.Map String Location
partA curr = M.mapMaybe simplify curr
  where
    simplify :: Location -> Maybe Location
    simplify l@(Exact _ _) = Just l
    simplify l@(Relative x y from) = case curr M.!? from of
        Just (Exact x' y') -> Just $ Exact (x + x') (y + y')
        Just (Relative x' y' from') -> Just $ Relative (x + x') (y + y') from'
        Just (Between a b) -> Just l
        Nothing -> Nothing
    simplify l@(Between a b) = case (curr M.!? a, curr M.!? b) of
        (Just (Exact xa ya), Just (Exact xb yb)) -> Just $ Exact ((xa + xb) `div` 2) ((ya + yb) `div` 2)
        (Nothing, _) -> Nothing
        (_, Nothing) -> Nothing
        _ -> Just l
        -}

-- partB :: M.Map String Location -> ((A.Array (Int, Int) Int), A.Array (Int, Int) Int)
partB relations =
    let allMentioned = M.foldMapWithKey (\k vs -> concatMap (extractReferences k) vs) relations
        relations' = M.fromList [(k, fromMaybe [] $ relations M.!? k) | k <- allMentioned] :: M.Map String [Location]

        {-
                (xArr, yArr) = bimap (A.amap fromIntegral) (A.amap fromIntegral) $ setupArray relations'
                (xArr'', yArr'') = bimap (gaussianElimination) (gaussianElimination) (xArr, yArr)
                -}
        (xArr, yArr) = setupArraySparse relations'
        xArr' = Debug.traceWith (show . checkREF) $ gaussianEliminationSparse $ xArr
        xArr'' = {- Debug.traceWith (prettyPrintArray . fmap round) $ -} unsparse xArr'
        xArr''' = Debug.traceShowId $ backSubstitute xArr''
     in {- Debug.trace (show xArr''')
            $ -}
        {- Debug.trace (prettyPrintArray $ A.amap round xArr'')
        \$ -} ( xArr''' !! M.findIndex "SHOVEL" relations'
              , -- , yArr''' !! M.findIndex "SHOVEL" relations'
                fmap (xArr''' !!) $ M.lookupIndex "X" relations'
              , -- , fmap (yArr''' !!) $ M.lookupIndex "X" relations'
                [v | ((_, c), v) <- M.toList (snd xArr'), Just c == M.lookupIndex "X" relations']
              , do
                    col <- M.lookupIndex "X" relations'
                    shortcutBackSub col xArr'
              )

-- shortcutBackSub :: Int -> SparseMatrix Rational -> Maybe [
shortcutBackSub col ((_, (_, maxc)), arr) =
    let inCol = [(r, v) | ((r, c), v) <- M.toList arr, c == col]
     in case inCol of
            [(r, v)] -> Just $ (col, inCol, M.filterKeys ((== r) . fst) arr)
            _ -> Nothing

{-
partB relations =
    let allMentioned = M.foldMapWithKey extractReferences relations
        relations' = Debug.traceShowId $ M.fromList [(k, relations M.!? k) | k <- allMentioned]
        (xArr, yArr) = Debug.traceShowId $ bimap (A.amap fromIntegral) (A.amap fromIntegral) $ setupArray relations'
        (xArr', yArr') = Debug.traceShowId $ bimap (\a -> ST.runST $ gaussianHelper a) (\a -> ST.runST $ gaussianHelper a) (xArr, yArr)
        (xArr'', yArr'') = Debug.traceShowId $ bimap backSubstitute backSubstitute (xArr', yArr')
     in Debug.trace (show xArr'')
            $ Debug.trace (prettyPrintArray $ A.amap round xArr')
            $ (xArr'' !! M.findIndex "X" relations', yArr'' !! M.findIndex "X" relations')
  where
    gaussianHelper :: forall s. A.Array (Int, Int) Rational -> ST.ST s (A.Array (Int, Int) Rational)
    gaussianHelper arr = do
        let arr' = fmap fromRational arr
        (arr'' :: MA.STUArray s (Int, Int) Double) <- MA.thaw arr'
        gaussianEliminationM arr''
        arr''' <- MA.freeze arr''
        pure $ fmap toRational arr'''
        -}

prettyPrintArray :: (Show a) => A.Array (Int, Int) a -> String
prettyPrintArray arr = unlines [unwords ['\t' : show (arr A.! (i, j)) | j <- [minc .. maxc]] | i <- [minr .. maxr]]
  where
    ((minr, minc), (maxr, maxc)) = A.bounds arr

extractReferences :: String -> Location -> [String]
extractReferences key (Exact _ _) = [key]
extractReferences key (Relative _ _ from) = [key, from]
extractReferences key (Between a b) = [key, a, b]

type SparseMatrix a = (((Int, Int), (Int, Int)), M.Map (Int, Int) a)

setupArraySparse :: M.Map String [Location] -> (SparseMatrix Rational, SparseMatrix Rational)
setupArraySparse relations = ((bounds, M.fromList xs), (bounds, M.fromList ys))
  where
    toId str = M.findIndex str relations
    rowCount = Debug.traceShowId $ sum $ M.map length relations
    colCount = M.size relations

    bounds = ((0, 0), (rowCount - 1, colCount - 1 + 1))
    xs = map (\(coord, (x, _)) -> (coord, x)) xys
    ys = map (\(coord, (_, y)) -> (coord, y)) xys

    xys :: [((Int, Int), (Rational, Rational))]
    xys = do
        (row, (key, loc)) <- zip [0 ..] [(k, l) | (k, ls) <- M.toList relations, l <- ls]
        case loc of
            Exact x y ->
                [ ((row, toId key), (1, 1))
                , ((row, colCount), (fromIntegral x, fromIntegral y))
                ]
            Relative x y from ->
                [ ((row, toId key), (1, 1))
                , ((row, toId from), (-1, -1))
                , ((row, colCount), (fromIntegral x, fromIntegral y))
                ]
            Between a b ->
                [ ((row, toId key), (2, 2))
                , ((row, toId a), (-1, -1))
                , ((row, toId b), (-1, -1))
                ]

{-
setupArray :: M.Map String (Maybe Location) -> ((A.Array (Int, Int) Int), (A.Array (Int, Int) Int))
setupArray relations =
    ( A.listArray
        ((0, 0), (keyCount - 1, keyCount - 1 + 1))
        (concat [funX row | row <- [0 .. keyCount - 1]])
    , A.listArray
        ((0, 0), (keyCount - 1, keyCount - 1 + 1))
        (concat [funY row | row <- [0 .. keyCount - 1]])
    )
  where
    toId str = M.findIndex str relations
    fromId str = M.elemAt str relations
    keyCount = M.size relations

    funX :: Int -> [Int] -- of length (keyCount) + 1
    funX row = case fromId row of
        (_, Nothing) -> replicate (keyCount + 1) 0
        (_, Just (Exact x _)) ->
            allZeroesExcept [(row, 1)] ++ [x]
        (_, Just (Relative x _ from)) ->
            allZeroesExcept [(row, 1), (toId from, -1)] ++ [x]
        (_, Just (Between a b)) ->
            allZeroesExcept [(row, 2), (toId a, -1), (toId b, -1)] ++ [0]

    funY :: Int -> [Int] -- of length (keyCount) + 1
    funY row = case fromId row of
        (_, Nothing) -> replicate (keyCount + 1) 0
        (_, Just (Exact _ y)) ->
            allZeroesExcept [(row, 1)] ++ [y]
        (_, Just (Relative _ y from)) ->
            allZeroesExcept [(row, 1), (toId from, -1)] ++ [y]
        (_, Just (Between a b)) ->
            allZeroesExcept [(row, 2), (toId a, -1), (toId b, -1)] ++ [0]

    allZeroesExcept :: (Num a) => [(Int, a)] -> [a]
    allZeroesExcept assocs = [d | i <- [0 .. keyCount - 1], let d = maybe 0 id $ lookup i assocs]

interchange :: Int -> Int -> A.Array (Int, Int) a -> A.Array (Int, Int) a
interchange rowA rowB arr = arr A.// concat [[((rowA, i), arr A.! (rowB, i)), ((rowB, i), arr A.! (rowA, i))] | i <- [minc .. maxc]]
  where
    ((minr, minc), (maxr, maxc)) = A.bounds arr

multiply :: (Num a) => Int -> a -> A.Array (Int, Int) a -> A.Array (Int, Int) a
multiply row factor arr = A.accum (*) arr [((row, col), factor) | col <- [minc .. maxc]]
  where
    ((_, minc), (_, maxc)) = A.bounds arr

addFrom :: (Num a) => Int -> Int -> A.Array (Int, Int) a -> A.Array (Int, Int) a
addFrom onto from arr = A.accum (+) arr [((onto, col), arr A.! (from, col)) | col <- [minc .. maxc]]
  where
    ((_, minc), (_, maxc)) = A.bounds arr
    -}

gaussianEliminationSparse :: SparseMatrix Rational -> SparseMatrix Rational
gaussianEliminationSparse (bounds@((minr, minc), (maxr, maxc)), arr) = (bounds, go minr minc arr)
  where
    go :: Int -> Int -> M.Map (Int, Int) Rational -> M.Map (Int, Int) Rational
    go h k arr | Debug.trace (show (h, k)) False = undefined
    go h k arr
        | h <= maxr && k <= maxc - 1 =
            case NE.nonEmpty [(i, arr M.! (i, k)) | i <- [h .. maxr], (i, k) `M.member` arr] of
                Nothing -> go h (k + 1) arr
                Just is -> case maximumBy (comparing (abs . snd)) is of
                    (_, 0) -> error "zero in the sparse array"
                    (r_kpivot, _) ->
                        -- precalc[j] = arr[pivot_row,j] / arr[pivot_row,k]
                        let precalc = M.mapMaybe (\v -> (v /) <$> arr M.!? (r_kpivot, k)) $ M.mapKeys (\(_, j) -> j) $ M.filterKeys (\(i, _) -> i == r_kpivot) $ arr
                            arr' = M.mapKeys (first $ \i -> if i == r_kpivot then h else if i == h then r_kpivot else i) arr
                            arr'' =
                                M.mapMaybeWithKey
                                    ( \(i, j) v ->
                                        if i > h
                                            then case compare j k of
                                                LT -> Just v
                                                EQ -> Nothing
                                                GT ->
                                                    let v' = (fromMaybe 0 (precalc M.!? j) * fromMaybe 0 (arr' M.!? (i, k)))
                                                     in v - v' <$ guard (v /= v')
                                            else Just v
                                    )
                                    arr'
                            arr''' =
                                M.union
                                    arr''
                                    ( M.fromList
                                        [ ((i, j), -v')
                                        | i <- [h + 1 .. maxr]
                                        , j <- [k + 1 .. maxc]
                                        , let v' = (fromMaybe 0 (precalc M.!? j) * fromMaybe 0 (arr' M.!? (i, k)))
                                        , v' /= 0
                                        ]
                                    )
                         in go (h + 1) (k + 1) arr'''
        | otherwise = arr

{-
gaussianElimination :: A.Array (Int, Int) Rational -> A.Array (Int, Int) Rational
gaussianElimination arr0 = go minr minc arr0
  where
    ((minr, minc), (maxr, maxc)) = A.bounds arr0
    go h k arr | Debug.trace (show (h, k, arr A.! (3, 9)) ++ prettyPrintArray (fmap round arr)) False = undefined
    go h k arr
        | h <= maxr && k <= maxc =
            case maximumBy (comparing snd) [(i, arr A.! (i, k)) | i <- [h .. maxr]] of
                (_, 0) -> go h (k + 1) arr
                (row_of_kth_pivot, val) ->
                    Debug.traceShow (row_of_kth_pivot, val)
                        $ let conversion =
                                [ [ ((h, j), arr A.! (row_of_kth_pivot, j))
                                  | j <- [minc .. maxc] -- swap row_of_kth_pivot to h
                                  ]
                                , [ ((row_of_kth_pivot, j), arr A.! (h, j))
                                  | j <- [minc .. maxc] -- swap vice versa
                                  ]
                                , [ ((i, k), 0)
                                  | i <- [h + 1 .. maxr] -- zero out column
                                  ]
                                , [ ((i, j), arr A.! (i, j) - arr A.! (row_of_kth_pivot, j) * f)
                                  | i <- [h + 1 .. maxr]
                                  , let f = arr A.! (i, k) / arr A.! (row_of_kth_pivot, k)
                                  , j <- [k + 1 .. maxc] -- modify bottom-right
                                  , if arr A.! (i, j) /= 0 then Debug.traceShow ((i, j), arr A.! (i, j), arr A.! (row_of_kth_pivot, j), f) True else True
                                  ]
                                ]
                           in go (h + 1) (k + 1) $ arr A.// concat conversion
        | otherwise = arr

gaussianEliminationM :: (MA.MArray a Double m) => a (Int, Int) Double -> m ()
gaussianEliminationM arr0 = do
    ((minr, minc), _) <- MA.getBounds arr0
    go minr minc
  where
    go h k | Debug.traceShow (h, k) False = undefined
    go h k = do
        ((minr, minc), (maxr, maxc)) <- MA.getBounds arr0
        case h <= maxr && k <= maxc of
            False -> pure ()
            True -> do
                possiblePivots <- traverse (\i -> (i,) <$> MA.readArray arr0 (i, k)) [h .. maxr]
                case maximumBy (comparing snd) possiblePivots of
                    (_, 0) -> go h (k + 1)
                    (r_pivotK, _) -> do
                        swapRows h r_pivotK
                        forM [h + 1 .. maxr] $ \i -> do
                            f <- liftA2 (/) (MA.readArray arr0 (i, k)) (MA.readArray arr0 (h, k))
                            MA.writeArray arr0 (i, k) 0
                            forM [k + 1 .. maxc] $ \j -> do
                                ahj <- MA.readArray arr0 (h, j)
                                MA.modifyArray' arr0 (i, j) (\a -> a - ahj * f)
                        go (h + 1) (k + 1)

    swapRows a b = do
        arr0' <- MA.freeze arr0
        pure $ Debug.trace $ "pre-swap " ++ show a ++ ", " ++ show b ++ ": " ++ prettyPrintArray arr0'
        ((minr, minc), (maxr, maxc)) <- MA.getBounds arr0
        rowA <- traverse (\j -> (j,) <$> MA.readArray arr0 (a, j)) [minc .. maxc]
        rowB <- traverse (\j -> (j,) <$> MA.readArray arr0 (b, j)) [minc .. maxc]
        traverse (\(j, x) -> MA.writeArray arr0 (a, j) x) rowB
        traverse (\(j, x) -> MA.writeArray arr0 (b, j) x) rowA
        arr0' <- MA.freeze arr0
        pure $ Debug.trace $ "post-swap " ++ prettyPrintArray arr0'
        -}

checkREF :: SparseMatrix Rational -> ((Bool, Bool), [Maybe Int])
checkREF (((minr, minc), (maxr, maxc)), arr) = ((strictlyIncreasing pivots, all isNothing (dropWhile isJust leads)), leads)
  where
    leadCol r = listToMaybe [i | i <- [minc .. maxc - 1], maybe False (/= 0) $ arr M.!? (r, i)]
    leads = map leadCol [minr .. maxr]
    pivots = [c | Just c <- leads]
    strictlyIncreasing xs = and (zipWith (<) xs (drop 1 xs))

backSubstitute :: A.Array (Int, Int) Rational -> [Maybe Rational]
backSubstitute arr0 =
    let pivots = getPivots minr minc
        xs = go (replicate (maxc - minc + 1) 0) $ reverse $ pivots
        pivotCols = [c | (r, c) <- pivots]
     in map (\x -> if x `elem` pivotCols then Just (xs !! x) else Nothing) [minc .. maxc - 1]
  where
    ((minr, minc), (maxr, maxc)) = A.bounds arr0
    getPivots r nextCol
        | r <= maxr =
            let row = [(i, arr0 A.! (r, i)) | i <- [minc .. maxc - 1]]
                nonzeros = filter ((/= 0) . snd) row
                rhs = arr0 A.! (r, maxc)
             in case (listToMaybe nonzeros, rhs) of
                    (Nothing, 0) -> case listToMaybe [() | r' <- [r + 1 .. maxr], c' <- [minc .. maxc - 1], arr0 A.! (r', c') /= 0] of
                        Nothing -> getPivots (r + 1) nextCol
                        Just () -> error "zero row before nonzero rows"
                    (Nothing, _) -> error $ "inconsistent " ++ show rhs
                    (Just (pivotCol, _pivotVal), _) -> case pivotCol >= nextCol of
                        True -> (r, pivotCol) : getPivots (r + 1) (pivotCol + 1)
                        False -> error "not strictly increasing pivot cols"
        | otherwise = []
    go xs ((r, c) : rcs) =
        let b_r = arr0 A.! (r, maxc) - sum [arr0 A.! (r, j) * (xs !! j) | j <- [minc .. maxc - 1]]
            x_r = b_r / arr0 A.! (r, c)
            xs' = updateAt c (const x_r) xs
         in go xs' rcs
    go xs [] = xs

unsparse :: (Num a) => SparseMatrix a -> A.Array (Int, Int) a
unsparse (bounds, arr) = A.genArray bounds (\i -> fromMaybe 0 (arr M.!? i))

{-
backSubstituteSparse :: SparseMatrix -> [Rational]
backSubstituteSparse (((minr,minc),(maxr,maxc)),arr) = go (replicate maxc 0) $ reverse $ getPivots minr minc
  where
    getPivots r nextCol
        | r <= maxr =
        -}

updateAt :: Int -> (a -> a) -> [a] -> [a]
updateAt _ _ [] = []
updateAt 0 f (a : as) = f a : as
updateAt n f (a : as) = a : updateAt (n - 1) f as

{-
symDif a b = List.deleteFirstsBy ((==) `on` snd) (List.unionBy ((==) `on` snd) a b) (List.intersectBy ((==) `on` snd) a b)
-}
