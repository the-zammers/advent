{-# LANGUAGE DeriveFunctor #-}

module Day04 (day04) where

import Control.Applicative (liftA2)

data Pos a = Pos a a
    deriving (Eq, Read, Show, Functor)

instance Applicative Pos where
    pure x = Pos x x
    (Pos f g) <*> (Pos x y) = Pos (f x) (g y)

instance (Num a) => Num (Pos a) where
    (+) = liftA2 (+)
    (-) = liftA2 (-)
    (*) = liftA2 (*)
    abs = fmap abs
    signum = fmap signum
    fromInteger = pure . fromInteger

day04 :: Maybe String -> IO ()
day04 Nothing = error "input required"
day04 (Just contents) = do
    let grid = lines contents :: [[Char]]
    print $ partA grid
    print $ partB grid

partA :: [[Char]] -> Int
partA grid =
    length
        [ (p, pattern)
        | p <- Pos <$> [0 .. length grid - 1] <*> [0 .. length (head grid) - 1]
        , pattern <-
            [ (Pos 0 0, Pos 0 1, Pos 0 2, Pos 0 3) -- forwards
            , (Pos 0 3, Pos 0 2, Pos 0 1, Pos 0 0) -- backwards
            , (Pos 0 0, Pos 1 0, Pos 2 0, Pos 3 0) -- downwards
            , (Pos 3 0, Pos 2 0, Pos 1 0, Pos 0 0) -- upwards
            , (Pos 0 0, Pos 1 1, Pos 2 2, Pos 3 3) -- bend dexter (down)
            , (Pos 3 3, Pos 2 2, Pos 1 1, Pos 0 0) -- bend dexter (up)
            , (Pos 0 3, Pos 1 2, Pos 2 1, Pos 3 0) -- bend sinister (down)
            , (Pos 3 0, Pos 2 1, Pos 1 2, Pos 0 3) -- bend sinister (up)
            ]
        , check p pattern
        ]
  where
    check :: Pos Int -> (Pos Int, Pos Int, Pos Int, Pos Int) -> Bool
    check p (a, b, c, d) = and $ zipWith ((==) . Just) "XMAS" $ (grid !) . (p +) <$> [a, b, c, d]

partB :: [[Char]] -> Int
partB grid =
    length
        [ p
        | p <- Pos <$> [1 .. length grid - 1 - 1] <*> [1 .. length (head grid) - 1 - 1]
        , grid ! p == Just 'A'
        , check p (Pos (-1) (-1), Pos 1 1)
        , check p (Pos (-1) 1, Pos 1 (-1))
        ]
  where
    check :: Pos Int -> (Pos Int, Pos Int) -> Bool
    check p (a, b) = match (grid ! (p + a), grid ! (p + b)) (Just 'M', Just 'S')
    match :: (Eq a) => (a, a) -> (a, a) -> Bool
    match a (c, d) = a == (c, d) || a == (d, c)

(!) :: [[a]] -> Pos Int -> Maybe a
x ! (Pos r c) = (!? c) =<< (!? r) x

(!?) :: (Integral i) => [a] -> i -> Maybe a
xs !? n
    | n < 0 = Nothing
    | otherwise = foldr (\x r k -> if k == 0 then Just x else r (k - 1)) (const Nothing) xs n
