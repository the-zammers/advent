{-# LANGUAGE DeriveFunctor #-}

module Day04 (day04) where

import Utils ((!??))

data Pos a = Pos a a
    deriving (Eq, Read, Show, Functor)

fromPos :: Pos a -> (a, a)
fromPos (Pos x y) = (x, y)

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
        [ (r, c, pattern)
        | (xs, r) <- zip grid [0 ..]
        , (_, c) <- zip xs [0 ..]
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
        , check (Pos r c) pattern
        ]
  where
    check :: Pos Int -> (Pos Int, Pos Int, Pos Int, Pos Int) -> Bool
    check p (a, b, c, d) = and $ zipWith ((==) . Just) "XMAS" $ (grid !??) . fromPos . (p +) <$> [a, b, c, d]

partB :: [[Char]] -> Int
partB grid =
    length
        [ (r, c)
        | (xs, r) <- zip grid [1 ..]
        , (_, c) <- zip xs [1 ..]
        , grid !?? (r, c) == Just 'A'
        , check (Pos r c) (Pos (-1) (-1), Pos (1) (1))
        , check (Pos r c) (Pos (-1) (1), Pos (1) (-1))
        ]
  where
    check :: Pos Int -> (Pos Int, Pos Int) -> Bool
    check p (a, b) = match (grid !?? (fromPos $ p + a), grid !?? (fromPos $ p + b)) (Just 'M', Just 'S')
    match :: (Eq a) => (a, a) -> (a, a) -> Bool
    match a (c, d) = a == (c, d) || a == (d, c)
