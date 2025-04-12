module Day01 (day01) where

day01 :: String -> IO ()
day01 contents = do
    print $ getFuelB 14
    print $ getFuelB 1969
    print $ getFuelB 100756
    print $ sum $ map (getFuelB . read) $ lines contents

getFuelA, getFuelB :: Integer -> Integer
getFuelA x = x `div` 3 - 2
getFuelB x
    | x `div` 3 - 2 <= 0 = 0
    | otherwise = x `div` 3 - 2 + getFuelB (x `div` 3 - 2)
