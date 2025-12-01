module Day11 (day11) where

day11 :: String -> IO ()
day11 contents = do
    mapM_ putStrLn $ lines contents
