module Day10 (day10) where

day10 :: String -> IO ()
day10 contents = do
    mapM_ putStrLn $ lines contents
