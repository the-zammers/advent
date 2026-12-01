module Day01 (day01) where

day01 :: String -> IO ()
day01 contents = do
    mapM_ putStrLn $ lines contents
