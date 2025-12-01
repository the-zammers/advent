module Day06 (day06) where

day06 :: String -> IO ()
day06 contents = do
    mapM_ putStrLn $ lines contents
