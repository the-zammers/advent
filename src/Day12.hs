module Day12 (day12) where

day12 :: String -> IO ()
day12 contents = do
    mapM_ putStrLn $ lines contents
