module Day20 (day20) where

day20 :: String -> IO ()
day20 contents = do
    mapM_ putStrLn $ lines contents
