module Day18 (day18) where

day18 :: String -> IO ()
day18 contents = do
    mapM_ putStrLn $ lines contents
