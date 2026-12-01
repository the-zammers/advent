module Day07 (day07) where

day07 :: String -> IO ()
day07 contents = do
    mapM_ putStrLn $ lines contents
