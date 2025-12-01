module Day05 (day05) where

day05 :: String -> IO ()
day05 contents = do
    mapM_ putStrLn $ lines contents
