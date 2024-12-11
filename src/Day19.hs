module Day19 (day19) where

day19 :: String -> IO ()
day19 contents = do
    mapM_ putStrLn $ lines contents
