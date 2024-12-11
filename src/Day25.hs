module Day25 (day25) where

day25 :: String -> IO ()
day25 contents = do
    mapM_ putStrLn $ lines contents
