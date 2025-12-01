module Day04 (day04) where

day04 :: String -> IO ()
day04 contents = do
    mapM_ putStrLn $ lines contents
