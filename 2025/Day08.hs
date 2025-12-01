module Day08 (day08) where

day08 :: String -> IO ()
day08 contents = do
    mapM_ putStrLn $ lines contents
