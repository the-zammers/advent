module Day13 (day13) where

day13 :: String -> IO ()
day13 contents = do
    mapM_ putStrLn $ lines contents
