module Day02 (day02) where

day02 :: String -> IO ()
day02 contents = do
    mapM_ putStrLn $ lines contents
