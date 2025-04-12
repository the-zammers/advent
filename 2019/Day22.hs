module Day22 (day22) where

day22 :: String -> IO ()
day22 contents = do
    mapM_ putStrLn $ lines contents
