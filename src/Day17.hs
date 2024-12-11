module Day17 (day17) where

day17 :: String -> IO ()
day17 contents = do
    mapM_ putStrLn $ lines contents
