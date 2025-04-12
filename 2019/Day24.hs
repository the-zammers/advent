module Day24 (day24) where

day24 :: String -> IO ()
day24 contents = do
    mapM_ putStrLn $ lines contents
