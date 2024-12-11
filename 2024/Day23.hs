module Day23 (day23) where

day23 :: String -> IO ()
day23 contents = do
    mapM_ putStrLn $ lines contents
