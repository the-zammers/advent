module Day15 (day15) where

day15 :: String -> IO ()
day15 contents = do
    mapM_ putStrLn $ lines contents
