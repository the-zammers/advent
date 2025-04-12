module Day14 (day14) where

day14 :: String -> IO ()
day14 contents = do
    mapM_ putStrLn $ lines contents
