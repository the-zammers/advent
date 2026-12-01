module Day03 (day03) where

day03 :: String -> IO ()
day03 contents = do
    mapM_ putStrLn $ lines contents
