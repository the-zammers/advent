module Day09 (day09) where

day09 :: String -> IO ()
day09 contents = do
    mapM_ putStrLn $ lines contents
