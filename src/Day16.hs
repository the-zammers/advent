module Day16 (day16) where

day16 :: String -> IO ()
day16 contents = do
    mapM_ putStrLn $ lines contents
