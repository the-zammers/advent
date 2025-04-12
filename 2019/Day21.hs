module Day21 (day21) where

day21 :: String -> IO ()
day21 contents = do
    mapM_ putStrLn $ lines contents
