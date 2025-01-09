module Day20 (day20) where

day20 :: String -> IO ()
day20 input = do
    let contents = lines input
    putStrLn $ unlines contents
