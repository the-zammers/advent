module Day18 (day18) where

day18 :: String -> IO ()
day18 input = do
    let contents = lines input
    putStrLn $ unlines contents
