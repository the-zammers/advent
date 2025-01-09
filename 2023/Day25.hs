module Day25 (day25) where

day25 :: String -> IO ()
day25 input = do
    let contents = lines input
    putStrLn $ unlines contents
