module Day17 (day17) where

day17 :: String -> IO ()
day17 input = do
    let contents = lines input
    putStrLn $ unlines contents
