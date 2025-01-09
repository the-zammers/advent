module Day23 (day23) where

day23 :: String -> IO ()
day23 input = do
    let contents = lines input
    putStrLn $ unlines contents
