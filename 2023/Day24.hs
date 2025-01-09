module Day24 (day24) where

day24 :: String -> IO ()
day24 input = do
    let contents = lines input
    putStrLn $ unlines contents
