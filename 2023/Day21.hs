module Day21 (day21) where

day21 :: String -> IO ()
day21 input = do
    let contents = lines input
    putStrLn $ unlines contents
