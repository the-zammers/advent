module Day14 (day14) where

day14 :: String -> IO ()
day14 input = do
    let contents = lines input
    putStrLn $ unlines contents
