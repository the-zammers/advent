module Day22 (day22) where

day22 :: String -> IO ()
day22 input = do
    let contents = lines input
    putStrLn $ unlines contents
