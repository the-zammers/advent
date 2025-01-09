module Day15 (day15) where

day15 :: String -> IO ()
day15 input = do
    let contents = lines input
    putStrLn $ unlines contents
