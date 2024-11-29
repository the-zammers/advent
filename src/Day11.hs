module Day11 (day11) where

day11 :: Maybe String -> IO ()
day11 Nothing = error "input required"
day11 (Just contents) = do
    mapM_ putStrLn $ lines contents
