module Day10 (day10) where

day10 :: Maybe String -> IO ()
day10 Nothing = error "input required"
day10 (Just contents) = do
    mapM_ putStrLn $ lines contents
