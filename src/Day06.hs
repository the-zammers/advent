module Day06 (day06) where

day06 :: Maybe String -> IO ()
day06 Nothing = error "input required"
day06 (Just contents) = do
    mapM_ putStrLn $ lines contents
