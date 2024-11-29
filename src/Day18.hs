module Day18 (day18) where

day18 :: Maybe String -> IO ()
day18 Nothing = error "input required"
day18 (Just contents) = do
    mapM_ putStrLn $ lines contents
