module Day07 (day07) where

day07 :: Maybe String -> IO ()
day07 Nothing = error "input required"
day07 (Just contents) = do
    mapM_ putStrLn $ lines contents
