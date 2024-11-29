module Day05 (day05) where

day05 :: Maybe String -> IO ()
day05 Nothing = error "input required"
day05 (Just contents) = do
    mapM_ putStrLn $ lines contents
