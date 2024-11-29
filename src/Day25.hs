module Day25 (day25) where

day25 :: Maybe String -> IO ()
day25 Nothing = error "input required"
day25 (Just contents) = do
    mapM_ putStrLn $ lines contents
