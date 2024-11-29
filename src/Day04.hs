module Day04 (day04) where

day04 :: Maybe String -> IO ()
day04 Nothing = error "input required"
day04 (Just contents) = do
    mapM_ putStrLn $ lines contents
