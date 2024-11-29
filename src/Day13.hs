module Day13 (day13) where

day13 :: Maybe String -> IO ()
day13 Nothing = error "input required"
day13 (Just contents) = do
    mapM_ putStrLn $ lines contents
