module Day16 (day16) where

day16 :: Maybe String -> IO ()
day16 Nothing = error "input required"
day16 (Just contents) = do
    mapM_ putStrLn $ lines contents
