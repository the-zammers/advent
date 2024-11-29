module Day08 (day08) where

day08 :: Maybe String -> IO ()
day08 Nothing = error "input required"
day08 (Just contents) = do
    mapM_ putStrLn $ lines contents
