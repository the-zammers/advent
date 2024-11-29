module Day09 (day09) where

day09 :: Maybe String -> IO ()
day09 Nothing = error "input required"
day09 (Just contents) = do
    mapM_ putStrLn $ lines contents
