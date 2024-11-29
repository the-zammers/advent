module Day03 (day03) where

day03 :: Maybe String -> IO ()
day03 Nothing = error "input required"
day03 (Just contents) = do
    mapM_ putStrLn $ lines contents
