module Day19 (day19) where

day19 :: Maybe String -> IO ()
day19 Nothing = error "input required"
day19 (Just contents) = do
    mapM_ putStrLn $ lines contents
