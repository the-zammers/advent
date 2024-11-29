module Day17 (day17) where

day17 :: Maybe String -> IO ()
day17 Nothing = error "input required"
day17 (Just contents) = do
    mapM_ putStrLn $ lines contents
