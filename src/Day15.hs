module Day15 (day15) where

day15 :: Maybe String -> IO ()
day15 Nothing = error "input required"
day15 (Just contents) = do
    mapM_ putStrLn $ lines contents
