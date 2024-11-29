module Day12 (day12) where

day12 :: Maybe String -> IO ()
day12 Nothing = error "input required"
day12 (Just contents) = do
    mapM_ putStrLn $ lines contents
