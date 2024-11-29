module Day24 (day24) where

day24 :: Maybe String -> IO ()
day24 Nothing = error "input required"
day24 (Just contents) = do
    mapM_ putStrLn $ lines contents
