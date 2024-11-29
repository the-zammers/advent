module Day23 (day23) where

day23 :: Maybe String -> IO ()
day23 Nothing = error "input required"
day23 (Just contents) = do
    mapM_ putStrLn $ lines contents
