module Day20 (day20) where

day20 :: Maybe String -> IO ()
day20 Nothing = error "input required"
day20 (Just contents) = do
    mapM_ putStrLn $ lines contents
