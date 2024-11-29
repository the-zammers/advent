module Day22 (day22) where

day22 :: Maybe String -> IO ()
day22 Nothing = error "input required"
day22 (Just contents) = do
    mapM_ putStrLn $ lines contents
