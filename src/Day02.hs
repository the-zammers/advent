module Day02 (day02) where

day02 :: Maybe String -> IO ()
day02 Nothing = error "input required"
day02 (Just contents) = do
    mapM_ putStrLn $ lines contents
