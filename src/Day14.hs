module Day14 (day14) where

day14 :: Maybe String -> IO ()
day14 Nothing = error "input required"
day14 (Just contents) = do
    mapM_ putStrLn $ lines contents
