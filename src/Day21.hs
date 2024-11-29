module Day21 (day21) where

day21 :: Maybe String -> IO ()
day21 Nothing = error "input required"
day21 (Just contents) = do
    mapM_ putStrLn $ lines contents
