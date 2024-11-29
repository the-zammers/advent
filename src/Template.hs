module DayXY (dayXY) where

dayXY :: Maybe String -> IO ()
dayXY Nothing = error "input required"
dayXY (Just contents) = do
    mapM_ putStrLn $ lines contents
