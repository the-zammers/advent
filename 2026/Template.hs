module DayXY (dayXY) where

dayXY :: String -> IO ()
dayXY contents = do
    mapM_ putStrLn $ lines contents
