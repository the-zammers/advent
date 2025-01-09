module DayXY (dayXY) where

dayXY :: String -> IO ()
dayXY input = do
    let contents = lines input
    putStrLn $ unlines contents
