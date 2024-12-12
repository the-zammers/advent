module DayXY where

import Paths_advent (getDataFileName)

dayXY :: IO ()
dayXY = do
    contents <- lines <$> (getDataFileName "dayXY.txt" >>= readFile)
    putStrLn $ unlines contents
