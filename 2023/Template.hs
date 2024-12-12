module DayXY where

import Paths_advent (getDataFileName)

dayXY :: IO ()
dayXY = do
  contents <- init . lines <$> (getDataFileName "dayXY.txt" >>= readFile)
  putStrLn $ unlines contents
