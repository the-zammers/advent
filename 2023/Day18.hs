module Day18 where

import Paths_advent (getDataFileName)

day18 :: IO ()
day18 = do
    contents <- lines <$> (getDataFileName "day18.txt" >>= readFile)
    putStrLn $ unlines contents
