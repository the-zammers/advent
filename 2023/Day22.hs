module Day22 where

import Paths_advent (getDataFileName)

day22 :: IO ()
day22 = do
    contents <- lines <$> (getDataFileName "day22.txt" >>= readFile)
    putStrLn $ unlines contents
