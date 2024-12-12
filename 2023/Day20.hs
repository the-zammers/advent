module Day20 where

import Paths_advent (getDataFileName)

day20 :: IO ()
day20 = do
  contents <- init . lines <$> (getDataFileName "day20.txt" >>= readFile)
  putStrLn $ unlines contents
