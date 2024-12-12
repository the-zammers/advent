module Day18 where

import Paths_advent (getDataFileName)

day18 :: IO ()
day18 = do
  contents <- init . lines <$> (getDataFileName "day18.txt" >>= readFile)
  putStrLn $ unlines contents
