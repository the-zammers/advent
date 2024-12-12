module Day15 where

import Paths_advent (getDataFileName)

day15 :: IO ()
day15 = do
  contents <- init . lines <$> (getDataFileName "day15.txt" >>= readFile)
  putStrLn $ unlines contents
